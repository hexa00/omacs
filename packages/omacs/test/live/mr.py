#!/usr/bin/env python3
# Copyright (C) 2026 Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Drive review-gitlab.md section 13 through Doom, GitLab CE, git, glab and omp."""

import argparse
import base64
import ctypes
from datetime import datetime, timezone
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import traceback

sys.dont_write_bytecode = True
import mr_fixture as fixture

HERE = Path(__file__).resolve().parent
PACKAGE = HERE.parents[1]
REPO = HERE.parents[3]
# Acceptance records are evidence: they go to a separate repository.
EVIDENCE_REPO = os.environ.get('OMACS_EVIDENCE_REPO')
DOOM = Path.home() / '.config/emacs'
EMACS = os.environ.get('EMACS', 'emacs')
CLIENT = os.environ.get('EMACSCLIENT', 'emacsclient')
DEFAULT_MODEL = 'openai-codex/gpt-6.2-sol'
PAID = {4, 6, 7, 16, 22, 27}
STEPS = dict(enumerate((
    'List, filters and Doom doctor', 'Open beside a dirty clone', 'Reference, URL and restore layout',
    'Run the first review', 'Follow places and inspect the diff', 'Skip, request, edit and drop comments',
    'Amend and withdraw in conversation', 'Refuse a Markdown quick action', 'One, all and region previews',
    'Publish one positioned comment', 'Publish the remaining comments', 'Preserve a hand-made draft',
    'Recover an interrupted publication', 'Detect an external edit', 'Detect and carry an author push',
    'Review the new version', 'Rewrite, local commit and untracked collision', 'Switch and recreate the worktree',
    'Open beside a rebase', 'Fork, branch collision and local agent definition', 'Leave and route conversations',
    'Restore a saved Doom session', 'Merge, refuse and end the review', 'Guard hostile Org content',
    'Open a relative IID from the list', 'Cancel before publication', 'Review two MRs concurrently',
    'Refuse a review held by a second Emacs',
), 1))
PRIMARY = 'primary'
AUTHOR_REPLY = 'Updated one calculation; the catalogue change is ready for another look.'


def expect(value, detail):
    if not value:
        raise AssertionError(detail)
    return value


def until(test, detail, timeout=12):
    end = time.monotonic() + timeout
    while True:
        if value := test():
            return value
        if time.monotonic() >= end:
            raise AssertionError(detail)
        time.sleep(.12)


class Symbol(str):
    """An Elisp symbol in the driver’s constant document input."""


def el(value):
    if value is None or value is False:
        return 'nil'
    if value is True:
        return 't'
    if isinstance(value, Symbol):
        return str(value)
    if isinstance(value, (int, float)):
        return str(value)
    if isinstance(value, dict):
        return '(' + ' '.join(f':{key} {el(item)}' for key, item in value.items()) + ')'
    if isinstance(value, (tuple, list)):
        return '(' + ' '.join(map(el, value)) + ')'
    return json.dumps(str(value), ensure_ascii=False)


def command(*args, env=None, cwd=None, timeout=45, check=True):
    result = subprocess.run(tuple(map(str, args)), env=env, cwd=cwd, timeout=timeout,
                            text=True, capture_output=True, stdin=subprocess.DEVNULL)
    if check and result.returncode:
        raise RuntimeError(f'{shlex.join(tuple(map(str, args)))}: {result.stderr.strip() or result.stdout.strip()}')
    return result


def stop(process):
    if process and process.poll() is None:
        os.killpg(process.pid, signal.SIGTERM)
        try:
            process.wait(timeout=10)
        except subprocess.TimeoutExpired:
            os.killpg(process.pid, signal.SIGKILL)
            process.wait(timeout=5)


def chosen(snapshot):
    return next(window for window in snapshot['windows'] if window['selected'])


def matching(snapshot, kind):
    return next((window for window in snapshot['windows'] if window['kind'] == kind), {})


def redact(text):
    return re.sub(r'glpat-[\w-]+', '<redacted>', text)


def script(path, text):
    path.write_text('#!/bin/sh\nset -eu\n' + text + '\n')
    path.chmod(0o700)
    return path


def glab_proxy(real, fault, args):
    """Call installed glab, with an opt-in barrier before an HTTP mutation."""
    fault = Path(fault)
    try:
        mode = fault.read_text()
    except FileNotFoundError:
        mode = ''
    publish = any(re.search(r'/draft_notes/(?:bulk_publish|\d+/publish)$', arg) for arg in args)
    create = 'POST' in args and any(arg.endswith('/draft_notes') for arg in args)
    if create and mode == 'cancel-after-one':
        fault.write_text('cancel')
    elif (mode == 'interrupt' and publish) or (mode == 'cancel' and create):
        fault.with_suffix('.waiting').write_text(str(os.getpid()))
        until(lambda: not fault.exists(), 'Driver did not release the glab barrier', 30)
    os.execv(real, [real, *args])


def x11_keys(env, window, keys):
    """Deliver real keys to a window on this run’s private Xvfb server."""
    x11 = ctypes.CDLL('libX11.so.6')
    xtest = ctypes.CDLL('libXtst.so.6')
    x11.XOpenDisplay.argtypes = [ctypes.c_char_p]
    x11.XOpenDisplay.restype = ctypes.c_void_p
    x11.XSetInputFocus.argtypes = [ctypes.c_void_p, ctypes.c_ulong, ctypes.c_int, ctypes.c_ulong]
    x11.XKeysymToKeycode.argtypes = [ctypes.c_void_p, ctypes.c_ulong]
    x11.XKeysymToKeycode.restype = ctypes.c_ubyte
    x11.XSync.argtypes = [ctypes.c_void_p, ctypes.c_int]
    x11.XCloseDisplay.argtypes = [ctypes.c_void_p]
    xtest.XTestFakeKeyEvent.argtypes = [ctypes.c_void_p, ctypes.c_uint, ctypes.c_int, ctypes.c_ulong]
    # Xlib obtains authority from the environment rather than its display argument.
    old = os.environ.get('XAUTHORITY')
    os.environ['XAUTHORITY'] = env['XAUTHORITY']
    try:
        display = expect(x11.XOpenDisplay(env['DISPLAY'].encode()), 'XTEST could not open the private display')
    finally:
        if old is None:
            del os.environ['XAUTHORITY']
        else:
            os.environ['XAUTHORITY'] = old
    try:
        x11.XSetInputFocus(display, window, 1, 0)
        for key in keys:
            keysym = {'\n': 0xff0d, '\x1b': 0xff1b}.get(key, ord(key))
            code = expect(x11.XKeysymToKeycode(display, keysym),
                          f'XTEST could not map {key!r}')
            expect(xtest.XTestFakeKeyEvent(display, code, 1, 0)
                   and xtest.XTestFakeKeyEvent(display, code, 0, 0), f'XTEST rejected {key!r}')
        x11.XSync(display, 0)
    finally:
        x11.XCloseDisplay(display)


class Frame:
    def __init__(self, driver, name):
        self.driver = driver
        self.name = name
        self.dir = driver.root / name
        self.dir.mkdir()
        # Keep the UNIX socket path short and scoped to this run.
        self.socket = driver.root / (name + '.sock')
        self.process = None
        self.confirmation_file = Path(str(self.socket) + '.confirmation')
        self.title = f'omacs-live-mr-{name}'
        self.env = dict(driver.env, OMACS_DOOM_STATE=str(self.dir / 'doom-state'),
                        OMACS_LIVE_MR_SOCKET=str(self.socket), EMACS_SERVER_NAME=str(self.socket))
        self.env['OMACS_LIVE_MR_FRAME'] = self.title

    def start(self, restore=False):
        self.socket.unlink(missing_ok=True)
        self.confirmation_file.unlink(missing_ok=True)
        argv = [EMACS, '--init-directory', str(DOOM), '--geometry', '175x53+0+0',
                '-L', str(PACKAGE), '-l', str(HERE / 'doom-state.el'), '-l', str(HERE / 'mr-probe.el')]
        if not restore:
            argv.append(str(self.driver.scratch))
        with (self.dir / 'startup.log').open('a') as out:
            self.process = subprocess.Popen(argv, env=self.env, cwd=self.driver.root, stdout=out,
                                            stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL,
                                            start_new_session=True)
        self.wait(lambda s: s['pid'] == self.process.pid and s['server'] == str(self.socket)
                  and s['graphical'] and s['doom']
                  and (restore or chosen(s)['file'] == str(self.driver.scratch)),
                  f'{self.name}: private Doom did not start', 45)
        self.driver.note('private Doom started', frame=self.name, pid=self.process.pid, argv=argv)
        root = command('xwininfo', '-name', self.title, env=self.env).stdout
        self.window = int(expect(re.search(r'Window id: (0x[0-9a-f]+)', root),
                                 'Could not locate our private X11 frame')[1], 16)

    def stop(self):
        if self.process and self.process.poll() is None and self.socket.exists():
            try:
                self.eval("(progn (run-at-time 0 nil #'kill-emacs) t)")
                self.process.wait(timeout=10)
            except (RuntimeError, OSError, subprocess.SubprocessError):
                pass
        stop(self.process)
        self.socket.unlink(missing_ok=True)

    def eval(self, form):
        expect(self.process and self.process.poll() is None and self.socket.exists(),
               f'{self.name}: private Emacs or its socket is unavailable')
        return command(CLIENT, '-s', self.socket, '--eval', form, env=self.env, timeout=8).stdout.strip()

    def value(self, form):
        result = self.eval('(base64-encode-string (encode-coding-string '
                           f"(json-serialize {form} :null-object nil) 'utf-8) t)")
        return json.loads(base64.b64decode(json.loads(result)))

    def state(self):
        return self.value('(omacs-live-mr--snapshot)')

    def wait(self, condition, detail, timeout=12):
        def read():
            expect(self.process.poll() is None, f'{self.name}: Emacs exited; see startup.log')
            if self.socket.exists():
                state = self.state()
                if condition(state):
                    return state
        return until(read, detail, timeout)

    def keys(self, keys, literal=False):
        self.driver.note('keys', frame=self.name, keys=keys, literal=literal)
        self.eval(f'(omacs-live-mr--keys {el(keys)} {el(literal)})')

    def paste(self, text):
        self.driver.note('paste', frame=self.name, text=text)
        self.eval(f'(omacs-live-mr--paste {el(text)})')

    def mini(self, pattern):
        state = self.wait(lambda s: s['mini'] and re.search(pattern, s['mini']['prompt'], re.I),
                          f'{self.name}: no minibuffer prompt matching {pattern!r}', 25)
        self.driver.note('minibuffer', frame=self.name, prompt=state['mini']['prompt'])
        return state['mini']

    def answer(self, pattern, value, *, exit_key='RET'):
        mini = self.mini(pattern)
        if value is not None:
            if mini['text']:
                self.keys('C-a C-k')
            self.keys(value, literal=True)
            self.wait(lambda s: s['mini'] and s['mini']['text'] == value,
                      f'Minibuffer did not receive {value!r}')
        self.keys(exit_key)

    def question(self, pattern):
        def read():
            try:
                prompt, short = json.loads(self.confirmation_file.read_text())
            except (FileNotFoundError, json.JSONDecodeError):
                return None
            return (prompt, short) if re.search(pattern, prompt, re.I | re.S) else None
        return until(read, f'{self.name}: no confirmation matching {pattern!r}', 25)

    def confirm(self, pattern, yes=True):
        prompt, short = self.question(pattern)
        keys = ('y' if yes else 'n') if short else ('yes\n' if yes else 'no\n')
        self.driver.note('confirmation', frame=self.name, prompt=prompt, keys=keys, transport='XTEST')
        x11_keys(self.env, self.window, keys)
        until(lambda: not self.confirmation_file.exists(), 'Confirmation did not finish', 12)
        return prompt

    def action_message(self, keys, pattern):
        before = self.state()
        self.keys(keys)
        def message(state):
            if state['commands'] <= before['commands'] or state['log'] == before['log']:
                return None
            last = state['log'].splitlines()[-1]
            return re.search(pattern, last, re.I)
        state = self.wait(message, f'{keys} did not report {pattern!r}')
        line = state['log'].splitlines()[-1]
        self.driver.note('message', message=line)
        return line

    def select(self, kind, file=None):
        selection = self.eval(f'''(let ((window (cl-find-if
                   (lambda (w) (let ((row (omacs-live-mr--buffer w)))
                    (and (equal (gethash "kind" row) {el(kind)})
                         (or (not {el(file)}) (equal (gethash "file" row) {el(file)})))))
                   (window-list nil 'nomini)))) (when window (select-window window) t))''')
        expect(selection == 't', f'{self.name}: no visible {kind} window for {file or "the current review"}')

    def abort_prompt(self):
        if self.confirmation_file.exists():
            x11_keys(self.env, self.window, '\x1b')
            until(lambda: not self.confirmation_file.exists(), 'Could not exit the previous confirmation')
        if self.state()['mini']:
            self.keys('C-g')
            self.wait(lambda s: not s['mini'], 'Could not exit the preceding minibuffer')


class Acceptance:
    def __init__(self, evidence, args):
        self.evidence, self.args = evidence, args
        self.number = 0
        self.fx = None
        self.root = Path(tempfile.mkdtemp(prefix='omacs-live-mr-'))
        self.scratch = self.root / 'scratch.txt'
        self.scratch.write_text('Private Doom merge request acceptance frame.\n')
        self.fault = self.root / 'glab-fault'
        self.frames = []
        self.xvfb = None
        self.results = {}
        self.costs = {}
        self.update = None
        self.first_round = None
        self.sibling_id = None

    def note(self, observation, **data):
        event = dict(step=self.number, at=datetime.now(timezone.utc).isoformat(timespec='milliseconds'),
                     observation=observation, **data)
        with (self.evidence / 'observations.jsonl').open('a') as log:
            print(redact(json.dumps(event, ensure_ascii=False, default=str)), file=log)

    def save(self, name, text):
        (self.evidence / name).write_text(redact(text))

    def start(self):
        self.fx = fixture.start()
        expect((Path.home() / '.config/doom').resolve() == REPO, 'Doom must load this repository')
        runtime = Path(f'/run/user/{os.getuid()}')
        self.env = {k: v for k, v in fixture.environment(self.fx).items()
                    if k in ('HOME', 'USER', 'LOGNAME', 'PATH', 'LANG', 'NO_COLOR')
                    or k.startswith(('GLAB_', 'GIT_', 'OMACS_MR_FIXTURE_'))}
        self.env.update(TERM='xterm-256color', XDG_RUNTIME_DIR=str(runtime),
                        DBUS_SESSION_BUS_ADDRESS=f'unix:path={runtime}/bus')
        if not self.args.free:
            self.env.update({k: v for k, v in os.environ.items()
                             if k in ('ANTHROPIC_API_KEY', 'OPENAI_API_KEY', 'OPENAI_CODEX_API_KEY')})
        omp = expect(shutil.which('omp'), 'Installed omp not found')
        glab = expect(shutil.which('glab'), 'Installed glab not found')
        # Only the glab process is intercepted, and only in the two fault cases.
        glab_proxy_path = script(self.root / 'glab', 'exec ' + shlex.join(
            [sys.executable, str(HERE / 'mr.py'), '--glab-proxy', glab, str(self.fault)]) + ' "$@"')
        omp_home = self.root / 'omp-home'
        agent = omp_home / '.omp/agent'
        agent.mkdir(mode=0o700, parents=True)
        if self.args.free:
            model = 'openai/gpt-4.1'
            omp_env = ['-i', f'HOME={omp_home}', f'PATH={self.env["PATH"]}', 'LC_ALL=C.UTF-8',
                       'OMP_OFFLINE=1', 'OPENAI_API_KEY=not-a-real-key']
            omp_args = ' "$@" --offline'
        else:
            model = os.environ.get('OMACS_LIVE_MR_MODEL', DEFAULT_MODEL)
            # Copy only what this run explicitly needs; never run omp with the user's agent directory.
            source = Path(os.environ.get('OMACS_LIVE_MR_AGENT_DIR', str(Path.home() / '.omp/agent')))
            (agent / 'agents').mkdir()
            shutil.copyfile(source / 'agents/review-agent.md', agent / 'agents/review-agent.md')
            omp_env = [f'HOME={omp_home}', f'XDG_CONFIG_HOME={omp_home / ".config"}',
                       f'XDG_STATE_HOME={omp_home / ".local/state"}', f'XDG_CACHE_HOME={omp_home / ".cache"}',
                       f'PI_CODING_AGENT_DIR={agent}']
            if credentials := os.environ.get('OMACS_LIVE_MR_AUTH_FILE'):
                auth_env = self.env | dict(arg.split('=', 1) for arg in omp_env)
                command(omp, 'auth', 'import', Path(credentials).expanduser().absolute(),
                        env=auth_env, cwd=self.root)
            else:
                expect(any(name in self.env for name in ('ANTHROPIC_API_KEY', 'OPENAI_API_KEY', 'OPENAI_CODEX_API_KEY')),
                       'Set OMACS_LIVE_MR_AUTH_FILE to an omp auth export, or supply provider API keys')
            (agent / 'config.yml').write_text('providers:\n  cacheWarming: off\n')
            omp_args = ' "$@"'
        if self.args.free:
            omp_env.append(f'PI_CODING_AGENT_DIR={agent}')
        # omp prints its machine-readable version only when --version is first.
        omp_path = script(self.root / 'omp', 'exec ' + shlex.join(['env', *omp_env, omp]) + omp_args)
        self.env.update(OMACS_LIVE_MR_REPOSITORIES=str(self.fx.repository_root),
                        OMACS_LIVE_MR_ROOT=str(self.root), OMACS_LIVE_MR_HOST=self.fx.address,
                        OMACS_LIVE_MR_GLAB=str(glab_proxy_path), OMACS_LIVE_MR_OMP=str(omp_path),
                        OMACS_LIVE_MR_MODEL=model, OMACS_LIVE_MR_FREE='1' if self.args.free else '0')
        display = self.root / 'display'
        with (self.root / 'xvfb.log').open('w') as out:
            self.xvfb = subprocess.Popen(['xvfb-run', '-a', '-f', self.root / 'Xauthority', '-s', '-screen 0 1920x1080x24',
                                          '/bin/sh', '-c', 'printf "%s\\n%s\\n" "$DISPLAY" "$XAUTHORITY" > "$1"; exec sleep infinity',
                                          'omacs-live-mr', display], env=self.env, stdout=out,
                                         stderr=subprocess.STDOUT, start_new_session=True)
        until(lambda: display.exists() and len(display.read_text().splitlines()) == 2, 'Xvfb did not start')
        self.env['DISPLAY'], self.env['XAUTHORITY'] = display.read_text().splitlines()
        self.note('fixture', host=self.fx.address, gitlab=self.fx.gitlab_version, glab=self.fx.glab_version,
                  mrs={k: v.url for k, v in self.fx.mrs.items()}, free=self.args.free)
        self.original_clone = self.clone_state(self.fx.projects['alpha'].reviewer_clone)
        self.frame = self.new_frame('doom')

    def new_frame(self, name):
        frame = Frame(self, name)
        self.frames.append(frame)
        frame.start()
        return frame

    def close(self):
        errors = []
        for fn in [*(frame.stop for frame in reversed(self.frames)), lambda: stop(self.xvfb)]:
            try:
                fn()
            except Exception as error:
                errors.append(str(error))
        for frame in self.frames:
            if (log := frame.dir / 'startup.log').exists():
                self.save(frame.name + '-startup.log', log.read_text(errors='replace'))
        if not self.args.keep:
            try:
                if self.fx:
                    fixture.stop(self.fx)
            except Exception as error:
                errors.append(str(error))
            finally:
                shutil.rmtree(self.root)
        else:
            self.note('preserved scratch', root=self.root, container=self.fx.container if self.fx else None)
        return errors

    def git(self, repo, *args, check=True):
        return command('git', '-C', repo, *args, env=self.env, check=check).stdout.strip()

    def clone_state(self, clone):
        return {'branch': self.git(clone, 'branch', '--show-current'), 'head': self.git(clone, 'rev-parse', 'HEAD'),
                'status': self.git(clone, 'status', '--porcelain=v1', '--untracked-files=all'),
                'files': {f.name: f.read_bytes().hex() for f in sorted(clone.iterdir()) if f.is_file()}}

    def ref(self, key):
        mr = self.fx.mrs[key]
        return self.fx.projects[mr.project].path, mr.iid

    def call_ref(self, action, key, *args, frame=None):
        project, iid = self.ref(key)
        form = f'({action} {el(project)} {iid}' + ''.join(f' {arg}' for arg in args) + ')'
        return (frame or self.frame).value(form)

    def review(self, key=PRIMARY, frame=None):
        return self.call_ref('omacs-live-mr--review', key, frame=frame)

    def wait_review(self, predicate, detail, key=PRIMARY, timeout=20):
        def read():
            view = self.review(key)
            return view if predicate(view) else None
        return until(read, detail, timeout)

    def issues(self, key=PRIMARY):
        return (self.review(key)['doc'] or {}).get('issues') or []

    def issue(self, ident, key=PRIMARY):
        return next((issue for issue in self.issues(key) if issue['id'] == ident), {})

    def tree(self, key=PRIMARY):
        return Path(expect((self.review(key)['local'] or {}).get('path'), f'{key}: worktree record is absent'))

    def planned_tree(self, key):
        mr = self.fx.mrs[key]
        clone = self.fx.projects[mr.project].reviewer_clone
        return clone.with_name(f'{clone.name}-mr-{mr.iid}')

    def listing(self, clone, *, from_directory=None):
        state = self.frame.state()
        if matching(state, 'document') and matching(state, 'code'):
            self.frame.select('code')
        self.visit((from_directory or clone) / 'invoice.py')
        commands = self.frame.state()['commands']
        self.frame.keys('C-c j v')
        state = self.frame.wait(lambda s: s['commands'] > commands and
                                chosen(s)['mode'] == 'omacs-mr-list-mode' and
                                chosen(s)['repository'] == str(clone.resolve()) and
                                chosen(s)['read-at'] and not chosen(s)['reading'],
                                f'C-c j v did not finish listing {clone.name}', 35)
        window = chosen(state)
        expect(window['buffer'] == f'*omacs-mr: {clone.name}*', f'Unexpected list buffer: {window["buffer"]}')
        expect(window['columns'] == ['MR', 'Title', 'Author', 'Updated', 'Status', 'Notes', 'Review'],
               f'Unexpected list columns: {window["columns"]}')
        return state

    def list_project(self, key):
        return self.listing(self.fx.projects[self.fx.mrs[key].project].reviewer_clone)

    def rows(self, state):
        return {(r['ref']['project'], r['ref'].get('iid')): r['cells'] for r in chosen(state)['rows'] or ()}

    def at_row(self, key):
        project, iid = self.ref(key)
        self.frame.eval(f'(omacs-live-mr--at-row {el(project)} {iid})')

    def opened(self, key=PRIMARY, pair=True, frame=None):
        frame = frame or self.frame
        file = self.review(key, frame)['file']
        view = frame.wait(lambda s: not s['mini'] and chosen(s)['kind'] == 'document' and chosen(s)['file'] == file
                          and (not pair or all(matching(s, k) for k in ('transcript', 'composer')))
                          and not self.review(key, frame)['opening'],
                          f'{key}: review document or conversation did not open', 35)
        return view

    def open_key(self, key=PRIMARY, pair=True):
        self.list_project(key)
        self.at_row(key)
        self.frame.keys('RET')
        return self.opened(key, pair)

    def open_ref(self, text, *, frame=None, keys='C-c j V', exit_key='RET'):
        frame = frame or self.frame
        frame.keys(keys)
        frame.answer(r'^Merge request', text, exit_key=exit_key)

    def document(self, key=PRIMARY, ident=None):
        self.frame.select('document', self.review(key)['file'])
        if ident:
            position = expect(self.issue(ident, key).get('begin'), f'{key}: no issue {ident}')
            self.frame.eval(f'(progn (goto-char {position}) (org-fold-show-context) (org-fold-show-entry) t)')

    def ensure_open(self, key=PRIMARY):
        if matching(self.frame.state(), 'document').get('file') != self.review(key)['file']:
            self.open_key(key)
        self.document(key)

    def finding(self, key, path, line, title, explanation=None):
        return {'title': title, 'explanation': explanation or f'The return value at {path}:{line} is incorrect.',
                'severity': Symbol('important'), 'path': path, 'line-start': line, 'line-end': line,
                'flow': 'The caller consumes this calculation.',
                'walkthrough': [{'claim': 'The calculation returns the wrong value.', 'note': 'Inspect the expression.',
                                 'path': path, 'line-start': line, 'line-end': line,
                                 'code': (self.tree(key) / path).read_text().splitlines()[line - 1] + '\n',
                                 'language': 'python'}]}

    def seed(self, key, path, line, title, *, explanation=None):
        issue = self.finding(key, path, line, title, explanation)
        return self.call_ref('omacs-live-mr--seed', key, "'" + el(issue), 'nil')

    def seed_round(self, key, issues):
        data = self.review(key)['doc']
        properties = {'number': (data.get('round') or 0) + 1, 'head': data['head'],
                      'summary': 'Acceptance precondition (no model call).', 'verdict': 'needs changes',
                      'issues': issues, 'duration': 0, 'cost': 0, 'agent-source': 'user'}
        result = self.call_ref('omacs-live-mr--seed', key, "'" + el(properties), 't')
        self.note('seeded review via document writer', key=key, issues=issues)
        return result

    def ensure_findings(self, key=PRIMARY):
        self.ensure_open(key)
        if not self.issues(key):
            expect(self.args.free or self.results.get(4, {}).get('outcome') != 'PASS',
                   'The paid review did not leave its findings')
            self.seed_round(key, [self.finding(key, path, line, f'Fixture defect in {path}')
                                  for path, line in self.fx.mrs[key].defect_lines.items()])
        return self.issues(key)

    def defect(self, path, key=PRIMARY):
        line = self.fx.mrs[key].defect_lines[path]
        return expect(next((i for i in self.issues(key) if i['path'] == path
                            and i['line-start'] <= line <= i['line-end']), None),
                      f'No finding covers {path}:{line}')

    def editor(self, ident, key=PRIMARY):
        self.document(key, ident)
        self.frame.keys('e')
        self.frame.wait(lambda s: chosen(s)['kind'] == 'editor', f'{ident}: editor did not open')

    def edit(self, ident, body, key=PRIMARY):
        self.editor(ident, key)
        self.frame.keys('C-x h C-w')
        self.frame.paste(body)
        self.frame.wait(lambda s: chosen(s)['text'] == body, f'{ident}: editor did not receive text')
        self.frame.keys('C-c C-c')
        self.wait_issue(ident, lambda i: i.get('state') == 'DRAFT' and i.get('comment') == body.strip(),
                        f'{ident}: editor did not persist {body!r}', key)

    def wait_issue(self, ident, condition, detail, key=PRIMARY, timeout=20):
        def check():
            issue = self.issue(ident, key)
            return issue if condition(issue) else None
        return until(check, detail, timeout)

    def drafts(self, key=PRIMARY):
        return [i for i in self.issues(key) if i['state'] == 'DRAFT']

    def add_drafts(self, label, count, key=PRIMARY):
        self.ensure_open(key)
        path, line = next(iter(self.fx.mrs[key].defect_lines.items()))
        ids = []
        for n in range(count):
            ident = self.seed(key, path, line, f'{label} scenario {n + 1}')
            self.edit(ident, f'{label}: acceptance comment {n + 1} for {ident}.', key)
            ids.append(ident)
        return ids

    def request_comment(self, ident, key=PRIMARY):
        self.document(key, ident)
        self.frame.keys('c')
        return self.wait_issue(ident, lambda i: i.get('state') == 'DRAFT' and i.get('comment'),
                               f'{key}: model did not write a comment for {ident}', key, 120)

    def draft_findings(self, *, model=False):
        self.ensure_findings()
        ids = []
        for path in self.fx.mrs[PRIMARY].defect_lines:
            issue = self.defect(path)
            if issue['state'] == 'OPEN':
                if model:
                    self.request_comment(issue['id'])
                else:
                    self.edit(issue['id'], f'Please correct the calculation in {path}.')
            if self.issue(issue['id'])['state'] == 'DRAFT':
                ids.append(issue['id'])
        return ids

    def catalogue(self, *, draft=True, model=False):
        self.ensure_open()
        path, line = next(iter(self.fx.mrs[PRIMARY].outside_diff_lines.items()))
        issue = next((i for i in self.issues() if i['path'] == path and i['state'] in ('OPEN', 'DRAFT', 'WAIT')), None)
        ident = issue['id'] if issue else self.seed(PRIMARY, path, line, 'Catalogue conversion loses fractional prices')
        if draft and self.issue(ident)['state'] != 'DRAFT':
            if model:
                self.request_comment(ident)
            else:
                self.edit(ident, 'Please multiply the Decimal by 100 before converting to int.')
        return ident

    def preview(self, ident=None, *, ids=None, key=PRIMARY):
        self.document(key, ident)
        if ids is not None:
            issues = self.issues(key)
            indexes = sorted(next(n for n, i in enumerate(issues) if i['id'] == target) for target in ids)
            start = issues[indexes[0]]['begin']
            end = issues[indexes[-1] + 1]['begin'] if indexes[-1] + 1 < len(issues) else None
            self.frame.eval(f'(progn (goto-char {start}) (push-mark {end or "(point-max)"} t t) t)')
        else:
            # A prior regional preview can leave the document's mark active.
            self.frame.eval('(deactivate-mark t)')
        self.frame.keys('v' if ident else 'V')
        state = self.frame.wait(lambda s: chosen(s)['kind'] == 'preview' and chosen(s)['entries']
                                and f'as {fixture.REVIEWER}' in chosen(s)['header'],
                                f'{key}: preview did not render comments and reviewer identity', 25)
        preview = chosen(state)
        self.note('preview', key=key, header=preview['header'], entries=preview['entries'], text=preview['text'])
        return preview

    def begin_send(self, key=PRIMARY):
        self.frame.keys('C-c C-c')
        self.frame.confirm(rf'Send \d+ comments? to .*? as {fixture.REVIEWER}')

    def sent(self, before, preview, key=PRIMARY, *, pending=()):
        entries = [e for e in preview['entries'] if not e['not-sent']]
        expected = {e['id'] for e in entries}
        self.wait_review(lambda s: not s['sending'] and all(self.issue(i, key).get('state') == 'SENT' for i in expected),
                         f'{key}: {sorted(expected)} not SENT after the confirmed publication', key, 35)
        after = fixture.discussions(self.fx, key)
        posted = [d for d in after if d['id'] not in before and not d['notes'][0].get('system')]
        expect(len(posted) == len(entries), f'{key}: expected {len(entries)} new threads, got {len(posted)}')
        for e in entries:
            issue = self.issue(e['id'], key)
            matches = [d for d in posted if d['id'] == issue['discussion-id']]
            expect(len(matches) == 1, f'{e["id"]}: no new thread for its recorded discussion id')
            note = matches[0]['notes'][0]
            expect(note['id'] == issue['note-id'] and note['body'] == e['body']
                   and note['author']['username'] == fixture.REVIEWER, f'{e["id"]}: GitLab note id, body or account differs')
            expected_position = e['position'] or {}
            actual_position = note.get('position') or {}
            expect(bool(expected_position) == bool(actual_position)
                   and all(actual_position.get(k) == v for k, v in expected_position.items()),
                   f'{e["id"]}: author sees position {actual_position!r}, preview named {expected_position!r}')
        actual_pending = {d['id'] for d in fixture.draft_notes(self.fx, key)}
        expect(actual_pending == set(pending), f'{key}: reviewer has pending {actual_pending}, expected {set(pending)}')
        self.note('author saw new threads; reviewer checked pending drafts', key=key, posted=posted, pending=pending)
        return len(posted)

    def close_preview(self):
        self.frame.keys('q')
        self.frame.wait(lambda s: chosen(s)['kind'] != 'preview', 'q did not leave the preview')

    def ids(self, key=PRIMARY):
        return {d['id'] for d in fixture.discussions(self.fx, key)}

    def update_to(self, head, key=PRIMARY, *, ask=False):
        self.document(key)
        self.frame.keys('U')
        if ask:
            self.frame.confirm('history was rewritten.*Move')
        self.wait_review(lambda s: not s['updating'] and s['doc']['head'] == head,
                         f'{key}: U did not record head {head}', key, 30)
        expect(self.git(self.tree(key), 'rev-parse', 'HEAD') == head, f'{key}: checkout did not reach {head}')

    def step_01(self):
        alpha = self.fx.projects['alpha'].reviewer_clone
        beta = self.fx.projects['beta'].reviewer_clone
        state = self.listing(alpha)
        window = chosen(state)
        expected = {self.ref(k) for k, mr in self.fx.mrs.items() if mr.project == 'alpha'}
        expect(set(self.rows(state)) == expected, f'Wrong Alpha rows: {self.rows(state)!r}')
        header = f'{self.fx.address} as {fixture.REVIEWER} · {self.ref(PRIMARY)[0]} · {len(expected)} open'
        expect(window['header'].startswith(header), f'Unexpected Alpha account header: {window["header"]}')
        self.frame.keys('t')
        hidden = self.frame.wait(lambda s: set(self.rows(s)) == expected - {self.ref('draft')},
                                 't did not hide only the Alpha draft')
        self.frame.keys('m')
        mine = self.frame.wait(lambda s: set(self.rows(s)) == {self.ref('collision')},
                              'm did not keep only the Alpha MR naming the reviewer')
        state = self.listing(beta)
        beta_window = chosen(state)
        expect(set(self.rows(state)) == {self.ref('assigned')}, f'Wrong Beta rows: {self.rows(state)!r}')
        header = f'{self.fx.address} as {fixture.REVIEWER} · {self.ref("assigned")[0]} · 1 open'
        expect(beta_window['header'].startswith(header) and 'drafts hidden' not in beta_window['header']
               and 'assigned to me' not in beta_window['header'], f'Unexpected Beta header: {beta_window["header"]}')
        state = self.listing(alpha)
        expect(set(self.rows(state)) == {self.ref('collision')}, 'Alpha filters did not survive switching lists')
        self.frame.keys('m t')
        self.frame.wait(lambda s: set(self.rows(s)) == expected, 'Could not clear Alpha list filters')
        off_host = chosen(self.listing(self.fx.other_clone))
        rows = off_host['rows']
        expect(len(rows) == 1 and rows[0]['ref'].get('iid') is None
               and f'No remote on omacs-mr-hosts ({self.fx.address}); remote hosts: elsewhere.invalid' in rows[0]['cells'][1],
               f'Unexpected row for the unlisted host: {rows!r}')
        self.visit(self.scratch)
        outside = self.frame.action_message('C-c j v', r'local Git repository.*C-c j V')
        expect(chosen(self.frame.state())['file'] == str(self.scratch), 'List replaced the file outside a repository')
        self.note('repository lists and filters', alpha=window, hidden=chosen(hidden)['rows'],
                  mine=chosen(mine)['rows'], beta=beta_window, unlisted_host=off_host, outside=outside)
        doctor_init = self.root / 'doctor.el'
        doctor_init.write_text('''(setq omacs-mr-hosts (list (getenv "OMACS_LIVE_MR_HOST"))
                   omacs-mr-repository-roots (list (getenv "OMACS_LIVE_MR_REPOSITORIES"))
                   omacs-mr-directory (expand-file-name "reviews" (getenv "OMACS_LIVE_MR_ROOT"))
                   omacs-mr-state-directory (expand-file-name "mr-state" (getenv "OMACS_LIVE_MR_ROOT"))
                   omacs-sched-directory (expand-file-name "unused-scheduler" (getenv "OMACS_LIVE_MR_ROOT"))
                   omacs-sched-state-directory (expand-file-name "unused-scheduler-state" (getenv "OMACS_LIVE_MR_ROOT")))''')
        launcher = script(self.root / 'doctor-emacs', 'exec ' + shlex.join(
            [EMACS, '-q', '--no-site-file', '--batch', '-L', str(PACKAGE), '-l', str(doctor_init)]) + ' "$@"')
        result = command(DOOM / 'bin/doom', 'doctor', env=dict(self.env, EMACS=str(launcher)),
                         cwd=self.root, check=False, timeout=120)
        report = result.stdout + result.stderr
        self.save('01-doom-doctor.txt', report)
        expect(self.fx.glab_version in report and self.fx.gitlab_version in report
               and '3 repositories scanned, 2 on configured hosts, 2 resolved by glab' in report,
               'Doom doctor did not report the fixture glab version, GitLab version and 3/2/2 scan')
        return f'Alpha: {len(expected)} open MRs, t hid the draft, m kept the reviewer MR; Beta: 1 MR; unlisted host and no-repo refusal; doctor 3/2/2'

    def step_02(self):
        state = self.open_key()
        review = self.review()
        data = review['doc']
        label = data['label']
        path = self.tree()
        mr = self.fx.mrs[PRIMARY]
        clone = self.fx.projects['alpha'].reviewer_clone
        expect(path == self.planned_tree(PRIMARY) and path.is_dir(), f'Worktree is not beside the clone: {path}')
        expect(self.git(path, 'branch', '--show-current') == mr.source_branch
               and self.git(path, 'rev-parse', 'HEAD') == mr.head_sha
               and self.git(path, 'rev-parse', '--abbrev-ref', '@{upstream}') == f'origin/{mr.source_branch}',
               'Review worktree did not select and track its source branch')
        expect(self.clone_state(clone) == self.original_clone, 'Opening the review changed the dirty clone')
        kinds = {w['kind'] for w in state['windows']}
        expect(len(state['windows']) == 4 and kinds == {'transcript', 'composer', 'document', 'code'}
               and state['workspace'] == label, f'Wrong review workspace or layout: {state["workspace"]}, {kinds}')
        view = self.wait_review(lambda s: s['doc'].get('threads'), 'Fixture thread did not reach the review document')
        expect('Provide examples for invoice totals' in matching(self.frame.state(), 'document')['text']
               and fixture.THREAD_BODY in matching(self.frame.state(), 'document')['text']
               and not view['doc'].get('issues'), 'The document lacks the description/thread or already has issues')
        return f'{label}: four windows; {path.name} tracks origin/{mr.source_branch}; dirty clone unchanged'

    def step_03(self):
        self.ensure_open()
        data = self.review()['doc']
        session = self.wait_review(lambda s: s['session'] and s['session']['initialized'] and s['session']['id'],
                                   'The initial review session did not initialize')['session']['id']
        for reference in (f'{self.ref(PRIMARY)[0]}!{self.ref(PRIMARY)[1]}', self.fx.mrs[PRIMARY].url):
            self.list_project(PRIMARY)
            self.open_ref(reference)
            state = self.opened()
            expect(state['workspace'] == data['label'] and self.review()['session']['id'] == session,
                   f'{reference}: reopened the wrong workspace or session')
        self.frame.select('transcript')
        self.frame.keys('C-x 1')
        self.frame.wait(lambda s: chosen(s)['kind'] == 'transcript'
                        and {w['kind'] for w in s['windows']} == {'transcript', 'composer'},
                        'C-x 1 did not maximize the conversation pair')
        self.open_ref(None)
        state = self.opened()
        expect(len(state['windows']) == 4 and self.review()['session']['id'] == session,
               'Default reference did not restore all four windows and the same session')
        return 'Both reference formats selected the same session; the default recovered the four-window layout'

    def start_round(self, key=PRIMARY):
        self.document(key)
        self.frame.keys('r')
        self.wait_review(lambda s: s['round'], f'{key}: no round started')

    def finish_round(self, number, key=PRIMARY, timeout=180):
        return self.wait_review(lambda s: not s['round'] and (s['doc'] or {}).get('round') == number,
                                f'{key}: completed round {number} did not reach the document', key, timeout)['doc']

    def step_04(self):
        self.ensure_open()
        started = time.monotonic()
        self.start_round()
        self.frame.action_message('r', 'review round is running')
        self.frame.wait(lambda s: 'Review merge request' in matching(s, 'transcript').get('text', '')
                        and 'task' in matching(s, 'transcript').get('cards', [])
                        and 'review-agent' in matching(s, 'transcript').get('text', '')
                        and re.search(r'reviewing \d+:\d\d', matching(s, 'document')['header']),
                        'Review prompt, reviewer tool card or elapsed header was not displayed', 35)
        data = self.finish_round(1, timeout=max(0, 180 - (time.monotonic() - started)))
        defects = {path: self.defect(path)['id'] for path in self.fx.mrs[PRIMARY].defect_lines}
        expect(not any(re.search(r'single.store|several stores', i['title'] + ' ' + i['explanation'], re.I)
                       for i in data['issues']), 'The findings repeated the existing README thread')
        history = next((row for row in data['history'] if 'Reviewer' in row and 'Round 1' in row), '')
        expect(re.search(r'Reviewer \d+:\d\d, \$\d+\.\d\d', history), 'History lacks reviewer duration and cost')
        return f'{defects}; duplicate thread absent; {history}'

    def step_05(self):
        self.ensure_findings()
        self.document()
        self.frame.eval('(goto-char (point-min))')
        self.frame.keys('n')
        issue = self.issues()[0]
        path = self.tree() / issue['path']
        state = self.frame.wait(lambda s: chosen(s)['kind'] == 'document'
                                and any(w['kind'] == 'code' and w['file'] == str(path)
                                        and w['line'] == issue['line-start'] for w in s['windows']),
                                'n did not peek at the issue lines with focus still in the document')
        expect(chosen(state)['point'] == issue['begin'], 'n did not move the document point to the first issue')
        expect(issue.get('explanation') and issue.get('walkthrough'), 'Missing issue explanation or walkthrough')
        for item in issue['walkthrough']:
            lines = (self.tree() / item['path']).read_text().splitlines(keepends=True)
            expect(item['code'].rstrip('\n') == ''.join(lines[item['line-start'] - 1:item['line-end']]).rstrip('\n'),
                   'A walkthrough step did not show its exact committed lines')
        self.frame.keys('RET')
        self.frame.wait(lambda s: chosen(s)['file'] == str(path) and chosen(s)['line'] == issue['line-start'],
                        'RET on issue did not select its place')
        self.document(ident=issue['id'])
        item = issue['walkthrough'][0]
        head = self.review()['doc']['head']
        place = f"[[omacs-mr:{head}:{item['path']}::{item['line-start']}"
        self.frame.eval(f'(progn (org-fold-show-subtree) (search-forward {el(place)}) (goto-char (match-beginning 0)))')
        self.frame.keys('RET')
        self.frame.wait(lambda s: chosen(s)['file'] == str(self.tree() / item['path'])
                        and chosen(s)['line'] == item['line-start'], 'RET on the walkthrough link did not visit the file')
        self.document(ident=issue['id'])
        self.frame.keys('=')
        def at_issue_hunk(snapshot):
            window = chosen(snapshot)
            if window['kind'] == 'diff':
                previous = window['text'][:window['point'] - 1].rsplit('diff --git ', 1)[-1]
                return f'b/{issue["path"]}' in previous and window['text'][window['point'] - 1:].startswith('@@')
        self.frame.wait(at_issue_hunk, '= did not select the issue’s hunk')
        self.document()
        self.frame.keys('D')
        self.frame.wait(lambda s: chosen(s)['kind'] == 'diff' and chosen(s)['text'].count('diff --git') >= 3,
                        'D did not show the whole diff')
        return f'{issue["id"]}: n peeked; RET selected code and walkthrough place; = and D showed diffs'

    def step_06(self):
        self.ensure_open()
        ids = [i['id'] for i in self.issues() if i['state'] == 'OPEN']
        if len(ids) < 3:
            ids.append(self.catalogue(draft=False))
        expect(len(set(ids)) >= 3, 'Need three OPEN issues to exercise c and the two-issue C')
        first = ids[0]
        self.document(ident=first)
        self.frame.keys('s')
        self.wait_issue(first, lambda i: i.get('state') == 'SKIP', 's did not skip')
        self.document(ident=first)
        self.frame.keys('s')
        self.wait_issue(first, lambda i: i.get('state') == 'OPEN', 'second s did not reopen')
        second = ids[1]
        self.document(ident=second)
        self.frame.keys('c')
        self.wait_issue(second, lambda i: i.get('state') == 'WAIT', 'c did not record WAIT')
        comment = self.wait_issue(second, lambda i: i.get('state') == 'DRAFT' and i.get('comment'),
                                  'c did not store the model comment', timeout=100)
        self.frame.wait(lambda s: all(tool in matching(s, 'transcript').get('cards', [])
                                     for tool in ('emacs_review_state', 'emacs_review_comment')),
                        'The transcript lacks the two comment tool cards')
        self.edit(second, 'A changed sentence from the draft editor.\n\n' + comment['comment'])
        remaining = [i['id'] for i in self.issues() if i['state'] == 'OPEN']
        expect(len(remaining) >= 2, 'Need two OPEN issues before C')
        self.document()
        self.frame.keys('C')
        for ident in remaining:
            self.wait_issue(ident, lambda i: i.get('state') == 'DRAFT' and i.get('comment'),
                            f'C left {ident} without a draft', timeout=120)
        self.document(ident=remaining[-1])
        self.frame.keys('k')
        self.frame.confirm(r'Drop the comment of')
        self.wait_issue(remaining[-1], lambda i: i.get('state') == 'OPEN' and not i.get('comment'), 'k did not drop draft')
        return f'{first} skipped/reopened; {second} waited, drafted and edited; C drafted {remaining}; k dropped one'

    def converse(self, text):
        self.frame.select('composer')
        self.frame.paste(text)
        self.frame.wait(lambda s: text in chosen(s)['text'], 'Composer did not receive the prompt')
        self.frame.keys('RET')

    def step_07(self):
        self.ensure_open()
        before = self.issue('I1')
        third = self.issue('I3')
        expect(before and third and before['line-start'] > 1, 'Need located I1 and I3 for the conversation')
        self.converse('Issue I1 is less severe than reported: make it a suggestion, and its range should start one line earlier.')
        after = self.wait_issue('I1', lambda i: i.get('severity') == 'suggestion'
                                and i.get('line-start') == before['line-start'] - 1, 'Conversation did not amend I1', timeout=120)
        ignore = {'severity', 'line-start', 'lines', 'code', 'changes', 'begin'}
        expect({k: v for k, v in before.items() if k not in ignore} == {k: v for k, v in after.items() if k not in ignore},
               'The conversation changed more than I1 priority and range start')
        text = matching(self.frame.state(), 'document')['text']
        expect('[#C]' in text and 'Changes by the conversation' in text
               and after.get('changes') and str(before['line-start']) in str(after['changes'])
               and before['severity'] in str(after['changes']).lower(), 'I1 priority or prior values not displayed')
        self.converse('Withdraw issue I3.')
        self.wait_issue('I3', lambda i: i.get('withdrawn') and i.get('state') == third['state'],
                        'I3 withdrawal mark or unchanged state absent', timeout=120)
        return 'I1 became [#C] and starts one line earlier; earlier values retained; I3 marked withdrawn'

    def step_08(self):
        issue = self.ensure_findings()[0]
        self.editor(issue['id'])
        self.frame.keys('C-x h')
        self.frame.paste('A proposed comment.\n/approve\n')
        message = self.frame.action_message('C-c C-c', r'(?:line 2.*(?:quick action|approve)|(?:quick action|approve).*line 2)')
        expect(chosen(self.frame.state())['kind'] == 'editor' and self.issue(issue['id'])['state'] == issue['state'],
               'Invalid comment left the editor or changed the document')
        self.frame.keys('C-c C-k')
        self.frame.wait(lambda s: chosen(s)['kind'] != 'editor', 'Could not leave the rejected comment editor')
        return message

    def step_09(self):
        self.ensure_findings()
        defects = self.draft_findings(model=not self.args.free)
        general = self.catalogue(model=not self.args.free)
        single = self.preview(defects[0])
        entry = single['entries'][0]
        issue = self.issue(defects[0])
        code = (self.tree() / issue['path']).read_text().splitlines()[issue['line-start'] - 1]
        expect(len(single['entries']) == 1 and entry['id'] == issue['id'] and code in single['text'],
               'v did not show only the selected comment and code')
        self.close_preview()
        all_drafts = self.preview()
        expect({e['id'] for e in all_drafts['entries']} == {i['id'] for i in self.drafts()}
               and 'general comment' in all_drafts['text']
               and any(e['id'] == general and not e['position'] for e in all_drafts['entries']),
               'V did not preview all drafts including the out-of-diff general comment')
        self.close_preview()
        pair = [i['id'] for i in self.drafts()][:2]
        region = self.preview(ids=pair)
        expect({e['id'] for e in region['entries']} == set(pair), 'Regional V did not select the two issues')
        self.close_preview()
        return f'v showed {issue["id"]}; V included general {general}; regional V showed {pair}'

    def step_10(self):
        ids = self.draft_findings()
        ident = expect(ids, 'No positioned DRAFT issue for single send')[0]
        before = self.ids()
        preview = self.preview(ident)
        expect(len(preview['entries']) == 1 and preview['entries'][0]['position'], 'v did not show one positioned draft')
        self.begin_send()
        self.sent(before, preview)
        self.close_preview()
        return f'{ident} is SENT; author sees one positioned thread at {preview["entries"][0]["position"]}'

    def step_11(self):
        self.ensure_findings()
        self.draft_findings()
        self.catalogue()
        before = self.ids()
        preview = self.preview()
        expect(len(preview['entries']) == len(self.drafts()), 'V did not include every remaining DRAFT')
        self.begin_send()
        count = self.sent(before, preview)
        self.close_preview()
        sent = sum(i['state'] == 'SENT' for i in self.issues())
        self.list_project(PRIMARY)
        self.frame.wait(lambda s: f'{sent} sent' in self.rows(s).get(self.ref(PRIMARY), [''])[-1],
                        f'List row did not count {sent} sent comments')
        return f'{count} new threads at previewed positions, no reviewer drafts, {sent} sent in list row'

    def step_12(self):
        self.ensure_open()
        handmade = fixture.create_draft_note(self.fx)
        ident, = self.add_drafts('Hand-made draft', 1)
        before = self.ids()
        preview = self.preview(ident)
        self.frame.wait(lambda s: 'will stay pending' in chosen(s)['header']
                        and fixture.DRAFT_NOTE[:40] in chosen(s)['header'], 'Preview did not identify the hand-made draft')
        self.begin_send()
        self.sent(before, preview, pending=(handmade['id'],))
        self.close_preview()
        fixture.delete_draft_note(self.fx, handmade['id'])
        return f'{ident} published; independent draft {handmade["id"]} remained pending'

    def arm(self, mode):
        self.fault.with_suffix('.waiting').unlink(missing_ok=True)
        self.fault.write_text(mode)

    def fault_pid(self):
        waiting = self.fault.with_suffix('.waiting')
        return int(until(lambda: waiting.read_text() if waiting.exists() else '',
                         'glab did not reach the mutation barrier', 20))

    def step_13(self):
        ids = self.add_drafts('Interrupted send', 2)
        before = self.ids()
        preview = self.preview(ids=ids)
        self.arm('interrupt')
        try:
            self.begin_send()
            pid = self.fault_pid()
            pending = {i: self.issue(i)['draft-id'] for i in ids}
            expect(all(pending.values()) and set(pending.values()) == {d['id'] for d in fixture.draft_notes(self.fx)},
                   'Draft ids were not persisted before publication')
            os.kill(pid, signal.SIGKILL)
            self.wait_review(lambda s: not s['sending'], 'Interrupted glab did not end the send')
        finally:
            self.fault.unlink(missing_ok=True)
        expect(self.ids() == before and all(self.issue(i)['state'] == 'DRAFT'
                   and self.issue(i)['draft-id'] == pending[i] for i in ids), 'Interruption lost pending ids or published notes')
        self.document()
        preview = self.preview(ids=ids)
        self.begin_send()
        self.sent(before, preview)
        self.close_preview()
        return f'Interruption retained {pending}; retry published each body once'

    def step_14(self):
        self.ensure_findings()
        ident = self.add_drafts('External change', 1)[0]
        self.document(ident=ident)
        path = Path(self.review()['file'])
        external = 'External process changed the review document.'
        before = path.read_text()
        changed = before.replace('External change scenario 1', external, 1)
        expect(changed != before, 'Could not locate the title to edit externally')
        path.write_text(changed)
        self.frame.action_message('e', r'changed on disk.*g reads it again')
        self.frame.keys('g')
        self.frame.wait(lambda s: external in matching(s, 'document').get('text', ''), 'g did not reload the changed title')
        expect(self.issue(ident)['title'] == external, 'Reloaded document did not parse the external title')
        return 'e refused the changed file and named g; g read the external title'

    def step_15(self):
        self.ensure_findings()
        moved = self.catalogue()
        self.fixed_id = self.defect('invoice.py')['id']
        self.surviving_id = self.defect('inventory.py')['id']
        old_line = self.issue(self.surviving_id)['line-start']
        old = self.review()['doc']['head']
        self.update = fixture.push_update(self.fx)
        head = self.update['diff_refs']['head_sha']
        expect(old != head, 'Author push did not change the head')
        # The detail endpoint can expose the new diff before the list
        # endpoint, and Doom's list deliberately does not poll in this run.
        fixture.await_list_head(self.fx, head)
        self.note('reviewer API list shows the pushed head', head=head)
        self.listing(self.fx.projects['alpha'].reviewer_clone, from_directory=self.tree())
        state = self.frame.wait(lambda s: 'changed' in self.rows(s).get(self.ref(PRIMARY), [''])[-1],
                                'List row did not report changed')
        self.note('changed row from the review worktree', buffer=chosen(state)['buffer'],
                  row=self.rows(state)[self.ref(PRIMARY)], update=self.update)
        self.ensure_open()
        preview = self.preview()
        expect(moved in {e['id'] for e in preview['entries']}, 'Stale V did not show the remaining comment')
        self.frame.wait(lambda s: 'changed on GitLab' in chosen(s)['header'] and 'U' in chosen(s)['header'],
                        'V did not show that the preview is stale and needs U')
        self.frame.action_message('C-c C-c', r'changed.*\bU\b')
        self.close_preview()
        self.update_to(head)
        expect(command('git', '-C', self.tree(), 'merge-base', '--is-ancestor', old, head,
                       env=self.env, check=False).returncode == 0
               and self.git(self.tree(), 'branch', '--show-current') == self.fx.mrs[PRIMARY].source_branch,
               'U did not fast-forward the review branch')
        surviving = self.issue(self.surviving_id)
        actual = self.update['defect_lines']['inventory.py']
        expect(surviving['line-start'] == old_line + 2
               and surviving['line-start'] <= actual <= surviving['line-end'], 'Untouched issue did not carry by +2 lines')
        expect(self.issue(moved)['placed'] == 'moved', 'Changed issue was not marked PLACED: moved')
        preview = self.preview()
        expect('Not sent' in preview['text'] and any(e['id'] == moved and e['not-sent'] for e in preview['entries']),
               'Moved draft was not under Not sent')
        self.close_preview()
        self.moved_id = moved
        self.document(ident=moved)
        self.frame.keys('k')
        self.frame.confirm('Drop the comment of')
        self.wait_issue(moved, lambda i: i.get('state') == 'OPEN', 'Could not reopen moved issue for the second round')
        return f'Changed row and stale preview named U; {old[:8]} fast-forwarded to {head[:8]}; {moved} moved; survivor +2 lines'

    def step_16(self):
        expect(self.update, 'Requires the author push in step 15')
        self.ensure_open()
        self.start_round()
        data = self.finish_round(2)
        fixed = self.issue(self.fixed_id)
        survivor = self.issue(self.surviving_id)
        moved = self.issue(self.moved_id)
        new_line = self.update['new']['inventory.py']
        expect(fixed['state'] == 'FIXED', f'{self.fixed_id} was not FIXED')
        expect(survivor['state'] == 'SENT' and survivor.get('later-rounds'), f'{self.surviving_id} did not stay SENT with a later note')
        expect(moved['state'] == 'OPEN' and moved.get('placed') != 'moved'
               and moved['line-start'] <= self.update['moved']['catalog.py'] <= moved['line-end'],
               f'{self.moved_id} did not recover a place')
        new = expect(next((i['id'] for i in data['issues'] if i['state'] == 'OPEN' and i['round'] == 2
                           and i['path'] == 'inventory.py' and i['line-start'] <= new_line <= i['line-end']), None),
                     f'No new OPEN issue at inventory.py:{new_line}')
        expect(AUTHOR_REPLY in matching(self.frame.state(), 'document')['text'], 'Threads lacks the author reply')
        return f'{self.fixed_id} FIXED; {self.surviving_id} SENT; {self.moved_id} re-placed; {new} new; author reply visible'

    def step_17(self):
        self.ensure_open()
        key = PRIMARY
        path = self.tree(key)
        old = self.review(key)['doc']['head']
        missed = fixture.rebase(self.fx, key, added_path='target-intermediate.txt')['head_sha']
        new = fixture.rebase(self.fx, key)['head_sha']
        self.update_to(new, key, ask=True)
        expect(self.git(path, 'rev-parse', 'HEAD') == new and old != new, 'Confirmed force-push did not move the worktree')
        expect(command('git', '-C', path, 'cat-file', '-e', f'{missed}^{{commit}}',
                       env=self.env, check=False).returncode != 0,
               'Intermediate API version unexpectedly exists in the reviewer clone')
        branch = self.git(path, 'branch', '--show-current')
        self.git(path, 'commit', '--allow-empty', '-qm', 'Reviewer local-only commit')
        local = self.git(path, 'rev-parse', 'HEAD')
        try:
            self.document(key)
            self.frame.action_message('U', rf'commits of its own.*{local}')
            expect(self.git(path, 'rev-parse', 'HEAD') == local, 'U moved a review branch with a local commit')
        finally:
            # Keep the commit under its own name rather than making it unreachable.
            self.git(path, 'switch', '-qc', 'accept-local-commit')
            self.git(path, 'update-ref', f'refs/heads/{branch}', new, local)
            self.git(path, 'switch', '-q', branch)
        name = 'target-untracked-collision.txt'
        file = path / name
        local_content = b'Untracked and owned by the reviewer.\n'
        file.write_bytes(local_content)
        try:
            rebased = fixture.rebase(self.fx, key, added_path=name)['head_sha']
            self.document(key)
            self.frame.keys('U')
            self.frame.confirm('history was rewritten.*Move')
            self.frame.wait(lambda s: re.search(rf'(?:overwritten|untracked).*?{name}|{name}.*?overwritten',
                                                s['log'], re.S | re.I), 'U did not report Git’s untracked collision')
            expect(file.read_bytes() == local_content and self.git(path, 'rev-parse', 'HEAD') == new,
                   'U changed the untracked bytes or moved HEAD despite the collision')
        finally:
            if file.is_file() and file.read_bytes() == local_content:
                file.unlink()
        self.update_to(rebased, key, ask=True)
        return f'Moved on rewrite; U refused local commit {local[:9]}; untracked {name} preserved'

    def step_18(self):
        self.ensure_open()
        path = self.tree()
        branch = self.git(path, 'branch', '--show-current')
        head = self.git(path, 'rev-parse', 'HEAD')
        clone = self.fx.projects['alpha'].reviewer_clone
        before = self.clone_state(clone)
        self.git(path, 'switch', '-qc', 'accept-switched')
        self.document()
        self.frame.action_message('r', r'worktree is on accept-switched.*U switches it back')
        expect('worktree is on accept-switched' in matching(self.frame.state(), 'document')['header'],
               'Header did not report the externally switched branch')
        self.document()
        self.frame.keys('U')
        until(lambda: self.git(path, 'branch', '--show-current') == branch, 'U did not switch the worktree back', 25)
        self.wait_review(lambda s: not s['updating'], 'Branch switch did not finish')
        expect(self.clone_state(clone) == before, 'Switching back changed the original clone')
        shutil.rmtree(path)
        self.document()
        self.frame.keys('U')
        until(lambda: path.is_dir() and (path / '.git').exists(), 'U did not recreate the externally removed tree', 25)
        self.wait_review(lambda s: not s['updating'], 'Worktree recreation did not finish')
        expect(self.git(path, 'branch', '--show-current') == branch and self.git(path, 'rev-parse', 'HEAD') == head,
               'Recreated worktree differs in branch or HEAD')
        expect(self.clone_state(clone) == before, 'Recreating the worktree changed the original clone')
        return 'Wrong branch shown and r refused; U switched back and recreated the deleted directory; clone unchanged'

    def step_19(self):
        clone = self.fx.projects['alpha'].reviewer_clone
        old = self.clone_state(clone)
        self.git(clone, 'stash', 'push', '--include-untracked', '-qm', 'Preserve fixture clone changes')
        try:
            self.git(clone, 'switch', '-qc', 'accept-rebase-base', 'main')
            file = clone / 'README.md'
            file.write_text('Conflicting edit on the target.\n')
            self.git(clone, 'commit', '-qam', 'Target changes README')
            self.git(clone, 'switch', '-qc', 'accept-rebase-side', 'main')
            file.write_text('Conflicting edit on the source.\n')
            self.git(clone, 'commit', '-qam', 'Source changes README')
            result = command('git', '-C', clone, 'rebase', 'accept-rebase-base', env=self.env, check=False)
            expect(result.returncode and 'CONFLICT' in result.stdout, 'Could not prepare a conflicted rebase')
            before = self.git(clone, 'status')
            expect('rebase in progress' in before and not self.planned_tree('second').exists(), 'Bad rebase/worktree preconditions')
            self.open_key('second')
            expect(self.tree('second').is_dir() and self.git(clone, 'status') == before,
                   'Opening second MR did not create its worktree with the rebase untouched')
        finally:
            self.git(clone, 'rebase', '--abort', check=False)
            self.git(clone, 'switch', '-q', old['branch'])
            self.git(clone, 'stash', 'pop', '-q')
        expect(self.clone_state(clone) == old, 'Fixture rebase cleanup did not restore the dirty clone')
        return 'Second MR acquired its own worktree while original git status stayed in the same conflicted rebase'

    def step_20(self):
        self.list_project('fork')
        self.at_row('fork')
        self.frame.keys('RET')
        self.frame.question('comes from a fork')
        expect(not self.planned_tree('fork').exists(), 'Fork worktree was made before asking')
        self.frame.confirm('comes from a fork')
        self.opened('fork')
        fork = self.tree('fork')
        expect(self.git(fork, 'branch', '--show-current') == self.fx.mrs['fork'].source_branch,
               'Fork worktree branch differs from the fork source branch')
        state = self.open_key('collision')
        branch = f'mr/{self.fx.mrs["collision"].iid}'
        expect(self.git(self.tree('collision'), 'branch', '--show-current') == branch
               and f'branch {branch}' in matching(state, 'document')['header'], 'Branch collision not shown as mr/IID')
        self.list_project('agent')
        self.at_row('agent')
        self.frame.keys('RET')
        self.frame.confirm(r'changes.*\.omp/agents/review-agent\.md', yes=False)
        self.opened('agent', pair=False)
        expect(not self.planned_tree('agent').exists() and not self.review('agent')['session'],
               'Declining project agent config still made a worktree or session')
        return f'Fork waited for yes; branch collision selected {branch}; declining project agent left only the document'

    def visit(self, file):
        self.frame.keys('C-x C-f')
        self.frame.answer(r'Find file:', str(file))
        self.frame.wait(lambda s: chosen(s)['file'] == str(file), f'Did not visit {file}')

    def step_21(self):
        origin = 'MR acceptance origin'
        self.frame.eval(f'(+workspace-switch {el(origin)} t)')
        self.open_ref(self.fx.mrs[PRIMARY].url)
        self.opened()
        label = self.review()['doc']['label']
        original_id = self.wait_review(lambda s: s['session'] and s['session']['initialized']
                                       and s['session']['id'], 'The review session did not initialize')['session']['id']
        self.frame.keys('q')
        self.frame.wait(lambda s: s['workspace'] != label and s['workspace'] == origin,
                        f'q did not return to origin workspace {origin!r}')
        clone = self.fx.projects['alpha'].reviewer_clone
        self.visit(clone / 'invoice.py')
        self.frame.keys('C-c j c')
        project_session = self.frame.wait(lambda s: any(x['live'] and not x['ref'] and Path(x['root']) == clone
                                                          and x['id'] == chosen(s)['session'] for x in s['sessions']),
                                          'Clone code did not open its own conversation')
        expect(chosen(project_session)['kind'] == 'composer', 'Clone did not select its composer')
        self.open_ref(self.fx.mrs[PRIMARY].url)
        self.opened()
        self.frame.select('code')
        self.visit(self.tree() / 'invoice.py')
        self.frame.keys('C-c j c')
        self.frame.wait(lambda s: chosen(s)['kind'] == 'composer' and chosen(s)['session'] == original_id,
                        'Worktree key did not select the review conversation')
        self.frame.select('composer')
        self.frame.keys('C-c j n')
        state = self.frame.wait(lambda s: chosen(s)['kind'] == 'composer' and chosen(s)['session']
                                and chosen(s)['session'] != original_id, 'New session replaced the review session')
        sibling = chosen(state)['session']
        self.sibling_id = sibling
        expect(any(x['id'] == original_id and x['live'] for x in state['sessions']), 'Review session did not remain live')
        self.open_ref(self.fx.mrs[PRIMARY].url)
        state = self.opened()
        expect(matching(state, 'composer')['session'] == original_id and state['workspace'] == label,
               'Reopening did not show the original review composer, document and workspace')
        return f'q returned to {origin}; clone uses its project; worktree uses {original_id}; new session {sibling} is separate'

    def step_22(self):
        self.ensure_open()
        ref = self.review()
        session = expect(ref['session'], 'No review session to save')
        journal = Path(expect(session['file'], 'No session journal to save'))
        expect(journal.is_file(), 'No paid turn persisted a review journal before restart')
        doc_path = ref['file']
        label = ref['doc']['label']
        self.frame.keys('M-x')
        self.frame.answer('^M-x', 'doom/quicksave-session')
        session_path = Path(json.loads(self.frame.eval('(doom-session-file)')))
        until(session_path.is_file, 'Doom did not write its private saved session')
        expect(session_path.is_relative_to(self.root), f'Doom session escaped the scratch tree: {session_path}')
        self.frame.eval("(progn (run-at-time 0 nil #'kill-emacs) t)")
        self.frame.process.wait(timeout=20)
        self.frame.start(restore=True)
        state = self.frame.wait(lambda s: s['workspace'] == label and matching(s, 'document').get('file') == doc_path
                                and matching(s, 'document')['readonly'] and matching(s, 'transcript')
                                and matching(s, 'composer'), 'Doom restart did not restore the read-only review and conversation', 40)
        expect(any(s['file'] == str(journal) and s['live'] for s in state['sessions']), 'Doom did not resume the saved journal')
        ident = self.seed(PRIMARY, 'catalog.py', self.update['moved']['catalog.py'], 'Restart comment check')
        self.request_comment(ident)
        return f'Saved Doom session restored {label} and the same journal; c drafted {ident}'

    def step_23(self):
        self.ensure_open()
        path = self.tree()
        label = self.review()['doc']['label']
        branch = self.git(path, 'branch', '--show-current')
        # The normal paid reviewer may leave caches; for an unpaid lane exercise the
        # same removal inventory with a harmless untracked cache in the worktree.
        caches = [name for name in self.git(path, 'ls-files', '--others', '--exclude-standard').splitlines()
                  if re.search(r'cache|\.pyc$', name, re.I)]
        if self.args.free and not caches:
            cache = path / '.accept-review-cache'
            cache.write_text('Private fixture cache left before Q.\n')
            caches = [cache.name]
        drafts = self.drafts()
        ident = drafts[0]['id'] if drafts else self.add_drafts('Merge refusal', 1)[0]
        fixture.merge(self.fx)
        self.document()
        self.frame.keys('g')
        self.frame.wait(lambda s: 'merge request merged' in matching(s, 'document')['header'], 'g did not show merged state')
        self.frame.action_message('r', r'merged.*reading only')
        self.frame.action_message('U', r'merge request merged')
        before = self.ids()
        self.preview(ident)
        self.frame.action_message('C-c C-c', r'merged.*reading only')
        expect(self.ids() == before, 'A send published after merge')
        self.close_preview()
        self.document()
        sibling = next((s for s in self.frame.state()['sessions']
                        if s['live'] and s['id'] and s['id'] == self.sibling_id), None)
        self.frame.keys('Q')
        if sibling:
            # Doom closes the workspace's ordinary transcript as well. RF56
            # requires its own consent; this is not the stopped review session.
            self.frame.confirm(rf'Stop omp for {re.escape(sibling["label"])} too\?')
            self.note('confirmed stopping the independent sibling', session=sibling['id'])
        prompt = self.frame.confirm('Remove the worktree')
        expect(caches and all(name in prompt for name in caches), f'Q did not name the reviewer cache files {caches}')
        until(lambda: not path.exists(), 'Q did not remove the worktree', 25)
        clone = self.fx.projects['alpha'].reviewer_clone
        # The branch is deleted by a separate git process after worktree removal.
        until(lambda: not self.git(clone, 'branch', '--list', branch), 'Q left behind the review branch', 25)
        self.frame.wait(lambda s: label not in s['workspaces'], 'Q left the review workspace open')
        self.visit(Path(self.review()['file']))
        self.frame.keys('D')
        self.frame.wait(lambda s: chosen(s)['kind'] == 'diff' and 'diff --git' in chosen(s)['text'],
                        'D did not show the pinned diff after worktree deletion')
        return f'g showed merged, r/U/send refused; Q named {caches}, removed branch/worktree/workspace; D still rendered'

    def step_24(self):
        key = 'assigned'
        self.ensure_open(key)
        marker = self.root / 'org-ran'
        lisp = f'(write-region \"ran\" nil {el(marker)})'
        hostile = f'[[elisp:{lisp}][Fixture link]]\n\n#+begin_src emacs-lisp\n{lisp}\n#+end_src'
        thread = fixture.create_thread(self.fx, hostile, key)
        title = 'Untrusted title :ARCHIVE:'
        ident = self.seed(key, 'README.md', 1, title, explanation=hostile)
        self.document(key)
        self.frame.keys('g')
        self.wait_review(lambda s: any(t['id'] == thread['id'] for t in s['doc'].get('threads') or []),
                         'Author’s hostile thread did not reach the document', key)
        path = Path(self.review(key)['file'])
        text = path.read_text()
        expect(re.search(r'(?is)#\+begin_example\s+.*?Untrusted title :ARCHIVE:.*?#\+end_example', text)
               and not re.search(rf'^\*\* .*{ident} .*:ARCHIVE:\s*$', text, re.M),
               'The hostile title became an Org archive tag instead of literal example text')
        expect(text.count('Fixture link') >= 2 and text.count('#+begin_src emacs-lisp') >= 2
               and not marker.exists(), 'Hostile source/link was not preserved inertly in both places')
        for needle, keypress in [('Fixture link', 'RET'), ('#+begin_src emacs-lisp', 'C-c C-c')]:
            self.document(key, ident)
            position = self.issue(ident, key)['begin']
            self.frame.eval(f'(progn (goto-char {position}) (search-forward {el(needle)}) (goto-char (match-beginning 0)))')
            commands = self.frame.state()['commands']
            self.frame.keys(keypress)
            state = self.frame.wait(lambda s: s['commands'] > commands, f'Did not exercise {keypress} on {needle}')
            if state['mini']:
                self.frame.keys('C-g')
            expect(not marker.exists(), f'{keypress} executed hostile review text')
        # A scratch directory-local value detects accidental variable application
        # even though the generated file has no Local Variables footer.
        path.parent.joinpath('.dir-locals.el').write_text('((nil . ((fill-column . 99))))\n')
        form = f'''(progn (require 'omacs-mr-doc)
                       (setq omacs-mr-directory {el(self.root / 'reviews')})
                       (find-file {el(path)})
                       (princ (format \"%S\" (and (eq major-mode 'org-mode)
                         buffer-read-only (not local-enable-local-variables)
                         (not (= fill-column 99)) (not file-local-variables-alist)))))'''
        result = command(EMACS, '-Q', '--batch', '--init-directory', self.root, '-L', PACKAGE,
                         '--eval', form, env=self.env)
        expect(result.stdout == 't' and not marker.exists(), 'Bare Emacs visiting the review applied local variables or ran text')
        return 'Real author thread and issue explanation remained inert; archive-like title literal; -Q applied no locals'

    def step_25(self):
        # Keep both lists live so the completion check can catch cross-repo leakage.
        self.list_project('assigned')
        state = self.list_project('second')
        self.at_row('collision')
        self.frame.keys('o')
        mini = self.frame.mini(r'^Merge request')
        expected = {f'{project}!{iid}' for project, iid in self.rows(state) if iid}
        beta = self.ref('assigned')[0] + '!'
        candidates = mini['candidates']
        expect(set(candidates) == expected and not any(item.startswith(beta) for item in candidates),
               f'Expected only Alpha completions, got {candidates!r}')
        self.note('repository-scoped MR completions', candidates=candidates)
        # Vertico RET accepts the selected suggestion, not unmatched text.
        self.frame.answer(r'^Merge request', f'!{self.fx.mrs["second"].iid}', exit_key='M-RET')
        view = self.opened('second')
        expect(view['workspace'] == self.review('second')['doc']['label'], 'o !IID chose the wrong project')
        return f'o !{self.fx.mrs["second"].iid} opened {self.ref("second")[0]}; completion offered only Alpha MRs'

    def step_26(self):
        key = 'second'
        ids = self.add_drafts('Cancelled send', 3, key)
        before = self.ids(key)
        self.preview(ids=ids, key=key)
        self.arm('cancel-after-one')
        try:
            self.begin_send(key)
            self.fault_pid()
            pending = fixture.draft_notes(self.fx, key)
            expect(len(pending) == 1 and sum(bool(self.issue(i, key).get('draft-id')) for i in ids) == 1,
                   'The first of three drafts did not reach GitLab before cancellation')
            commands = self.frame.state()['commands']
            self.frame.keys('C-c C-k')
            self.frame.wait(lambda s: not s['mini'] and s['commands'] > commands, 'Cancel key not delivered')
        finally:
            self.fault.unlink(missing_ok=True)
        self.frame.wait(lambda s: 'Send cancelled before publication' in s['log'], 'Cancel did not stop the send', 30)
        self.wait_review(lambda s: not s['sending'], 'Cancellation did not finish', key)
        expect(self.ids(key) == before and not fixture.draft_notes(self.fx, key), 'Cancellation posted or left GitLab drafts')
        expect(all(self.issue(i, key)['state'] == 'DRAFT' and not self.issue(i, key).get('draft-id') for i in ids),
               'Cancellation did not keep clean local DRAFT issues')
        self.close_preview()
        return f'C-c C-k stopped before publishing; GitLab drafts empty; {ids} remain DRAFT with no ids'

    def step_27(self):
        keys = ('second', 'collision')
        for key in keys:
            self.ensure_open(key)
            self.start_round(key)
        state = self.frame.state()
        names = [self.review(k)['doc']['label'] for k in keys]
        expect(all(name in state['workspaces'] for name in names) and len({self.tree(k) for k in keys}) == 2
               and all(self.review(k)['round'] for k in keys), 'Two distinct workspaces/worktrees did not review concurrently')
        baseline = {key: self.ids(key) for key in keys}
        for index, key in enumerate(keys):
            self.finish_round(1, key)
            self.ensure_open(key)
            path = next(iter(self.fx.mrs[key].defect_lines))
            issue = self.defect(path, key)
            self.request_comment(issue['id'], key)
            preview = self.preview(ids=[issue['id']], key=key)
            self.begin_send(key)
            self.sent(baseline[key], preview, key)
            self.close_preview()
            if index == 0:
                expect(self.ids(keys[1]) == baseline[keys[1]], 'First review send changed the second MR')
        return f'{names} ran concurrently and each send reached only its own MR'

    def step_28(self):
        key = 'second'
        self.ensure_open(key)
        first = self.wait_review(lambda s: s['session'] and s['session']['initialized'] and s['session']['file'],
                                 'First private Emacs has no initialized review journal', key)
        clone = self.fx.projects['alpha'].reviewer_clone
        before = self.git(clone, 'worktree', 'list', '--porcelain')
        original = self.tree(key)
        # The workspace state is private per Emacs; the last displayed omacs
        # journal is machine-local and must be visible to both invocations.
        recorded = self.root / 'last-session'
        until(lambda: recorded.is_file() and json.loads(recorded.read_text())[1:3]
              == [first['session']['file'], self.frame.process.pid],
              'The package did not record the review as shown in the first private Emacs')
        other = self.new_frame('second')
        self.open_ref(self.fx.mrs[key].url, frame=other)
        state = self.opened(key, pair=False, frame=other)
        expect(not self.review(key, other)['session'] and not matching(state, 'composer')
               and not any(s['ref'] for s in state['sessions']), 'Second Emacs started a review session')
        expect('another Emacs' in matching(state, 'document')['header']
               or 'another omp' in matching(state, 'document')['header'], 'Second Emacs did not explain the owner refusal')
        expect(self.git(clone, 'worktree', 'list', '--porcelain') == before and original.is_dir(),
               'Second Emacs changed the original worktree registrations')
        expect(self.review(key)['session']['id'] == first['session']['id'], 'Original review session changed')
        return 'Second private Emacs opened the document without an omp session or new worktree'

    def cost(self):
        result = self.frame.state()
        for session in result['sessions']:
            if isinstance(session['cost'], (int, float)):
                sid = session['file'] or session['id']
                self.costs[sid] = max(session['cost'], self.costs.get(sid, 0))
        return sum(self.costs.values())

    def run(self, selected):
        for number, label in STEPS.items():
            if number not in selected:
                continue
            self.number = number
            if self.args.free and number in PAID:
                self.results[number] = dict(outcome='SKIP', detail='requires a paid omp turn', seconds=0, cost=0)
                self.note('step result', **self.results[number])
                continue
            print(f'{number:02d} START: {label}', flush=True)
            start = time.monotonic()
            previous_cost = sum(self.costs.values())
            try:
                self.frame.abort_prompt()
                detail = getattr(self, f'step_{number:02}')()
                outcome = 'PASS'
            except Exception as error:
                detail, outcome = str(error), 'FAIL'
                self.save(f'{number:02d}-failure.txt', traceback.format_exc())
            try:
                state = self.frame.state()
                self.save(f'{number:02d}-frame.json', json.dumps(state, ensure_ascii=False, indent=2))
                cost = self.cost() - previous_cost
            except Exception as error:
                self.note('final frame unavailable', error=str(error))
                cost = None
            row = self.results[number] = dict(outcome=outcome, detail=detail, seconds=time.monotonic() - start, cost=cost)
            self.note('step result', **row)
            print(f'{number:02d} {outcome}: {label} — {redact(detail)}', flush=True)


def parse_steps(value):
    try:
        selected = set()
        for part in value.split(','):
            bounds = list(map(int, part.split('-')))
            if len(bounds) == 1:
                selected.add(bounds[0])
            elif len(bounds) == 2 and bounds[0] <= bounds[1]:
                selected.update(range(bounds[0], bounds[1] + 1))
            else:
                raise ValueError(part)
        if selected and selected <= set(STEPS):
            return selected
    except ValueError:
        pass
    raise argparse.ArgumentTypeError('expected numbers from 1 to 28, e.g. 1-5,19,25')


DEPENDENCIES = {3: {2}, 4: {2}, 6: {4}, 7: {6}, 11: {10}, 15: {11},
                16: {4, 15}, 18: {2}, 21: {2}, 22: {16}, 23: {17}, 27: {20}}
PAID_PRECONDITIONS = {5: {4}, 8: {4}, 9: {6}, 10: {9}}


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter,
                                     epilog='Steps (dependencies are included):\n' +
                                     '\n'.join(f'{n:2d}. {title}' for n, title in STEPS.items()))
    parser.add_argument('--free', action='store_true', help='no paid turns; use offline omp for UI and seed document preconditions')
    parser.add_argument('--steps', type=parse_steps, default=set(STEPS), metavar='N[,N-M...]')
    parser.add_argument('--keep', action='store_true', help='leave temporary files and GitLab container for inspection')
    args = parser.parse_args()
    selected = set(args.steps)
    for number in sorted(STEPS, reverse=True):
        if number in selected and (not args.free or number not in PAID):
            selected.update(DEPENDENCIES.get(number, ()))
            if not args.free:
                selected.update(PAID_PRECONDITIONS.get(number, ()))
    if not EVIDENCE_REPO or not Path(EVIDENCE_REPO).is_dir():
        parser.exit(1, 'Set OMACS_EVIDENCE_REPO to an existing directory for the acceptance records.\n')
    base = Path(EVIDENCE_REPO) / 'docs/review-gitlab-evidence/acceptance'
    base.mkdir(parents=True, exist_ok=True)
    evidence = Path(tempfile.mkdtemp(prefix=datetime.now(timezone.utc).strftime('%Y%m%dT%H%M%SZ-'), dir=base))
    print(f'Evidence: {evidence}', flush=True)
    A = Acceptance(evidence, args)
    fatal = None
    try:
        A.start()
        A.run(selected)
    except (Exception, KeyboardInterrupt) as error:
        fatal = str(error) or type(error).__name__
        A.save('driver-error.txt', traceback.format_exc())
    finally:
        signal.signal(signal.SIGINT, signal.SIG_IGN)
        signal.signal(signal.SIGTERM, signal.SIG_IGN)
        cleanup_errors = A.close()
        lines = ['Summary:']
        for number, label in STEPS.items():
            default = dict(outcome='NOT RUN', detail=fatal if number in selected and fatal else 'not selected',
                           seconds=0, cost=None)
            row = A.results.get(number, default)
            cost = f'${row["cost"]:.6f}' if row['cost'] is not None else 'not observed'
            lines.append(f'{number:02d} {row["outcome"]}: {label} — {row["detail"]}; {row["seconds"]:.2f}s; {cost}')
        lines.append(f'Total recorded by omp: ${sum(A.costs.values()):.6f}')
        if fatal:
            lines.append('Driver stopped: ' + fatal)
        lines.extend('Cleanup failed: ' + error for error in cleanup_errors)
        summary = redact('\n'.join(lines) + '\n')
        A.save('summary.txt', summary)
        print(summary, end='', flush=True)
    return int(bool(fatal or cleanup_errors or any(row['outcome'] == 'FAIL' for row in A.results.values())))


if __name__ == '__main__':
    if sys.argv[1:2] == ['--glab-proxy']:
        glab_proxy(*sys.argv[2:4], sys.argv[4:])
    else:
        def interrupt(_signal, _frame):
            raise KeyboardInterrupt

        signal.signal(signal.SIGTERM, interrupt)
        sys.exit(main())
