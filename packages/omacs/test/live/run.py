#!/usr/bin/env python3
# Copyright (C) 2026 Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Run the paid acceptance or depth scenarios; never called by make test."""

import argparse
import base64
import fcntl
import getpass
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import signal
import socket
import subprocess
import sys
import tempfile
import time


HERE = Path(__file__).resolve().parent
BASE = Path('/tmp/omacs-live/Live')
WORK = BASE / 'work'
HOME = Path.home()
MODEL = 'openai-codex/gpt-6.1-sol'
ENV = dict(HOME=str(HOME), USER=getpass.getuser(), LOGNAME=getpass.getuser(),
           PATH=os.environ['PATH'], TERM='xterm-256color', LANG='C.UTF-8')
EMACS = os.environ.get('EMACS', 'emacs')
CLIENT = os.environ.get('EMACSCLIENT', 'emacsclient')
X_FRAME_TITLE = 'omacs-live-emacs'
PROFILES = ('bare-tty', 'doom-tty', 'bare-x', 'doom-x')
STEPS = {
    1: 'Left pair, popup toggle, maximize code', 2: 'Stream, write card, idle, A ledger row',
    3: 'Visit right code window in left and here layouts', 4: 'Follow unmodified file and review one hunk',
    5: 'Preserve unsaved text and flag conflict', 6: 'Follow to another file without changing focus',
    7: 'Queue, multiline, edit, and scope C-g', 8: 'Deny, approve, and child edit approvals',
    9: 'Ask validation and submitted value', 10: 'Refuse /plan and draw /context',
    11: 'Ranked model picker and header change', 12: 'No process on exit and the session back after restart',
    13: 'SIGKILL, retained draft, restart button', 14: 'SSH terminal and Shift-Enter behavior',
    'CAPF': 'Completion popup, selected candidate, and RET',
}
GUI_STEPS = {1, 2, 3, 7, 'CAPF'}


def command(argv, *, check=True, timeout=8, env=ENV):
    return subprocess.run(argv, env=env, cwd=WORK, text=True, capture_output=True,
                          timeout=timeout, check=check)


def lisp_string(value):
    return json.dumps(str(value), ensure_ascii=False)


def expect(value, detail):
    if not value:
        raise AssertionError(detail)
    return value


def stop(process):
    if not process or process.poll() is not None:
        return
    try:
        os.killpg(process.pid, signal.SIGTERM)
        process.wait(timeout=3)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(process.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        process.wait(timeout=3)
    except ProcessLookupError:
        process.wait(timeout=3)


def window(state, kind):
    session = (state['session'] or {}).get('id')
    return next((w for w in state['windows'] if w['kind'] == kind and w['session'] == session), {})


def selected(state):
    return next((w for w in state['windows'] if w['selected']), {})


def file_windows(state):
    return [w for w in state['windows'] if w['file']]


def read_project(name):
    file = WORK / name
    return file.read_text() if file.exists() else None


class Live:
    def __init__(self, root, profile):
        self.profile = profile
        self.doom = profile.startswith('doom')
        self.gui = profile.endswith('-x')
        self.dir = root / profile
        self.dir.mkdir(mode=0o700)
        self.server = self.dir / 'server'
        self.tmux = ['tmux', '-S', str(self.dir / 'tmux')]
        self.emacs = None
        self.sshd = None
        self.ssh_options = None
        self.xterm = None
        self.xterm_window = None
        self.number = 0
        self.capture_count = 0
        self.max_cost_by_session = {}
        self.last_state = None
        self.shift = None
        self.title = f'Live {profile} {root.name}'

    def note(self, **event):
        with (self.dir / 'observations.jsonl').open('a') as output:
            print(json.dumps(dict(step=self.number, time=time.time(), **event), ensure_ascii=False),
                  file=output)

    def ssh(self):
        if self.ssh_options:
            return self.ssh_options
        key = self.dir / 'loopback-key'
        command(['ssh-keygen', '-q', '-t', 'ed25519', '-N', '', '-f', str(key)])
        with socket.socket() as listener:
            listener.bind(('127.0.0.1', 0))
            port = listener.getsockname()[1]
        with (self.dir / 'sshd.log').open('w') as output:
            self.sshd = subprocess.Popen(
                [shutil.which('sshd') or '/usr/sbin/sshd', '-D', '-e', '-f', '/dev/null', '-h', str(key),
                 '-o', f'AuthorizedKeysFile={key}.pub', '-o', 'StrictModes=no', '-o', 'UsePAM=no',
                 '-o', 'PasswordAuthentication=no', '-o', 'ListenAddress=127.0.0.1',
                 '-o', f'PidFile={self.dir / "sshd.pid"}', '-p', str(port)], env=ENV,
                cwd=WORK, stdout=output, stderr=subprocess.STDOUT, start_new_session=True)
        public = Path(f'{key}.pub').read_text().strip()
        known = self.dir / 'known-hosts'
        known.write_text(f'[127.0.0.1]:{port} {public}\n')
        args = ['ssh', '-F', '/dev/null', '-tt', '-i', str(key), '-o', 'IdentitiesOnly=yes',
                '-o', 'BatchMode=yes', '-o', 'ConnectTimeout=3', '-o', 'StrictHostKeyChecking=yes',
                '-o', f'UserKnownHostsFile={known}', '-p', str(port), '127.0.0.1']
        deadline = time.monotonic() + 5
        while time.monotonic() < deadline:
            result = command([*args, 'true'], check=False)
            if result.returncode == 0:
                self.ssh_options = args
                return args
            if 'Connection refused' not in result.stderr:
                break
            time.sleep(.1)
        raise AssertionError(f'Loopback SSH could not start: {result.stderr.strip()}')

    def start(self, *, extra_env=None, file=True):
        self.server.unlink(missing_ok=True)
        init = HOME / '.config' / 'emacs' if self.doom else self.dir / 'init'
        if self.doom:
            expect((HOME / '.config' / 'doom').resolve() == HERE.parents[3],
                   '~/.config/doom must point to the repository to test machine Doom')
        else:
            init.mkdir(exist_ok=True)
        env = dict(ENV, OMACS_LIVE_WORK=str(WORK), OMACS_LIVE_EVIDENCE=str(self.dir),
                   OMACS_LIVE_PROFILE='doom' if self.doom else 'bare')
        env['OMACS_LIVE_SERVER'] = str(self.server)
        if self.dir.parent.joinpath('depth.yml').exists():
            env['OMACS_LIVE_DEPTH_CONFIG'] = str(self.dir.parent / 'depth.yml')
        if extra_env:
            env.update(extra_env)
        # The machine's Doom saves workspaces, recent files and histories for
        # its next start.  What this Emacs leaves goes to the evidence instead.
        state = []
        if self.doom:
            env['OMACS_DOOM_STATE'] = str(self.dir / 'doom-state')
            state = ['-l', str(HERE / 'doom-state.el')]
        # Asked for a file, Emacs shows that file only.  Asked for nothing,
        # the machine's Doom resumes the session it was left with.
        asked = [str(WORK / 'README.txt')] if file else []
        argv = [EMACS, *([] if self.doom else ['-Q']), '--init-directory', str(init),
                '-L', str(HERE.parents[1]), *state, '-l', str(HERE / 'probe.el'), *asked]
        if self.gui:
            argv[1:1] = ['--geometry', '175x50+0+0', '--title', X_FRAME_TITLE]
            launch = ['xvfb-run', '-a', '-s', '-screen 0 1920x1080x24', '/bin/sh', '-c',
                      'printf "%s\\n%s\\n" "$DISPLAY" "$XAUTHORITY" > "$1"; shift; exec "$@"',
                      'omacs-live', str(self.dir / 'display'), *argv]
            with (self.dir / 'startup.log').open('a') as output:
                self.emacs = subprocess.Popen(launch, env=env, cwd=WORK, stdout=output,
                                              stderr=subprocess.STDOUT, start_new_session=True)
        else:
            argv.insert(1, '-nw')
            launch = shlex.join(['env', '-i', *(f'{k}={v}' for k, v in env.items()), *argv])
            command([*self.tmux, 'new-session', '-d', '-x', '180', '-y', '48', '-c', str(WORK),
                     *self.ssh(), launch])
            command([*self.tmux, 'set-option', 'remain-on-exit', 'on'])
        self.note(launch=argv, transport='Xvfb' if self.gui else 'tmux -> loopback SSH')
        deadline = time.monotonic() + 45
        while time.monotonic() < deadline:
            if self.server.exists():
                try:
                    state = self.snapshot()
                    if not file or selected(state).get('file') == str(WORK / 'README.txt'):
                        expect(bool(state['graphical']) == self.gui, 'Wrong frame kind')
                        expect(bool(state['doom']) == self.doom, 'Wrong Emacs configuration')
                        expect(not state['evil'], 'Acceptance requires Emacs bindings, without Evil')
                        self.observe('startup', state)
                        return
                except (OSError, subprocess.SubprocessError):
                    pass
            if self.gui and self.emacs.poll() is not None:
                break
            if not self.gui and command([*self.tmux, 'display-message', '-p', '#{pane_dead}'],
                                        check=False).stdout.strip() == '1':
                break
            time.sleep(.2)
        raise AssertionError('Emacs failed to start on the intended project buffer' if file
                             else 'Emacs failed to start')

    def start_xterm(self):
        self.note(transport='xterm/Xvfb -> tmux -> loopback SSH')
        display_file = self.dir / 'xterm-display'
        argv = ['xterm', '-geometry', '180x48+0+0', '-title', 'omacs-live-tty',
                '-e', *self.tmux, 'attach-session']
        launch = ['xvfb-run', '-a', '-s', '-screen 0 1920x1080x24', '/bin/sh', '-c',
                  'printf "%s\\n%s\\n" "$DISPLAY" "$XAUTHORITY" > "$1"; shift; exec "$@"',
                  'omacs-live', str(display_file), *argv]
        with (self.dir / 'xterm.log').open('w') as output:
            self.xterm = subprocess.Popen(launch, env=ENV, cwd=WORK, stdout=output,
                                          stderr=subprocess.STDOUT, start_new_session=True)
        end = time.monotonic() + 7
        while time.monotonic() < end:
            if display_file.exists():
                display, authority = display_file.read_text().splitlines()
                windows = command(['xwininfo', '-root', '-tree'], check=False,
                                  env=dict(ENV, DISPLAY=display, XAUTHORITY=authority)).stdout
                match = re.search(r'(0x[\da-f]+) "omacs-live-tty":', windows)
                client = command([*self.tmux, 'list-clients', '-F', '#{client_termname}']).stdout.strip()
                if match and client.startswith('xterm'):
                    self.xterm_window = (display, authority, int(match[1], 16))
                    option = command([*self.tmux, 'show-options', '-sv', 'extended-keys']).stdout.strip()
                    self.note(terminal_type=client, tmux_extended_keys=option)
                    return
            if self.xterm.poll() is not None:
                break
            time.sleep(.12)
        raise AssertionError('xterm could not attach to the SSH tmux session')

    def eval(self, form):
        reply = command([CLIENT, '-s', str(self.server), '--eval', form], timeout=5, check=False)
        if reply.returncode:
            raise OSError(f'emacsclient {form}: {reply.stderr.strip() or reply.stdout.strip()}')
        return reply.stdout.strip()

    def keys(self, *keys):
        self.note(keys=keys, source='Emacs event injection' if self.gui else 'tmux send-keys')
        if self.gui:
            self.eval(f'(omacs-live--keys {lisp_string(" ".join(keys))} nil)')
        else:
            mapping = {'RET': 'Enter', 'S-RET': 'S-Enter', 'M-RET': 'M-Enter', 'TAB': 'Tab'}
            command([*self.tmux, 'send-keys', '--', *(mapping.get(k, k) for k in keys)])

    def xtest_return(self, target, source, modifier=''):
        display, authority, window_id = target
        chord = f'{modifier}+Return' if modifier else 'Return'
        self.note(keys=[chord], source=source, display=display, window_id=window_id)
        reply = command([sys.executable, str(HERE / 'xterm-key.py'), str(window_id), modifier],
                        env=dict(ENV, DISPLAY=display, XAUTHORITY=authority), timeout=5, check=False)
        expect(reply.returncode == 0, reply.stderr.strip() or f'XTEST command failed: {chord}')
        return chord

    def graphical_return(self, modifier=''):
        source = 'graphical Emacs via XTEST'
        display, authority = (self.dir / 'display').read_text().splitlines()
        info = command(['xwininfo', '-name', X_FRAME_TITLE], check=False,
                       env=dict(ENV, DISPLAY=display, XAUTHORITY=authority))
        match = expect(re.search(r'Window id: (0x[\da-f]+)', info.stdout),
                       f'Could not locate the driver-owned Emacs X11 window: {info.stderr.strip()}')
        window_id = int(match[1], 16)
        before = self.snapshot()['commandCount']
        chord = self.xtest_return((display, authority, window_id), source, modifier)
        try:
            state = self.until(lambda s: s['commandCount'] > before
                               and s['lastCommand'][2] == 'composer' and s,
                               f'{chord} was not seen in the graphical composer', 3)
            seen = state['lastCommand']
        except AssertionError:
            seen = None
        self.note(delivered_key=chord, source=source, command_loop=seen)
        self.observe(f'x11-{chord.lower()}')
        return seen

    def text(self, value):
        self.note(text=value)
        if self.gui:
            self.eval(f'(omacs-live--keys {lisp_string(value)} t)')
        else:
            command([*self.tmux, 'send-keys', '-l', '--', value])

    def invoke(self, name):
        self.keys('M-x')
        self.until(lambda s: (s['mini'] or {}).get('prompt', '').startswith('M-x'),
                   f'M-x did not open before invoking {name}')
        self.text(name)
        self.until(lambda s: (s['mini'] or {}).get('text') == name,
                   f'M-x did not receive {name}')
        self.keys('RET')

    def navigate(self, form):
        self.note(navigation=form)
        self.eval(form)

    def select(self, kind):
        self.navigate(f"(omacs-live--select '{kind})")

    def find(self, text, button=None):
        after = ' ' + lisp_string(button) if button is not None else ''
        self.navigate(f'(omacs-live--find {lisp_string(text)}{after})')

    def card(self, call):
        self.navigate(f'(omacs-live--card {lisp_string(call["id"])})')

    def snapshot(self):
        result = self.eval('(base64-encode-string (encode-coding-string (omacs-live--snapshot) \'utf-8) t)')
        self.last_state = json.loads(base64.b64decode(json.loads(result)))
        session = self.last_state['session']
        if session and session['id'] and isinstance(session['cost'], (int, float)):
            old = self.max_cost_by_session.get(session['id'], 0)
            self.max_cost_by_session[session['id']] = max(old, session['cost'])
        return self.last_state

    def observe(self, label, state=None):
        self.capture_count += 1
        prefix = self.dir / f'{str(self.number).zfill(2)}-{self.capture_count:03}-{label}'
        try:
            if not self.gui:
                screen = command([*self.tmux, 'capture-pane', '-p'], check=False)
                prefix.with_suffix('.txt').write_text(screen.stdout or screen.stderr)
            elif (self.dir / 'display').exists():
                display, xauth = (self.dir / 'display').read_text().splitlines()
                shot = command(['import', '-window', 'root', str(prefix.with_suffix('.png'))],
                               env=dict(ENV, DISPLAY=display, XAUTHORITY=xauth), check=False)
                if shot.returncode:
                    self.note(screenshot_error=shot.stderr)
        except (OSError, subprocess.SubprocessError, ValueError) as error:
            self.note(screenshot_error=str(error))
        try:
            state = state or self.snapshot()
            prefix.with_suffix('.json').write_text(json.dumps(state, ensure_ascii=False, indent=2) + '\n')
        except (OSError, subprocess.SubprocessError, ValueError) as error:
            self.note(snapshot_error=str(error))
        self.note(evidence=prefix.name)
        return state

    def until(self, predicate, message, timeout=10, label=None):
        end = time.monotonic() + timeout
        while time.monotonic() < end:
            state = self.snapshot()
            result = predicate(state)
            if result:
                if label:
                    self.observe(label, state)
                return result
            time.sleep(.12)
        raise AssertionError(message)

    def wire(self):
        path = self.dir / 'rpc.jsonl'
        if not path.exists():
            return []
        lines = path.read_text().splitlines(keepends=True)
        return [json.loads(line) for line in lines if line.endswith('\n')]

    def incoming(self, kind, after=0):
        return [line['frame'] for line in self.wire()[after:]
                if line['dir'] == 'in' and line['frame'].get('type') == kind]

    def outgoing(self, kind, after=0):
        return [line['frame'] for line in self.wire()[after:]
                if line['dir'] == 'out' and line['frame'].get('type') == kind]

    def prompt(self, text, *, inspect_draft=False):
        self.select('composer')
        session = self.snapshot()['session']
        expect(session['model'] == MODEL.split('/', 1)[1], 'Refusing to prompt a non-test model')
        expect(not session['draft'], 'Refusing to append a live prompt to a nonempty draft')
        self.text(text)
        if inspect_draft:
            self.until(lambda s: s['session']['draft'] == text,
                       'long prompt did not arrive intact in the draft')
            self.check_idle_composer_header()
        self.keys('RET')

    def idle(self, label='idle', timeout=55):
        return self.until(lambda s: s['session'] and s['session']['activity'] == 'idle',
                          'session did not become idle', timeout, label)

    def settled_after(self, before, label='settled'):
        return self.until(lambda s: s['session'] and s['session']['activity'] == 'idle'
                          and self.incoming('agent_end', before),
                          'no settled agent turn', 60, label)

    def wait_call(self, name, status, *, turn=None, after=(), label=None, timeout=50):
        def find(state):
            return next((call for call in (state['session'] or {}).get('calls', ())
                         if call['name'] == name and call['id'] not in after
                         and (turn is None or call['turn'] == turn)
                         and (status is None or call['status'] == status)), None)
        return self.until(find, f'No new {name} call in state {status}', timeout, label)

    def clear(self):
        self.select('composer')
        self.keys('C-x', 'h', 'C-w')
        self.until(lambda s: not s['session']['draft'], 'composer did not clear')

    def exit_emacs(self, *, interactive=False):
        if self.server.exists():
            if interactive:
                self.keys('C-x', 'C-c')
            else:
                try:
                    self.eval('(run-at-time 0 nil #\'kill-emacs)')
                except (OSError, subprocess.SubprocessError):
                    pass
            end = time.monotonic() + 10
            while self.server.exists() and time.monotonic() < end:
                if interactive:
                    try:
                        mini = self.snapshot()['mini'] or {}
                        if mini.get('prompt', '').startswith('Stop the working omp sessions'):
                            self.text('yes')
                            self.keys('RET')
                    except OSError:
                        pass  # The socket can close between the existence test and emacsclient.
                time.sleep(.1)
        if interactive:
            expect(not self.server.exists(), 'C-x C-c did not exit Emacs')
        if self.gui:
            stop(self.emacs)
        else:
            command([*self.tmux, 'kill-server'], check=False)
        self.server.unlink(missing_ok=True)

    def close(self):
        try:
            self.exit_emacs()
        finally:
            stop(self.xterm)
            stop(self.sshd)
            for name in ('loopback-key', 'loopback-key.pub'):
                (self.dir / name).unlink(missing_ok=True)
            leftovers = self.omp_processes(work_only=True)
            for line in leftovers:
                try:
                    os.kill(int(line.split()[0]), signal.SIGKILL)
                except ProcessLookupError:
                    pass
            if leftovers:
                self.note(cleanup_killed=leftovers)

    @staticmethod
    def omp_processes(work_only=False):
        processes = command(['pgrep', '-af', 'omp --mode rpc-ui'], check=False).stdout.splitlines()
        if not work_only:
            return processes
        return [line for line in processes
                if Path(f'/proc/{line.split()[0]}/cwd').resolve() == WORK]

    def step1(self):
        if self.doom:
            expect(self.snapshot()['popupCommand'], 'Doom does not expose +popup/toggle')
        self.keys('C-x', '2')
        self.until(lambda s: len(file_windows(s)) == 2, 'could not split code windows')
        self.navigate(f'(switch-to-buffer (find-file-noselect {lisp_string(WORK / "notes.txt")}))')
        before = self.until(lambda s: len({w['buffer'] for w in file_windows(s)}) == 2 and s,
                            'could not arrange two distinct code buffers')
        self.keys('C-c', 'j', 'c')
        state = self.until(lambda s: selected(s)['kind'] == 'composer' and s,
                           'C-c j c did not select composer', 25, 'pair-left')
        self.assert_pair(state)
        expect({w['windowId']: w['buffer'] for w in file_windows(state)}
               == {w['windowId']: w['buffer'] for w in file_windows(before)},
               'existing code windows changed buffers')
        if self.doom:
            self.invoke('+popup/toggle')
            self.until(lambda s: not (window(s, 'composer') or window(s, 'transcript')),
                       'first Doom toggle did not hide both views', label='popup-hidden')
            self.invoke('+popup/toggle')
            self.until(lambda s: window(s, 'composer') and window(s, 'transcript'),
                       'second Doom toggle did not restore both views', label='popup-restored')
        self.select('code')
        self.keys('C-x', '1')
        state = self.until(lambda s: len(file_windows(s)) == 1 and s, 'C-x 1 did not maximize code')
        self.assert_pair(state)
        self.observe('code-maximized', state)
        self.idle()
        return 'Doom popup cycle verified' if self.doom else 'Doom-only popup cycle not applicable'

    @staticmethod
    def assert_pair(state):
        transcript, composer = window(state, 'transcript'), window(state, 'composer')
        expect(transcript and composer, 'conversation pair is incomplete')
        tr, co = transcript['edges'], composer['edges']
        expect(tr[0] == co[0] and tr[2] == co[2] and tr[3] == co[1],
               f'pair is not vertically aligned: {tr}, {co}')
        code = file_windows(state)
        expect(code and all(tr[2] <= w['edges'][0] for w in code), 'pair is not left of code')
        fraction = (tr[2] - tr[0]) / (max(w['edges'][2] for w in code) - tr[0])
        expect(abs(fraction - .42) <= .03 and composer['lines'] == 8,
               f'wrong default geometry: width {fraction:.1%}, composer {composer["lines"]} lines')

    def check_idle_composer_header(self):
        state = self.snapshot()
        transcript, composer = window(state, 'transcript'), window(state, 'composer')
        height = composer['headerHeight']
        top = composer['edges'][1]
        label = 'RET send · C-j newline'
        self.observe('composer-header-above-draft', state)
        expect(state['session']['activity'] == 'idle' and composer['header'].strip() == label,
               'idle composer header does not show the send and newline keys')
        expect(height > 0 and transcript['edges'][3] == top and composer['bodyEdges'][1] == top + height,
               'composer header does not occupy the first display row between transcript and draft')
        if not self.gui:
            screen = command([*self.tmux, 'capture-pane', '-p']).stdout.split('\n')
            left, right = composer['edges'][0], composer['edges'][2]
            expect(label in screen[top][left:right],
                   'terminal first composer row does not show the idle key hints')

    def check_wrapped_prompt(self, text):
        self.navigate(f'(progn (omacs-live--find {lisp_string(text)}) (recenter 0))')
        form = f"(omacs-live--display-span-json 'transcript {lisp_string(text)})"
        span = json.loads(json.loads(self.eval(form)))
        self.note(wrapped_prompt=span)
        self.observe('wrapped-user-prompt')
        expect(span and len(span['rows']) > 1 and not span['clipped'],
               f'long prompt was not visible intact over multiple rows: {span}')

    def step2(self):
        target = WORK / 'hello.txt'
        absent = not target.exists() and not target.is_symlink()
        self.note(file=str(target), absent_before_prompt=absent)
        expect(absent, 'hello.txt already exists before the creation prompt')
        before = len(self.wire())
        text = (f'Use write to create {target} with exactly three lines. '
                'Use one short word on each line, and leave all other files unchanged.')
        self.prompt(text, inspect_draft=True)
        call = self.wait_call('write', 'ok')
        self.until(lambda s: call['id'] in s['session']['cards'],
                   'write call did not produce a transcript card', label='write-card')
        self.settled_after(before)
        self.check_wrapped_prompt(text)
        logs = self.wire()[before:]
        activity = [line['frame'] for line in logs if line['dir'] == 'meta' and 'activity' in line['frame']]
        expect(any(a['activity'] == 'working' and 'working' in a['header'] for a in activity)
               and any(a['activity'] == 'idle' and 'idle' in a['header'] for a in activity),
               'transcript header did not show working followed by idle')
        expect(any((f.get('assistantMessageEvent') or {}).get('type') == 'text_delta'
                   for f in self.incoming('message_update', before)), 'No assistant text streamed')
        expect(len((read_project('hello.txt') or '').splitlines()) == 3, 'write did not create three lines')
        self.keys('C-c', 'j', 'l')

        def created_entry(state):
            if re.search(r'^\s*A\s+hello\.txt\b', window(state, 'files').get('text', ''), re.M):
                return next((e for e in state['session']['ledger']
                             if e['path'] == str(target) and e['state'] == 'created'), None)

        try:
            entry = self.until(created_entry, 'changed-files did not display A hello.txt',
                               label='creation-ledger')
        except AssertionError:
            ledger = (self.last_state.get('session') or {}).get('ledger', [])
            entry = next((e for e in ledger if e['path'] == str(target)), {})
            self.note(creation_state=entry.get('state'), seen_absent=entry.get('seen-absent'))
            raise
        self.note(creation_state=entry['state'], seen_absent=entry['seen-absent'])
        self.keys('q')
        self.until(lambda s: not window(s, 'files'), 'q did not close changed-files')
        return f"seen-absent={json.dumps(entry['seen-absent'])}"

    def step3(self):
        call = self.wait_call('write', 'ok')
        for layout in ('left', 'here'):
            if layout == 'here':
                self.select('composer')
                self.keys('C-c', 'j', 'c')
                self.until(lambda s: not window(s, 'transcript'), 'pair did not hide')
                self.select('code')
                self.keys('C-x', '1', 'C-c', 'j', 'C')
                self.until(lambda s: window(s, 'transcript') and not file_windows(s),
                           'here layout did not replace the only code window', label='here-before-visit')
            self.card(call)
            self.keys('RET')
            state = self.until(lambda s: selected(s).get('file') == str(WORK / 'hello.txt') and s,
                               'RET on write card did not select hello.txt', label=f'{layout}-visit')
            expect(selected(state)['edges'][0] >= window(state, 'transcript')['edges'][2],
                   'hello.txt is not right of the transcript')

    def step4(self):
        self.select('code')
        self.keys('M-<')
        point = self.until(lambda s: selected(s).get('point') == 1 and selected(s)['point'],
                           'could not place point at first character')
        turn = self.snapshot()['session']['turn'] + 1
        before = len(self.wire())
        self.prompt('Change line 2 to X.')
        call = self.wait_call('edit', 'ok', turn=turn)
        state = self.until(lambda s: next((w for w in file_windows(s) if w['file'].endswith('/hello.txt')
                                           and len(w['text'].splitlines()) == 3
                                           and w['text'].splitlines()[1] == 'X'), None) and s,
                           'unmodified visiting buffer did not get line 2 = X', label='updated-code')
        expect(file_windows(state)[0]['point'] == point, 'follow update moved point')
        self.settled_after(before)
        for name in ('card', 'turn'):
            if name == 'card':
                self.card(call)
                self.keys('=')
            else:
                self.keys('C-c', 'j', 'd')
            diff = self.until(lambda s: selected(s)['kind'] == 'review' and selected(s)['text'],
                              f'{name} key did not open review', label=f'{name}-review')
            expect(len(re.findall(r'^@@ ', diff, re.M)) == 1 and '\n+X' in diff,
                   f'{name} review does not show the one-hunk edit')
            self.keys('q')
            self.until(lambda s: not window(s, 'review'), 'q did not close review')

    def step5(self):
        self.select('code')
        self.keys('M-<')
        self.text('UNSAVED ')
        before = len(self.wire())
        self.prompt('Change only line 3 of hello.txt on disk to Y.')
        self.until(lambda s: (s['mini'] or {}).get('prompt', '').startswith('Save '),
                   'did not offer to save the unsaved project file', label='save-offer')
        self.keys('n')
        self.settled_after(before)
        expect((read_project('hello.txt') or '').splitlines()[-1] == 'Y', 'omp did not make the edit')
        self.keys('C-c', 'j', 'l')
        state = self.until(lambda s: re.search(r'hello\.txt[^\n]+conflict', window(s, 'files').get('text', '')) and s,
                           'changed-files did not show a conflict', label='conflict')
        expect(any(w['modified'] and w['text'].startswith('UNSAVED ') for w in file_windows(state)),
               'visiting buffer discarded unsaved text')
        self.keys('q')
        self.until(lambda s: not window(s, 'files'), 'q did not close changed-files')
        # The assertion above saw the unsaved text; discard only this fixture before the next step.
        self.select('code')
        self.navigate(f'(let ((buffer (find-buffer-visiting {lisp_string(WORK / "hello.txt")}))) '
                      f'(switch-to-buffer (find-file-noselect {lisp_string(WORK / "README.txt")})) '
                      '(when buffer (with-current-buffer buffer (set-buffer-modified-p nil)) (kill-buffer buffer)))')

    def step6(self):
        self.select('composer')
        self.keys('C-c', 'j', 'F')
        self.until(lambda s: s['session']['follow'], 'could not enable follow mode')
        before = len(self.wire())
        self.prompt('Create follow.txt containing only the word follows.')
        self.settled_after(before)
        state = self.until(lambda s: any(w['file'].endswith('/follow.txt') for w in file_windows(s)) and s,
                           'follow did not show edited file in a code window', label='followed')
        expect(selected(state)['kind'] == 'composer', 'follow stole focus from the composer')

    def sleep_call(self):
        session = expect(self.snapshot()['session'], 'No live session is available for the sleep command')
        before = {call['id'] for call in session['calls']}
        self.prompt('Run precisely `sleep 20` now using the bash tool, then stop.')
        call = self.wait_call('bash', 'running', after=before, label='sleep-running')
        expect('sleep 20' in json.dumps(call['args']), 'the running tool is not sleep 20')
        return call

    def step7(self):
        # omp otherwise backgrounds bash as soon as the first steering arrives.
        before = len(self.wire())
        self.navigate("(omacs-session-request (omacs-session-current omacs-live--work) "
                      "\"set_interrupt_mode\" '(:mode \"wait\"))")
        self.until(lambda _s: any(f.get('command') == 'set_interrupt_mode' and f.get('success')
                                  for f in self.incoming('response', before)),
                   'omp did not enable foreground tools during steering')
        if not self.gui:
            self.start_xterm()
        self.sleep_call()
        before = len(self.wire())
        self.text('First line')
        self.keys('C-j')
        self.text('Second line')
        self.keys('C-j')
        self.text('Third line')
        self.until(lambda s: s['session']['draft'] == 'First line\nSecond line\nThird line',
                   'C-j did not enter a three-line draft')
        plain = self.graphical_return() if self.gui else self.keys('RET')
        self.until(lambda s: s['session']['steering'] == ['First line\nSecond line\nThird line'],
                   'RET did not queue exactly three lines as steering', label='steer')
        self.text('Follow-up line')
        if self.gui:
            self.until(lambda s: s['session']['draft'] == 'Follow-up line', 'Follow-up draft missing')
            shift = self.graphical_return('Shift_L')
            if self.snapshot()['session']['draft']:
                self.clear()
            self.text('Control follow-up')
            self.until(lambda s: s['session']['draft'] == 'Control follow-up', 'Control draft missing')
            control = self.graphical_return('Control_L')
            expect(plain in (['omacs-composer-send', '<return>', 'composer'],
                             ['omacs-composer-send', 'RET', 'composer']),
                   f'Graphical Return did not invoke composer send: {plain}')
            expect(shift == ['omacs-composer-send-follow-up', 'S-<return>', 'composer'],
                   f'Graphical Shift+Return did not deliver S-<return> to follow-up: {shift}')
            expect(control in (['omacs-composer-send-follow-up', 'C-<return>', 'composer'],
                               ['omacs-composer-send-follow-up', 'C-RET', 'composer']),
                   f'Graphical Control+Return did not invoke composer follow-up: {control}')
            self.until(lambda s: s['session']['followUp'] == ['Follow-up line', 'Control follow-up'],
                       'Shift+Return and Control+Return did not each queue follow-up', label='follow-up')
            self.find('Control follow-up', '[remove]')
            self.keys('RET')
        else:
            self.keys('M-RET')
        self.until(lambda s: s['session']['followUp'] == ['Follow-up line'],
                   'queue did not retain just the original follow-up', label='follow-up')
        wire = self.outgoing('prompt', before)
        expect(any(p.get('message') == 'First line\nSecond line\nThird line' for p in wire),
               'multiline draft was not sent as three lines on the wire')
        if not self.gui:
            self.text('Shift probe')
            self.xtest_return(self.xterm_window, 'xterm via XTEST', 'Shift_L')
            try:
                result = self.until(lambda s: any('Shift probe' in q for q in
                                                  s['session']['steering'] + s['session']['followUp']) and s,
                                    'tmux did not deliver a queue key', 1.5, 'terminal-shift-enter')
                following = 'Shift probe' in result['session']['followUp']
                self.shift = f'{result["lastCommand"]}: {"follow-up" if following else "steering"}'
            except AssertionError:
                expect(self.snapshot()['session']['draft'] == 'Shift probe',
                       'Shift-Enter changed the draft without queuing it')
                self.shift = 'not delivered as a send key'
                self.observe('terminal-shift-ignored')
                self.clear()
        self.find('Follow-up line', '[edit]')
        self.keys('RET')
        self.until(lambda s: 'Follow-up line' in s['session']['draft']
                   and 'Follow-up line' not in s['session']['followUp'],
                   '[edit] did not restore the follow-up draft', label='edited-queue')
        self.select('composer')
        abort_start = len(self.wire())
        self.keys('C-g')
        self.until(lambda s: s['session']['activity'] == 'idle'
                   and 'First line\nSecond line\nThird line' in s['session']['draft']
                   and not (s['session']['steering'] or s['session']['followUp']),
                   'C-g did not interrupt and return remaining text to the composer', 12, 'interrupt')
        expect(self.outgoing('abort_and_restore_queue', abort_start), 'composer C-g did not send abort')
        self.clear()
        call = self.sleep_call()
        self.select('code')
        before = len(self.wire())
        self.keys('C-g')
        state = self.until(lambda s: s['lastCommand'][1:] == ['C-g', 'nil'] and s,
                           'code C-g was not handled', label='code-quit')
        expect(not (self.outgoing('abort', before) or self.outgoing('abort_and_restore_queue', before))
               and any(c['id'] == call['id'] and c['status'] == 'running' for c in state['session']['calls']),
               'code-window C-g interrupted omp')
        self.select('composer')
        self.keys('C-g')
        self.idle('after-second-interrupt', 12)
        if self.gui:
            return f'XTEST command loop: Return {plain[1]}, Shift+Return {shift[1]}, Control+Return {control[1]}'
        return 'M-RET queued follow-up'

    def name_session(self):
        self.select('composer')
        self.invoke('omacs-rename-session')
        self.until(lambda s: (s['mini'] or {}).get('prompt', '').startswith('Name this omp session'),
                   'rename prompt is missing')
        self.keys('C-a', 'C-k')
        self.text(self.title)
        self.keys('RET')
        self.until(lambda s: s['session']['name'] == self.title, 'session title did not persist')

    def step8(self):
        self.name_session()
        self.keys('C-c', 'j', 'c')
        self.until(lambda s: not window(s, 'composer'), 'could not hide original session')
        self.navigate("(setq omacs-approval-mode 'always-ask)")
        old_id = self.snapshot()['session']['id']
        self.keys('C-u', 'C-c', 'j', 'n')
        self.until(lambda s: s['session'] and s['session']['id'] and s['session']['id'] != old_id
                   and s['session']['activity'] == 'idle', 'new always-ask session did not start', 40)
        original = read_project('hello.txt')
        for decision, key, value in [('Deny', 'N', 'DENY'), ('Approve', 'y', 'APPROVED')]:
            before = len(self.wire())
            self.prompt(f'Using the edit tool once, change line 2 of hello.txt to {value}. Do not retry if denied.')
            state = self.until(lambda s: s['session']['requests'] and s,
                               f'{decision} request did not arrive', 50)
            labels = state['session']['requests'][0]
            expect(len(labels) == 3 and {'Deny', 'Approve'} <= set(labels), f'Wrong options: {labels}')
            def rendered(snapshot):
                transcript = window(snapshot, 'transcript').get('text', '')
                return all(f'[{label}]' in transcript for label in labels) and re.search(
                    rf'^.*\+.*{value}\s*$', transcript, re.M)
            self.until(rendered, 'proposed diff and the three buttons are not drawn',
                       label=f'{decision.lower()}-request')
            self.invoke('omacs-menu')
            self.keys(key)
            self.until(lambda s: decision in (s['mini'] or {}).get('prompt', ''),
                       f'Menu did not ask for full {decision} confirmation', label=f'{decision.lower()}-confirm')
            expect(not self.outgoing('extension_ui_response', before),
                   'menu answered without confirmation')
            self.text('yes')
            self.keys('RET')
            self.settled_after(before, decision.lower())
            responses = self.outgoing('extension_ui_response', before)
            expect(any(response.get('value') == decision for response in responses),
                   f'no wire response carrying {decision}: {responses}')
            if decision == 'Deny':
                endings = self.incoming('tool_execution_end', before)
                expect(read_project('hello.txt') == original
                       and any('Tool call denied by user' in json.dumps(f) for f in endings),
                       'denying did not leave the denied result and original file')
            else:
                expect(read_project('hello.txt').splitlines()[1] == value, 'approved edit did not apply')
        before = len(self.wire())
        self.prompt('Use task to delegate once, with model openai-codex/gpt-6.1-sol:low: create child.txt with only the word child. Only the child should write the file.')
        self.until(lambda s: s['session']['requests'], 'parent task did not request approval', 50, 'approve-task')
        self.keys('C-c', 'j', 'y')
        self.settled_after(before, 'child-edit')
        state = self.snapshot()
        children = self.incoming('subagent_event', before)
        events = [frame.get('payload', {}).get('event', {}) for frame in children]
        edits = [event for event in events if event.get('type') == 'tool_execution_end'
                 and event.get('toolName') in ('edit', 'write')]
        expect((read_project('child.txt') or '').strip() == 'child' and edits,
               'no child edit event and file')
        expect(all(edit.get('toolCallId') not in state['session']['cards'] for edit in edits),
               'a child edit was drawn as a main transcript card')
        expect(any(entry['path'].endswith('/child.txt') for entry in state['session']['ledger']),
               'child edit is absent from the changed-files ledger')
        self.keys('C-c', 'j', 'l')
        self.until(lambda s: re.search(r'^\s*A\s+child\.txt\b', window(s, 'files').get('text', ''), re.M),
                   'child edit did not appear in changed-files', label='child-ledger')
        self.keys('q')
        self.until(lambda s: not window(s, 'files'), 'q did not close changed-files')

    def step9(self):
        # Use the original yolo session; a form is not an approval request.
        if window(self.snapshot(), 'composer'):
            self.select('composer')
            self.keys('C-c', 'j', 'c')
            self.until(lambda s: not window(s, 'composer'), 'could not hide approval session')
        self.select('code')
        self.resume_named(self.title, 'original-session-picker')
        before = len(self.wire())
        self.prompt('Ask me which database to use, with the ask tool. Use one required text input named database, with no default value.')
        self.until(lambda s: any(r.get('method') == 'form'
                                  for r in self.incoming('extension_ui_request', before)),
                   'ask did not send a form request', 50, 'ask-request')
        # No key: the prompt was sent from the composer, so the form takes the cursor itself.
        state = self.until(lambda s: selected(s)['kind'] == 'form' and s,
                           'the form did not open by itself with the cursor', 50, 'form')
        expect('[Answer…]' not in window(state, 'transcript').get('text', ''),
               'the request card still offers [Answer…]')
        self.keys('C-c', 'C-c')
        self.until(lambda s: selected(s)['kind'] == 'form'
                   and 'Required' in (selected(s)['validation'] or s['message'] or ''),
                   'empty required field was not visibly refused', label='invalid-form')
        expect(not self.outgoing('extension_ui_response', before), 'invalid form was sent to omp')
        self.navigate('(omacs-live--form-field "database")')
        self.text('SQLite')
        self.keys('C-c', 'C-c')
        self.until(lambda s: not any(w['kind'] == 'form' for w in s['windows']),
                   'submitted form stayed open', label='form-closed')
        self.settled_after(before, 'valid-form')
        replies = self.outgoing('extension_ui_response', before)
        expect(any((frame.get('data') or {}).get('database') == 'SQLite' for frame in replies),
               f'valid answer did not reach omp: {replies}')

    def step10(self):
        before = len(self.wire())
        self.prompt('/plan')
        self.until(lambda s: re.search(r'plan.*(terminal|not supported|only)', s['message'] or '', re.I),
                   '/plan did not display its refusal reason', label='plan-refused')
        expect(not self.outgoing('prompt', before), '/plan was sent to omp')
        self.clear()
        self.prompt('/context')
        self.until(lambda s: self.incoming('command_output', before) and
                   re.search(r'/context', window(s, 'transcript').get('text', '')),
                   '/context did not print its card', 20, 'context-card')

    def pick_model(self, choice=None):
        before = len(self.wire())
        self.keys('C-c', 'j', 'm')
        state = self.until(lambda s: (s['mini'] or {}).get('category') == 'omacs-model' and s,
                           'model picker did not open', 25, 'model-picker')
        replies = [r for r in self.incoming('response', before) if r.get('command') == 'get_model_picker']
        rows = expect(replies and replies[-1].get('data', {}).get('rows'), 'omp returned no model rows')
        ranked = [(f'@{r["role"]} ' if r.get('role') else '') + f'{r["provider"]}/{r["id"]}' for r in rows]
        expect(state['mini']['candidates'] == ranked, 'completion order differs from omp model picker order')
        shown = state['mini']['vertico'] or []
        expect(not shown or shown == ranked, 'Vertico display order differs from omp picker order')
        choice = choice or next(c for c in ranked if c.startswith('openai-codex/') and c != MODEL)
        expect(choice in ranked, f'{choice} is not present in omp picker')
        self.text(choice)
        self.keys('RET')
        model = choice.split('/', 1)[1]
        self.until(lambda s: s['session']['model'] == model and model in window(s, 'transcript').get('header', ''),
                   f'model header did not change to {model}', label='new-model')

    def step11(self):
        self.pick_model()
        self.pick_model(MODEL)  # No paid calls with the alternate model.

    def step12(self):
        if self.snapshot()['session']['name'] != self.title:
            self.name_session()
        self.select('code')
        left = self.snapshot()
        journal = expect(left['session']['file'], 'Step 12 needs an existing session journal')
        shown = expect(selected(left).get('file'), 'Step 12 needs a file in the code window')
        pid, cwd = self.exit_with_omp()
        if self.doom:
            # The repository's config.el resumes Doom's saved session.  Asked
            # for a file, Emacs shows that file, resumes nothing, and leaves
            # the saved session as it is.
            saved = self.dir / 'doom-state' / 'workspaces' / 'autosave'
            expect(saved.exists(), 'Doom saved no session when Emacs was left')
            session = saved.read_bytes()
            self.start()
            state = self.snapshot()
            expect(state['session'] is None
                   and not any(w['kind'] in ('transcript', 'composer') for w in state['windows']),
                   'Emacs started on a file re-opened a conversation')
            self.observe('file-only', state)
            self.exit_emacs(interactive=True)
            expect(saved.read_bytes() == session, 'Emacs started on a file replaced the saved session')
            # Asked for nothing, it resumes the session it was left with.
            self.start(file=False)
            state = self.until(lambda s: (s['session'] or {}).get('file') == journal
                               and s['session']['activity'] == 'idle' and s,
                               'Emacs did not resume the session it was left with', 45, 'resumed-session')
            expect(state['session']['name'] == self.title, 'Emacs resumed another conversation')
            expect(state['session']['pid'] != pid, 'The resumed conversation has no omp of its own')
            expect(window(state, 'transcript') and window(state, 'composer'),
                   'The resumed conversation is not shown')
            expect(selected(state).get('file') == shown,
                   'The resumed session did not put the cursor back in the file it was left in')
            how = 'started on a file it showed that file alone; started plainly it resumed the session'
        else:
            self.start()
            self.resume_named(self.title, 'session-picker')
            how = 'resumed from the picker'
        return f'omp PID {pid}, cwd {cwd}, absent after exit; {how}'

    def exit_with_omp(self):
        pid = expect((self.snapshot()['session'] or {}).get('pid'),
                     'No live omp PID reported for the current session before exit')
        process = Path(f'/proc/{pid}')
        try:
            cwd = (process / 'cwd').resolve(strict=True)
        except FileNotFoundError:
            cwd = None
        self.note(omp_before_exit=dict(pid=pid, cwd=str(cwd) if cwd else None))
        expect(cwd == WORK, f'Session omp PID {pid} did not have the scratch cwd before exit: {cwd}')
        self.exit_emacs(interactive=True)
        deadline = time.monotonic() + 7
        while process.exists() and time.monotonic() < deadline:
            time.sleep(.1)
        alive = process.exists()
        self.note(omp_after_exit=dict(pid=pid, exists=alive))
        expect(not alive, f'Session omp PID {pid} remained after Emacs exited')
        return pid, cwd

    def resume_named(self, title, label):
        self.keys('C-c', 'j', 's')
        mini = self.until(lambda s: (s['mini'] or {}).get('category') == 'omacs-session' and s['mini'],
                          'resume picker did not open', label=label)
        row = expect(next((c for c in mini['candidates'] if title in c), None),
                     f'Session missing from picker: {title}')
        self.text(row)
        self.keys('RET')
        self.until(lambda s: (s['session'] or {}).get('name') == title and s['session']['activity'] == 'idle',
                   f'{title} did not resume idle', 45, 'resumed-session')

    def step13(self):
        call = self.sleep_call()
        self.text('retain this unsent draft')
        session = self.until(lambda s: s['session']['draft'] == 'retain this unsent draft' and s['session'],
                             'draft was not entered during run')
        self.note(signal='SIGKILL', pid=session['pid'], call=call['id'])
        expect(session['file'], 'Step 13 needs an existing session journal')
        os.kill(session['pid'], signal.SIGKILL)
        state = self.until(lambda s: 'stopped' in window(s, 'transcript').get('header', '')
                           and '[Restart omp]' in window(s, 'transcript')['text'] and s,
                           'SIGKILL on a saved session did not show stopped and [Restart omp]', label='stopped')
        expect('[Start omp]' not in window(state, 'transcript')['text'],
               'a saved session incorrectly offers [Start omp]')
        expect(state['session']['draft'] == session['draft'], 'stopped session lost draft')
        self.find('[Restart omp]')
        self.keys('RET')
        state = self.until(lambda s: s['session']['activity'] == 'idle' and s['session']['pid'] != session['pid']
                           and s, 'restart button did not restore a live idle session', 35, 'restarted')
        expect(state['session']['id'] == session['id'] and state['session']['file'] == session['file']
               and state['session']['draft'] == session['draft'], 'restart did not resume the original journal and draft')

    def step14(self, results):
        expect(self.ssh_options and all(results[n][0] == 'PASS' for n in (1, 2, 7)),
               'SSH terminal steps 1, 2 or 7 did not pass')
        expect(self.shift, 'no tmux Shift-Enter observation')
        return f'xterm -> tmux -> loopback SSH decoded Shift-Enter as {self.shift}'

    def completion(self):
        self.select('composer')
        if self.snapshot()['session']['draft']:
            self.clear()
        before = len(self.wire())
        self.text('/co')
        if self.doom:
            try:
                popup = self.until(lambda s: s['completions'] and s, 'Corfu did not auto-open', 2)
            except AssertionError:
                self.keys('TAB')
                popup = self.until(lambda s: s['completions'] and s, 'Corfu never opened')
            self.observe('completion-popup', popup)
            expect(popup['corfuIndex'] == -1, 'Corfu preselected a candidate before navigation')
            expect(isinstance(popup['completions'], list) and '/context' in popup['completions'],
                   'Corfu does not display a /context candidate')
            rank = popup['completions'].index('/context')
            self.keys(*(['<down>'] * (rank + 1)))
            self.until(lambda s: s['corfuIndex'] == rank, 'arrow did not select /context',
                       label='completion-selected')
            self.keys('RET')
        else:
            self.keys('TAB')
            self.until(lambda s: 'context' in str(s['completions']), 'bare completion list never appeared',
                       label='completion-popup')
            self.clear()
            self.text('/con')
            self.keys('TAB')
        self.until(lambda s: s['session']['draft'].strip() == '/context',
                   'accepting a candidate did not complete the draft', label='candidate-accepted')
        expect(not self.outgoing('prompt', before), 'accepting a candidate sent a prompt')
        self.keys('RET')
        self.until(lambda s: any(f.get('message', '').strip() == '/context'
                                for f in self.outgoing('prompt', before))
                   and self.incoming('command_output', before)
                   and 'Context window:' in window(s, 'transcript').get('text', ''),
                   'next RET did not send /context and show its output', label='completion-sent')

    def run(self, through, steps=None):
        results = {}
        try:
            self.start()
            for number, description in STEPS.items():
                if steps is not None:
                    if number not in steps:
                        results[number] = ('N/A', 'outside selected steps')
                        continue
                elif (isinstance(number, int) and number > through) or (number == 'CAPF' and through < 14):
                    results[number] = ('N/A', 'outside selected prefix')
                    continue
                if ((self.gui and number not in GUI_STEPS and not (steps is not None and number == 4))
                        or (not self.gui and number == 'CAPF')):
                    results[number] = ('N/A', 'covered on other frame kind')
                    continue
                self.number = number
                self.note(start=description)
                try:
                    if number == 'CAPF':
                        detail = self.completion()
                    elif number == 14:
                        detail = self.step14(results)
                    else:
                        detail = getattr(self, f'step{number}')()
                    self.observe('pass')
                    results[number] = ('PASS', detail or '')
                except (AssertionError, OSError, TypeError, ValueError, KeyError, subprocess.SubprocessError) as error:
                    results[number] = ('FAIL', str(error))
                    self.observe('fail')
                    if self.last_state and self.last_state.get('mini'):
                        self.keys('C-g')
                    if number == 1 and self.last_state and window(self.last_state, 'composer'):
                        # A failed popup cycle must not prevent testing the other steps.
                        self.select('code')
                        self.keys('C-c', 'j', 'c')
                        self.until(lambda s: window(s, 'transcript') and window(s, 'composer'),
                                   'toggle could not repair the pair')
                status, detail = results[number]
                self.note(status=status, detail=detail)
                print(f'{self.profile:8} {number!s:>4} {status:4} {description}: {detail}', flush=True)
        except (AssertionError, OSError, ValueError, KeyError, subprocess.SubprocessError) as error:
            self.observe('startup-failure')
            self.note(startup_failure=str(error))
            for number in STEPS:
                results.setdefault(number, ('FAIL', f'Emacs startup: {error}'))
        finally:
            self.close()
        cost = self.max_cost_by_session
        self.note(cost_by_session=cost, observed_total=sum(cost.values()))
        return results, cost


def main():
    global WORK
    sys.dont_write_bytecode = True
    from depth import Depth, SCENARIOS, prepare

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--profile', action='append', choices=PROFILES, help='only run these profiles')
    parser.add_argument('--group', choices=('acceptance', 'depth'),
                        default=os.environ.get('OMACS_LIVE_GROUP', 'acceptance'),
                        help='depth exercises roadmap phases 2 and 3')
    parser.add_argument('--scenario', action='append', choices=SCENARIOS,
                        help='only run these depth scenarios')
    parser.add_argument('--through', type=int, choices=range(1, 15), default=14,
                        help='stop after this numbered step')
    parser.add_argument('--step', action='append', type=int, choices=range(1, 15),
                        help='only run these acceptance steps, with the earlier steps listed for them '
                             'in main(); --through N runs every step up to N')
    args = parser.parse_args()
    if args.group not in ('acceptance', 'depth'):
        parser.error('OMACS_LIVE_GROUP must be acceptance or depth')
    depth = args.group == 'depth'
    if args.scenario and not depth:
        parser.error('--scenario requires --group depth')
    if args.step and depth:
        parser.error('--step requires --group acceptance')
    steps = set(args.step) if args.step else None
    if steps:
        if 14 in steps:
            steps.add(7)
        if 4 in steps:
            steps.add(3)
        if 9 in steps:
            # Step 9 returns to the session that step 8 named.
            steps.add(8)
        if steps & {3, 8, 12, 14}:
            # These read or resume what step 2 created.
            steps.add(2)
        steps.add(1)
    if depth:
        WORK = BASE / 'depth-work'
    BASE.mkdir(mode=0o700, exist_ok=True)
    WORK.mkdir(mode=0o700, parents=True, exist_ok=True)
    with (BASE / 'lock').open('w') as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            parser.error('another live run is using the shared scratch project')
        run = Path(tempfile.mkdtemp(prefix=time.strftime('%Y%m%dT%H%M%S-'), dir=BASE))
        print(f'Evidence: {run}', flush=True)
        metadata = command(['snap', 'list', 'emacs'], check=False).stdout if shutil.which('snap') else ''
        (run / 'machine.txt').write_text(metadata + 'Graphical lane: local Xvfb (not a physical desktop).\n'
                                          'Terminal lane: loopback SSH within tmux.\n')
        profiles = args.profile or (('bare-tty', 'bare-x') if depth else PROFILES)
        checks = SCENARIOS if depth else STEPS
        if depth:
            prepare(command, WORK, run)
        results = {}
        for profile in profiles:
            if depth:
                live = Live(run, profile)
                try:
                    results[profile] = Depth(live, WORK, args.scenario).run()
                finally:
                    live.close()
            else:
                for name in ('hello.txt', 'follow.txt', 'child.txt'):
                    (WORK / name).unlink(missing_ok=True)
                (WORK / 'README.txt').write_text('Scratch project for the omacs live acceptance checks.\n')
                (WORK / 'notes.txt').write_text('Second code window for the layout check.\n')
                results[profile] = Live(run, profile).run(args.through, steps)
        columns = ' | '.join(profiles)
        lines = [f'Step | {columns} | Check', f'--- | {" | ".join("---" for _ in profiles)} | ---']
        for number, title in checks.items():
            cells = ' | '.join(results[p][0][number][0] for p in profiles)
            lines.append(f'{number} | {cells} | {title}')
        lines.extend(('', 'Cost (omp stats, maximum observed per session, USD):'))
        for profile, (_, cost) in results.items():
            lines.append(f'{profile}: ${sum(cost.values()):.6f}; {json.dumps(cost)}')
        if depth:
            lines.append('HUMAN: the image screenshots are from Xvfb, not from a physical display.')
        else:
            lines.append('HUMAN: verify visual usability on the physical desktop or X forwarding; '
                         'the GUI screenshots are from Xvfb. Repeat Shift-Enter on the user’s actual remote terminal; '
                         'the automated SSH lane uses loopback and xterm.')
        summary = '\n'.join(lines) + '\n'
        (run / 'summary.txt').write_text(summary)
        print(summary, end='')
        return int(any(status == 'FAIL' for result, _ in results.values() for status, _ in result.values()))


if __name__ == '__main__':
    def interrupt(_signum, _frame):
        raise KeyboardInterrupt

    signal.signal(signal.SIGTERM, interrupt)
    try:
        raise SystemExit(main())
    except KeyboardInterrupt:
        raise SystemExit(130)
