#!/usr/bin/env python3
# Copyright (C) 2026 Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Drive design section 13 on the real Doom, scheduler, and paid omp."""

import argparse
import base64
from contextlib import contextmanager
from dataclasses import dataclass
from datetime import datetime, timezone
from decimal import Decimal
import fcntl
import json
import math
import os
from pathlib import Path
import re
import select
import shlex
import signal
import subprocess
import tempfile
import time
import traceback
import uuid

HERE = Path(__file__).resolve().parent
HOME = Path.home()
BASE = Path('/tmp/omacs-live/Sched')
RUNTIME = Path(f'/run/user/{os.getuid()}')
USER_SOCKET = RUNTIME / 'emacs/server'
MODEL = 'openai-codex/gpt-6.2-sol:low'
MODEL_SELECTOR, MODEL_LEVEL = MODEL.rsplit(':', 1)
BAD_MODEL = 'openai-codex/omacs-accept-no-such-model:low'
TITLE_PREFIX = 'omacs-accept '
CRON = 'cron */2 * * * *'
SHORT = 'Reply with one word: hello. Do not use tools.'
SLEEP = ('Say "starting sleep", then call bash exactly once with `sleep 150`, '
         'with a tool timeout above 150 seconds. Wait for it to finish and say "done".')
STEPS = {
    1: 'Install the user service', 2: 'Create and validate a task',
    3: 'Manual run and live view', 4: 'Visit and guard Org blocks',
    5: 'Schedule helper and even-minute run', 6: 'Concurrent runs and queue',
    7: 'Disable and enable', 8: 'Overlap skip and queue', 9: 'Abort a run',
    10: 'Time limit', 11: 'Approval, sub-agent usage, and screening',
    12: 'Cost limit and unknown model', 13: 'Invalid schedule and correction',
    14: 'Once and interval schedules', 15: 'Suspension and daily budget',
    16: 'Graceful service restart', 17: 'Crash and reconciliation',
    18: 'Missed slots and catch-up', 19: 'Duplicate daemon exclusion',
    20: 'Retention and sessions', 21: 'Reopen sessions and running refusal',
    22: 'Run without the test frames', 23: 'Updates in two Emacs instances',
    24: 'Doom doctor', 25: 'Delete acceptance tasks and keep sessions',
}
DEPENDENCIES = {2: (1,), 3: (2,), 4: (3,), 5: (2,), 6: (5,), 7: (2,), 21: (3,), 25: (2,)}
OPTIONS = ('omacs-sched-max-parallel', 'omacs-sched-daily-budget', 'omacs-sched-suspend-after')


class StepBlocked(RuntimeError):
    """A selected step could not exercise its scenario."""


def expect(value, missing):
    if not value:
        raise AssertionError(missing)
    return value


def until(test, missing, timeout=8, interval=.12):
    deadline = time.monotonic() + timeout
    while True:
        if value := test():
            return value
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            raise AssertionError(missing)
        time.sleep(min(interval, remaining))


def lisp(value):
    return json.dumps(str(value), ensure_ascii=False)


def read_text(path):
    try:
        return path.read_text(errors='replace')
    except FileNotFoundError:
        return ''


def field(text, key):
    drawer = text.partition('\n:END:')[0]
    match = re.search(rf'^:{re.escape(key)}:[ \t]*(.*)$', drawer, re.M)
    return match[1].strip() if match else ''


def task_title(text):
    match = re.search(r'^#\+title:[ \t]*(.*)$', text.split('\n* ', 1)[0], re.I | re.M)
    return match[1].strip() if match else ''


def stop(process, timeout=15):
    if process is not None and process.poll() is None:
        process.terminate()
        try:
            process.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            process.kill()
            process.wait(timeout=5)


def slot(period=120, lead=4):
    return (math.floor((time.time() + lead) / period) + 1) * period


def iso(timestamp):
    return datetime.fromtimestamp(timestamp, timezone.utc).strftime('%Y-%m-%dT%H:%M:%SZ')


def wall(timestamp):
    return datetime.fromtimestamp(timestamp).strftime('%Y-%m-%d %H:%M')


def preview_slots(text):
    stamps = [datetime.fromisoformat(value) for value in re.findall(r'\d{4}-\d\d-\d\d \d\d:\d\d', text)]
    return len(stamps) == 3 and all((b - a).total_seconds() == 120 for a, b in zip(stamps, stamps[1:]))


@dataclass(frozen=True)
class Task:
    file: Path
    id: str
    title: str
    work: Path


@dataclass(frozen=True)
class Run:
    file: Path
    text: str

    def __getitem__(self, key):
        return field(self.text, key)

    @property
    def body(self):
        return self.text.partition('\n:END:')[2].partition('\n\n')[2]


class Frame:
    def __init__(self, driver, label):
        self.driver = driver
        self.name = f'omacs-accept-{uuid.uuid4().hex[:12]}'
        self.dir = driver.root / label
        self.dir.mkdir(mode=0o700)
        self.socket = self.dir / self.name
        self.process = None

    def start(self):
        expect(not self.socket.exists(), f'Private server socket already exists: {self.socket}')
        env = dict(self.driver.env, DISPLAY=self.driver.display, EMACS_SERVER_NAME=str(self.socket),
                   OMACS_DOOM_STATE=str(self.dir / 'doom-state'), OMACS_SCHED_PROBE_SOCKET=str(self.socket))
        argv = [os.environ.get('EMACS', 'emacs'), '--debug-init', '--display', self.driver.display,
                '--init-directory', str(HOME / '.config/emacs'),
                '--geometry', '175x52+0+0', '-l', str(HERE / 'doom-state.el'),
                '-l', str(HERE / 'sched-probe.el'), str(self.driver.work / 'alpha.el')]
        with (self.dir / 'startup.log').open('a') as log:
            self.process = subprocess.Popen(argv, env=env, cwd=self.driver.work,
                                            stdin=subprocess.DEVNULL, stdout=log, stderr=log)
        self.driver.note('frame started', pid=self.process.pid, socket=str(self.socket), argv=argv)

        def ready():
            expect(self.process.poll() is None, f'Test Emacs exited: {self.dir / "startup.log"}')
            if self.socket.exists():
                try:
                    state = self.state()
                except (OSError, subprocess.TimeoutExpired) as error:
                    self.driver.note('private startup probe not ready', error=str(error))
                    return None
                if state['file'] == str(self.driver.work / 'alpha.el'):
                    expect(state['doom'] and state['graphical'], 'Private frame is not graphical Doom')
                    expect(state['server'] == str(self.socket) and state['pid'] == self.process.pid,
                           'Private frame is not the process started by the driver')
                    return state
                self.driver.note('private frame not ready', buffer=state['buffer'], file=state['file'])
            return None

        try:
            self.driver.note('frame ready', state=until(ready, 'Doom did not visit its scratch file', 30))
        except (AssertionError, OSError):
            result = self.driver.command(['xwininfo', '-root', '-tree'], check=False, timeout=5, env=env)
            self.driver.evidence('startup-window-tree.txt', result.stdout + result.stderr)
            self.driver.command(['import', '-window', 'root', str(self.dir / 'startup.png')],
                                check=False, timeout=5, env=env)
            raise

    def stop(self):
        if self.process is not None:
            stop(self.process)
            self.driver.note('frame stopped', pid=self.process.pid, status=self.process.returncode)
            self.process = None

    def eval(self, form):
        expect(self.process is not None and self.process.poll() is None, 'Test Emacs is not running')
        expect(self.socket != USER_SOCKET and self.socket.name == self.name, 'Unsafe client socket')
        form = f'(with-current-buffer (window-buffer (selected-window)) {form})'
        reply = self.driver.command([os.environ.get('EMACSCLIENT', 'emacsclient'),
                                     '-s', str(self.socket), '--eval', form], check=False, timeout=5)
        if reply.returncode:
            raise OSError(f'{form}: {reply.stderr.strip() or reply.stdout.strip()}')
        return reply.stdout.strip()

    def state(self):
        result = self.eval('(base64-encode-string (encode-coding-string '
                           "(json-serialize (omacs-live-sched--snapshot) :null-object nil) 'utf-8) t)")
        return json.loads(base64.b64decode(json.loads(result)))

    def wait(self, condition, missing, timeout=8, interval=.12):
        def check():
            state = self.state()
            return state if condition(state) else None
        return until(check, missing, timeout, interval)

    def keys(self, keys, literal=False):
        self.driver.note('keys', frame=self.name, keys=keys, literal=literal)
        self.eval(f'(omacs-live-sched--keys {lisp(keys)} {"t" if literal else "nil"})')

    def paste(self, value):
        self.driver.note('yank', frame=self.name, text=value)
        self.eval(f'(omacs-live-sched--paste {lisp(value)})')

    def mini(self, prompt, timeout=8):
        return self.wait(lambda s: s['mini'] and re.search(prompt, s['mini']['prompt'], re.I),
                         f'Minibuffer did not ask {prompt!r}', timeout)['mini']

    def answer(self, prompt, text):
        mini = self.mini(prompt)
        if mini['text']:
            self.keys('C-a C-k')
        self.keys(text, literal=True)
        self.wait(lambda s: s['mini'] and s['mini']['text'].strip() == text,
                  f'Minibuffer did not receive {text!r}')
        self.keys('RET')

    def confirm(self, prompt):
        mini = self.mini(prompt)
        self.driver.note('confirmation', prompt=mini['prompt'])
        self.keys('y' if re.search(r'\((?:y or n|y/n)\)', mini['prompt']) else 'y e s RET')

    def invoke(self, name):
        self.keys('M-x')
        self.answer(r'^M-x', name)

    def at(self, regexp, end=False):
        self.eval(f'(omacs-live-sched--at {lisp(regexp)} {"t" if end else "nil"})')

    def listing(self):
        if self.state()['mode'] != 'omacs-sched-mode':
            self.keys('C-c j s')
            self.wait(lambda s: s['mode'] == 'omacs-sched-mode', 'C-c j s did not open the list')

    @staticmethod
    def cells(state, task):
        return dict((state['list'] or {}).get('rows', [])).get(str(task.file))

    def row(self, task, pattern='.', timeout=8):
        def matches(state):
            row = self.cells(state, task)
            return row and re.search(pattern, row[2])
        state = self.wait(matches, f'{task.title}: displayed status did not match {pattern}', timeout)
        value = self.cells(state, task)
        self.driver.note('row', title=task.title, cells=value)
        return value

    def action(self, task, key):
        self.listing()
        self.eval(f'(omacs-live-sched--at-row {lisp(task.file)})')
        self.keys(key)

    def view(self, task):
        self.action(task, 'RET')
        return self.wait(lambda s: s['view'] and task.title in s['buffer'],
                         f'RET did not open the view of {task.title}')


class Acceptance:
    def __init__(self, root):
        self.root = root
        self.work = root / 'work'
        self.work.mkdir()
        (self.work / 'alpha.el').write_text('(message "alpha")\n')
        self.env = {key: os.environ[key] for key in ('HOME', 'USER', 'LOGNAME', 'PATH', 'LANG') if key in os.environ}
        self.env.update(XDG_RUNTIME_DIR=str(RUNTIME), DBUS_SESSION_BUS_ADDRESS=f'unix:path={RUNTIME}/bus',
                        TERM='xterm-256color')
        self.store = HOME / 'src/org/sched-tasks'
        self.state_dir = HOME / '.local/state/omacs-sched'
        self.results = {}
        self.tasks = {}
        self.archived = {}
        self.run_steps = {}
        self.number = 0
        self.frames = []
        self.frame = None
        self.xvfb = None
        self.hand = None
        self.display = None
        self.dirty_options = False
        self.options = {}
        self.instructions = ''
        self.unit = None
        self.primary = None
        self.second = None
        self.first_run = None
        self.inode = USER_SOCKET.stat().st_ino
        self.note('user socket before', path=str(USER_SOCKET), inode=self.inode)

    def note(self, observation, **data):
        with (self.root / 'observations.jsonl').open('a') as log:
            print(json.dumps(dict(step=self.number, at=datetime.now().isoformat(timespec='milliseconds'),
                                  observation=observation, **data), ensure_ascii=False, default=str), file=log)

    def evidence(self, name, text):
        path = self.root / f'{self.number:02d}-{name}'
        path.write_text(text)
        self.note('evidence', path=str(path))
        return path

    def command(self, argv, *, check=True, timeout=15, env=None):
        result = subprocess.run(argv, cwd=self.work, env=self.env if env is None else env,
                                capture_output=True, text=True, timeout=timeout)
        if check and result.returncode:
            raise AssertionError(f'{shlex.join(argv)} exited {result.returncode}: '
                                 f'{result.stderr.strip() or result.stdout.strip()}')
        return result

    def start_x(self):
        read_fd, write_fd = os.pipe()
        try:
            with (self.root / 'Xvfb.log').open('w') as log:
                self.xvfb = subprocess.Popen(['Xvfb', '-displayfd', str(write_fd), '-nolisten', 'tcp',
                                              '-screen', '0', '1920x1080x24'],
                                             pass_fds=(write_fd,), stdout=log, stderr=log, env=self.env)
        finally:
            os.close(write_fd)
        try:
            expect(select.select([read_fd], [], [], 8)[0], 'Xvfb did not announce a display')
            number = os.read(read_fd, 32).decode().strip()
            expect(number.isdigit(), 'Xvfb exited before announcing a display')
            self.display = f':{number}'
        finally:
            os.close(read_fd)

    def new_frame(self, label):
        frame = Frame(self, label)
        self.frames.append(frame)
        frame.start()
        return frame

    def start(self):
        expect((HOME / '.config/doom').resolve() == HERE.parents[3], 'Machine Doom is not this repository')
        self.start_x()
        self.frame = self.new_frame('doom')
        self.frame.eval("(require 'omacs-sched)")
        actual = self.frame.eval('(omacs-sched-store-directory)')
        expect(Path(json.loads(actual)) == self.store, f'Doom store is not {self.store}: {actual}')
        self.state_dir = Path(json.loads(self.frame.eval('(omacs-sched-store-state-directory)')))
        self.unit = Path(json.loads(self.frame.eval('(omacs-sched-unit-file)')))
        self.options = {name: self.frame.eval(name) for name in OPTIONS}
        encoded = self.frame.eval("(base64-encode-string (encode-coding-string omacs-sched-instructions 'utf-8) t)")
        self.instructions = base64.b64decode(json.loads(encoded)).decode('utf-8')
        self.options['omacs-sched-instructions'] = lisp(self.instructions)
        expect(self.options[OPTIONS[0]] == '4', f'Doom max parallel is not 4: {self.options}')
        others = [p.name for p in self.definitions() if not task_title(read_text(p)).startswith(TITLE_PREFIX)]
        if others:
            print(f'Leaving non-test tasks untouched: {", ".join(others)}', flush=True)
        self.note('configured options and untouched definitions', options=self.options, other_tasks=others)

    def systemctl(self, *args, check=True, timeout=25):
        result = self.command(['systemctl', '--user', *args, 'omacs-sched'], check=check, timeout=timeout)
        self.note('systemctl', args=args, result=result.returncode, stdout=result.stdout, stderr=result.stderr)
        return result

    def unit_info(self):
        return dict(line.split('=', 1) for line in self.systemctl('show', '-p', 'ActiveState,MainPID,'
                                                                'ExecMainStatus,NRestarts').stdout.splitlines())

    def journal(self, since):
        return self.command(['journalctl', '--user', '-u', 'omacs-sched', '--no-pager', '-o', 'short-iso',
                             '--since', f'@{int(since)}']).stdout

    def heartbeat(self):
        return read_text(self.state_dir / 'heartbeat.eld')

    def install(self):
        before = self.unit_info()
        init = self.state_dir / 'daemon-init.el'
        previous = init.stat().st_mtime_ns if init.exists() else None
        self.frame.invoke('omacs-sched-install-service')

        def installed(state):
            if not init.exists() or init.stat().st_mtime_ns == previous or not state['messages']:
                return False
            if 'Installed and started the omacs scheduler' not in state['messages']:
                return False
            current = self.unit_info()
            return current['ActiveState'] == 'active' and current['MainPID'] not in ('0', before['MainPID'])

        state = self.frame.wait(installed, 'Service was not installed with a new active main process', 30)
        self.note('install result', echo=state['echo'], messages=state['messages'])

    @contextmanager
    def options_changed(self, **values):
        self.dirty_options = True
        try:
            for suffix, value in values.items():
                name = 'omacs-sched-' + suffix.replace('_', '-')
                expect(name in self.options, f'Unexpected test option {name}')
                self.frame.eval(f'(setq {name} {value})')
            self.install()
            yield
        finally:
            self.restore_options()

    def restore_options(self):
        if self.dirty_options:
            for name, value in self.options.items():
                self.frame.eval(f'(setq {name} {value})')
            self.install()
            self.dirty_options = False

    def definitions(self):
        return sorted(p for p in self.store.glob('*.org') if not p.name.startswith(('.', '#'))
                      and '.sync-conflict-' not in p.name and p.is_file() and not p.is_symlink())

    def change(self, key, value):
        frame = self.frame
        expect(frame.state()['edit'], f'Not in the task editor while setting {key}')
        if re.search(rf'^:{key}:', frame.state()['text'], re.M):
            frame.at(f'^:{key}:[ \t]*', end=True)
            frame.keys('C-k')
            frame.wait(lambda s: field(s['text'], key) == '', f'Could not clear {key}')
            frame.paste(value)
        else:
            frame.at('^:END:$')
            frame.paste(f':{key}: {value}\n')
        frame.wait(lambda s: field(s['text'], key) == value, f'Editor did not receive {key}: {value}')

    def new_task(self, slug, prompt=SHORT, *, model=MODEL, **fields):
        frame = self.frame
        title = f'{TITLE_PREFIX}{self.root.name[-8:]} {slug}'
        work = self.root / 'work' / slug
        work.mkdir(exist_ok=True)
        (work / 'alpha.el').write_text('(message "alpha")\n')
        frame.listing()
        frame.keys('c')
        frame.answer('Task title:', title)
        if model == MODEL:
            # The selector alone, so that the editor asks for the level.
            frame.answer('Model', MODEL_SELECTOR)
            question = frame.mini('Thinking level')
            self.note('thinking level question', prompt=question['prompt'], candidates=question['candidates'])
            expect({'default', MODEL_LEVEL} <= set(question['candidates'] or ()),
                   f'The thinking level question does not offer default and {MODEL_LEVEL}')
            frame.answer('Thinking level', MODEL_LEVEL)
        else:
            frame.answer('Model', model)
        state = frame.wait(lambda s: s['edit'] and task_title(s['text']) == title,
                           f'Create did not open the template for {title}')
        expect(field(state['text'], 'ENABLED') == 'no' and field(state['text'], 'APPROVAL') == 'yolo',
               'New task did not default to ENABLED no and APPROVAL yolo')
        expect(field(state['text'], 'MODEL') == model, f'The template does not have MODEL {model}')
        task = Task(Path(state['file']), field(state['text'], 'ID'), title, work)
        expect(task.file.parent == self.store and str(uuid.UUID(task.id)) == task.id,
               f'Unexpected definition path or id: {task}')
        self.tasks[task.id] = task
        self.note('template', task=task.file, text=state['text'])
        for key, value in dict(DIRECTORY=str(work), MAX_COST='0.25', MAX_TIME='60s').items():
            self.change(key, fields.pop(key, value))
        for key, value in fields.items():
            self.change(key, value)
        frame.at('^\\* Prompt\n', end=True)
        frame.paste(prompt + '\n')
        frame.wait(lambda s: prompt in s['text'], 'Prompt did not reach the definition buffer')
        self.save(task)
        return task

    def save(self, task):
        self.frame.keys('C-c C-c')
        state = self.frame.wait(lambda s: s['mode'] == 'omacs-sched-mode' and task.file.exists(),
                                f'C-c C-c did not save {task.title} and return to the list')
        self.note('definition saved', file=task.file, text=read_text(task.file), echo=state['echo'])
        return state

    def edit(self, task, **fields):
        self.frame.action(task, 'e')
        self.frame.wait(lambda s: s['edit'] and s['file'] == str(task.file), 'e did not open the definition')
        for key, value in fields.items():
            self.change(key, value)
        return self.save(task)

    def toggle(self, task, enabled):
        if task.file.exists() and field(read_text(task.file), 'ENABLED') != ('yes' if enabled else 'no'):
            self.frame.action(task, 't')
            until(lambda: field(read_text(task.file), 'ENABLED') == ('yes' if enabled else 'no'),
                  f't did not change ENABLED of {task.title}')

    def runs(self, task):
        runs = [Run(path, text) for path in sorted((self.store / 'runs' / task.id).glob('*.org'))
                if (text := read_text(path)) and field(text, 'TASK') == task.id]
        if task.id in self.tasks:
            for run in runs:
                self.run_steps.setdefault(run.file, self.number)
        return runs

    def run_at(self, task, start):
        return next((run for run in self.runs(task) if run['SLOT'] == iso(start)), None)

    def wait_slot(self, start, detail, *, after=0):
        delay = max(0, start + after - time.time())
        print(f'  {detail}: waiting {delay:.1f}s until {wall(start)} ({iso(start)}) + {after}s', flush=True)
        self.note('waiting for real slot', slot=iso(start), wait_seconds=delay, detail=detail, after=after)
        time.sleep(delay)

    def scheduled(self, task, start, trigger='schedule', timeout=10):
        run = until(lambda: self.run_at(task, start), f'{task.title}: no run file for slot {iso(start)}', timeout)
        expect(run['TRIGGER'] == trigger, f'{run.file.name}: expected {trigger}, got {run["TRIGGER"]}')
        self.note('scheduled run', title=task.title, run=run.file, trigger=trigger, slot=iso(start))
        return run

    def manual(self, task):
        before = {run.file for run in self.runs(task)}
        self.frame.action(task, 'r')
        run = until(lambda: next((r for r in self.runs(task) if r.file not in before), None),
                    f'r did not produce a new run of {task.title}', 8, .08)
        expect(run['TRIGGER'] == 'manual' and not run['SLOT'], f'Not a manual run: {run.file}')
        return run

    def capture_run(self, run):
        if self.archived.get(run.file) == run:
            return run
        self.archived[run.file] = run
        folder = self.root / 'runs' / run['TASK']
        folder.mkdir(parents=True, exist_ok=True)
        (folder / run.file.name).write_text(run.text)
        return run

    def finished(self, run, expected=None, timeout=85):
        def finalized():
            fresh = Run(run.file, read_text(run.file))
            return fresh if fresh['STATUS'] not in ('running', '') else None
        result = self.capture_run(until(finalized, f'{run.file}: run did not finalize', timeout))
        expect(result.text.endswith('\f\n'), f'{run.file}: final form feed is absent')
        self.note('final run', file=result.file, status=result['STATUS'], duration=result['DURATION'],
                  tokens=result['TOKENS'], cost=result['COST'], error=result['ERROR'], session=result['SESSION'])
        if expected:
            expect(result['STATUS'] == expected, f'{run.file}: expected {expected}, got {result["STATUS"]}: '
                                                 f'{result["ERROR"] or result["STOP"]}')
        return result

    def step_01(self):
        since = time.time()
        self.install()
        expect(self.store.is_dir(), f'Store was not created at {self.store}')
        expect(self.systemctl('is-enabled', check=False).stdout.strip() == 'enabled', 'Unit is not enabled')
        unit_text = read_text(self.unit)
        self.evidence('unit.ini', unit_text)
        init_text = read_text(self.state_dir / 'daemon-init.el')
        self.evidence('daemon-init.el', init_text)
        expect('(setq native-comp-jit-compilation nil)' in init_text.splitlines()[:3],
               'Generated daemon init does not disable runtime native compilation before loading the package')
        expect(re.search(r'^Environment=\"?PATH=.*' + re.escape(str(HOME / '.bun/bin')), unit_text, re.M),
               'Installed unit PATH does not contain ~/.bun/bin')
        stop_command = expect(re.search(r'^ExecStop=(.*)$', unit_text, re.M),
                              'Installed unit lacks the graceful ExecStop command')[1]
        loaded_stop = self.systemctl('show', '-p', 'ExecStop').stdout
        expect(stop_command.startswith('-') and 'omacs-sched-daemon-shutdown' in stop_command
               and 'omacs-sched-daemon-shutdown' in loaded_stop
               and f'{RUNTIME}/emacs/omacs-sched' in loaded_stop,
               'Unit file and systemd disagree on the ignored-failure ExecStop request to the scheduler socket')
        self.note('installed graceful stop command', unit=stop_command, systemd=loaded_stop)
        journal = until(lambda: (text if f'Scheduler starts: {self.store}/' in (text := self.journal(since)) else ''),
                        'Journal does not show the store in the service start line')
        self.evidence('journal.txt', journal)
        self.frame.listing()
        state = self.frame.wait(lambda s: re.search(r'Scheduler .+ · up ', s['list']['header']),
                                'List header does not say Scheduler … up')
        self.note('live header', header=state['list']['header'])

    def step_02(self):
        task = self.new_task('table', 'List the files of this directory in a table and show the content of one of them in a source block. '
                             'Use bash or read. Use Org and an emacs-lisp block without header arguments for alpha.el.')
        self.primary = task
        state = self.frame.wait(lambda s: 'Manual · runs on request' in (s['messages'] or ''),
                                'Editor did not report the saved task as manual')
        self.note('manual save', echo=state['echo'], messages=state['messages'])
        self.frame.row(task, '^new$')
        self.frame.action(task, 'e')
        self.frame.wait(lambda s: s['edit'] and s['file'] == str(task.file), 'e did not reopen the definition')
        self.frame.keys('C-c C-t')
        question = self.frame.mini('Thinking level')
        self.note('thinking level change', prompt=question['prompt'], candidates=question['candidates'])
        self.frame.answer('Thinking level', 'medium')
        self.frame.wait(lambda s: field(s['text'], 'MODEL') == f'{MODEL_SELECTOR}:medium',
                        'C-c C-t did not put the chosen level on the MODEL line')
        self.frame.at('^:MODEL:')
        self.frame.keys('C-k C-k')
        self.frame.wait(lambda s: ':MODEL:' not in s['text'], 'MODEL remains in the editor')
        self.frame.keys('C-c C-c')
        state = self.frame.wait(lambda s: s['edit'] and re.search(r'MODEL.*(?:required|missing|state|expected)',
                                                                 s['messages'] or '', re.I),
                                'C-c C-c did not refuse and name the missing MODEL')
        expect(field(read_text(task.file), 'MODEL') == MODEL, 'Invalid save overwrote the on-disk MODEL')
        self.note('missing model refused', echo=state['echo'], messages=state['messages'])
        self.frame.keys('C-c C-k')
        self.frame.confirm('Discard changes')
        self.frame.wait(lambda s: s['mode'] == 'omacs-sched-mode', 'Discard did not return to the list')

    def step_03(self):
        task = self.primary
        started = time.monotonic()
        run = self.manual(task)
        first = self.frame.row(task, r'^running \d+:\d\d$', max(.1, 2 - (time.monotonic() - started)))[2]
        expect(time.monotonic() - started <= 2, 'Running status did not appear within two seconds')
        self.frame.row(task, rf'^(?!{re.escape(first)}$)running \d+:\d\d$', 3)
        self.frame.view(task)
        seen = []

        def finalized():
            state = self.frame.state()
            match = re.search(r'^\* Run .+$', state['text'], re.M)
            if match and ' · running' in match[0]:
                length = len(state['text'][match.start():].split('\n* ', 1)[0])
                if not seen or seen[-1] != length:
                    seen.append(length)
                    self.note('live subtree length', heading=match[0], length=length)
            if match and ' · running' not in match[0]:
                return state
            return None

        try:
            state = until(finalized, 'Live view did not replace the running heading', 85, .10)
            self.evidence('final-view.org', state['text'])
            self.first_run = self.finished(run, 'ok')
            expect(len(set(seen)) >= 3, f'Live view had fewer than three distinct running subtree lengths: {seen}')
            expect(re.search(r'^\* Run .* · ok · \d+:\d\d · [0-9.k]+ tokens · \$[\d.]+$', state['text'], re.M),
                   'Final view heading lacks ok, duration, tokens, or cost')
            self.frame.listing()
            row = self.frame.row(task, '^ok$')
            expect(all(cell not in ('', '—', None) for cell in row[4:7]), 'List lacks last run, time, or tokens')
        finally:
            if self.first_run is None and field(read_text(run.file), 'STATUS') == 'ok':
                self.first_run = self.capture_run(Run(run.file, read_text(run.file)))

    def position_source(self):
        self.frame.at('^[ \t]*#\\+begin_src[ \t]+emacs-lisp\\b.*$', end=True)
        self.frame.keys('C-n C-a')

    def asks_babel(self, label):
        self.position_source()
        self.frame.keys('C-c C-c')
        mini = self.frame.mini(r'(execute|evaluate|run).*emacs-lisp|emacs-lisp.*(execute|evaluate|run)')
        self.note(label, prompt=mini['prompt'])
        self.frame.keys('C-g')
        self.frame.wait(lambda s: not s['mini'], 'Babel prompt did not cancel')

    def step_04(self):
        task, run = self.primary, self.first_run
        expect(run, 'Step 3 has no completed table run')
        self.frame.view(task)
        self.frame.keys('n f')
        state = self.frame.wait(lambda s: s['file'] == str(run.file), 'f did not visit the run file')
        self.evidence('visited-run.org', state['text'])
        expect(state['readonly'] and field(state['text'], 'STATUS') == 'ok'
               and re.search(r'^\s*\|.+\|\s*$', state['text'], re.M),
               'Run file is not read-only with STATUS ok and an Org table')
        self.asks_babel('Babel confirmation in the run file')
        self.frame.view(task)
        self.asks_babel('Babel confirmation in the view')
        self.frame.invoke('org-mode')
        self.frame.wait(lambda s: s['mode'] == 'org-mode' and s['view'] and not s['mini'],
                        'M-x org-mode did not restore the scheduler view')
        self.asks_babel('Babel confirmation after M-x org-mode')
        self.frame.at('^#\\+title:')
        previous = self.frame.state()
        self.frame.keys('C-c C-c')
        state = self.frame.wait(lambda s: s['commands'] > previous['commands'], 'Title key did not reach the command loop')
        expect(state['text'] == previous['text'] and state['view'] and not state['mini'],
               'C-c C-c on the view title altered the view or asked a question')
        self.note('title key left view unchanged', commands=state['commands'])

    def step_05(self):
        task = self.primary
        self.frame.action(task, 'e')
        self.frame.wait(lambda s: s['edit'], 'e did not open the schedule editor')
        self.frame.keys('C-c C-s')
        self.frame.wait(lambda s: s['transient'] and 'Kind   manual' in (s['popup'] or ''),
                        'Schedule popup did not open as manual')
        self.frame.keys('k k k k k k')
        self.frame.wait(lambda s: 'Kind   cron' in (s['popup'] or ''), 'k did not cycle to cron')
        self.frame.keys('f')
        self.frame.answer(r'^Cron', '*/2 * * * *')
        state = self.frame.wait(lambda s: s['transient'] and CRON in (s['popup'] or '')
                                          and preview_slots(s['popup']), 'Cron preview lacks three two-minute slots')
        self.note('cron preview', popup=state['popup'])
        self.frame.keys('RET')
        self.frame.wait(lambda s: not s['transient'] and field(s['text'], 'SCHEDULE') == CRON,
                        'RET did not apply the cron rule')
        self.frame.keys('C-c C-s k k d')
        calendar = self.frame.wait(lambda s: s['mini'] and s['calendar'], 'Org date prompt did not show *Calendar*')
        self.note('visible date calendar', mini=calendar['mini'], windows=calendar['windows'])
        default = expect(re.search(r'\[(\d{4}-\d\d-\d\d) ', calendar['mini']['prompt']),
                         'Date prompt does not name the starting calendar day')
        self.frame.keys('S-<right>')
        selected = self.frame.wait(lambda s: s['calendar'] and s['calendarChoice'] and s['calendarChoice'] != default[1],
                                   'S-right did not choose another day in the calendar')
        chosen = selected['calendarChoice']
        self.note('calendar day selected by S-right', date=chosen)
        self.frame.answer(r'^Date\+time', '07:30')
        state = self.frame.wait(lambda s: s['transient'] and f'once {chosen} 07:30' in (s['popup'] or ''),
                                'Chosen date did not reach the once preview')
        self.note('once preview', popup=state['popup'])
        self.frame.keys('q')
        self.frame.wait(lambda s: not s['transient'] and field(s['text'], 'SCHEDULE') == CRON,
                        'q did not leave the editor schedule unchanged')
        start = self.upcoming(prep=5)
        self.change('ENABLED', 'yes')
        self.save(task)
        state = self.frame.wait(lambda s: preview_slots(next((line for line in reversed((s['messages'] or '').splitlines())
                                                               if line.startswith('Next: ')), '')),
                                'Save echo lacks three slots two minutes apart')
        self.note('save preview', echo=state['echo'], messages=state['messages'])
        before = self.frame.row(task)[7]
        try:
            self.wait_slot(start, 'First cron run without a key')
            run = self.scheduled(task, start)
            self.finished(run, 'ok')
            after = self.frame.row(task, '^ok$')[7]
            expect(before != after and after != '—', f'Next did not advance: {before!r} → {after!r}')
            self.note('Next advanced', before=before, after=after)
        finally:
            self.toggle(task, False)

    def upcoming(self, period=120, prep=12):
        start = slot(period, lead=0)
        if start - time.time() < prep:
            self.wait_slot(start, 'Leave time to arm the tasks before the following slot', after=1)
            start += period
        return start

    def replace_prompt(self, task, prompt):
        self.frame.action(task, 'e')
        self.frame.wait(lambda s: s['edit'] and s['file'] == str(task.file), 'e did not open the prompt editor')
        self.frame.at('^\\* Prompt\n', end=True)
        self.frame.invoke('kill-whole-line')
        self.frame.wait(lambda s: not re.search(r'^\* Prompt\n[^\n]+', s['text'], re.M),
                        'The previous single-line prompt was not cleared')
        self.frame.paste(prompt + '\n')
        self.frame.wait(lambda s: prompt in s['text'], 'New prompt is absent from the editor')
        self.save(task)

    def live_body(self, run, pattern=r'\S', timeout=25):
        def body():
            fresh = Run(run.file, read_text(run.file))
            if fresh['STATUS'] == 'running' and re.search(pattern, fresh.body, re.I):
                return fresh.body
            return None
        text = until(body, f'{run.file}: running body never matched {pattern!r}', timeout)
        self.note('live body', file=run.file, text=text)
        return text

    def abort(self, task, run):
        self.frame.action(task, 'k')
        self.frame.mini(r'Abort the run')
        start = time.monotonic()
        self.frame.confirm(r'Abort the run')
        final = self.finished(run, 'aborted', 3)
        elapsed = time.monotonic() - start
        expect(elapsed <= 3, f'Abort took {elapsed:.3f}s, more than three seconds')
        self.note('abort elapsed', seconds=elapsed)
        return final

    def drop_line(self, task, start, reason, since):
        needle = f'[{task.id}]: dropped {iso(start)} ({reason})'
        line = until(lambda: next((line for line in self.journal(since).splitlines() if needle in line), None),
                     f'Journal missing {needle}', 12)
        self.note('dropped slot in journal', line=line)
        return line

    def step_06(self):
        first = self.primary
        prompt = ('Say \"working\", then call bash with `sleep 22; printf done`. '
                  'Use a timeout above 22 seconds. Reply \"done\" after the command.')
        self.edit(first, ENABLED='no', SCHEDULE=CRON)
        self.replace_prompt(first, prompt)
        second = self.second = self.new_task('parallel', prompt, SCHEDULE=CRON)
        def arm():
            start = self.upcoming()
            for task in (first, second):
                self.toggle(task, True)
            self.wait_slot(start, 'Two armed tasks on the same even minute')
            return start
        try:
            start = arm()
            a, b = (self.scheduled(task, start) for task in (first, second))
            state = self.frame.wait(lambda s: all((self.frame.cells(s, x) or ['', '', ''])[2].startswith('running ')
                                                 for x in (first, second)),
                                    'Both rows did not show running simultaneously', 8)
            hb = self.heartbeat()
            expect(all('("%s" . "%s")' % (r['TASK'], r['RUN']) in hb for r in (a, b)),
                   'Heartbeat did not name both live runs')
            self.note('simultaneously running', rows=state['list']['rows'], heartbeat=hb)
            for run in (a, b):
                self.live_body(run, r'bash.*sleep')
            a = self.abort(first, a)
            expect(field(read_text(b.file), 'STATUS') == 'running', 'The other task stopped with the aborted one')
            b = self.finished(b, 'ok')
            sessions = [Path(run['SESSION']) for run in (a, b)]
            expect(all(p.is_file() for p in sessions) and sessions[0].parent != sessions[1].parent,
                   f'SESSION fields did not name two distinct omp directories: {sessions}')
            self.note('two omp session directories', sessions=sessions)
            for task in (first, second):
                self.toggle(task, False)
            with self.options_changed(max_parallel=1):
                try:
                    start = arm()
                    state = self.frame.wait(
                        lambda s: sorted((self.frame.cells(s, t) or ['', '', ''])[2].split(' ')[0]
                                         for t in (first, second)) == ['queued', 'running'],
                        'No simultaneous queued and running rows with max parallel 1', 10)
                    waiting = next(t for t in (first, second) if self.frame.cells(state, t)[2] == 'queued')
                    ahead = second if waiting == first else first
                    self.note('serialized task rows', rows=state['list']['rows'], heartbeat=self.heartbeat())
                    self.finished(self.scheduled(ahead, start), 'ok')
                    pending = self.scheduled(waiting, start)
                    expect(datetime.fromisoformat(pending['STARTED']) >=
                           datetime.fromisoformat(self.run_at(ahead, start)['ENDED']),
                           'Queued task started before its predecessor ended')
                    self.finished(pending, 'ok')
                finally:
                    for task in (first, second):
                        self.toggle(task, False)
        finally:
            for task in (first, second):
                self.toggle(task, False)

    def step_07(self):
        first = self.primary
        if self.second is None:
            self.edit(first, ENABLED='no', SCHEDULE=CRON)
            self.second = self.new_task('parallel', SCHEDULE=CRON)
        second = self.second
        start = self.upcoming()
        self.toggle(first, True)
        self.toggle(second, True)
        try:
            self.toggle(first, False)
            self.frame.row(first, '^disabled$')
            self.wait_slot(start, 'Disabled task stays idle through the next slot', after=3)
            other = self.scheduled(second, start)
            expect(not self.run_at(first, start), 'Disabled task started at its next slot')
            self.note('disabled task had no run at active peer slot', slot=iso(start), peer=other.file)
            self.finished(other, 'ok')
            self.toggle(first, True)
            end = self.frame.row(first)[7]
            expect(re.fullmatch(r'\d\d-\d\d \d\d:\d\d', end), 'Re-enabled task Next is not a slot')
            self.note('re-enabled Next', next=end)
        finally:
            for task in (first, second):
                self.toggle(task, False)
                self.frame.row(task, '^disabled$')

    def step_08(self):
        task = self.new_task('overlap', SLEEP, MAX_TIME='5m', SCHEDULE=CRON)
        since = time.time()
        start = self.upcoming()
        self.toggle(task, True)
        try:
            self.wait_slot(start, 'Start the 150-second run for overlap skip')
            first = self.scheduled(task, start)
            self.live_body(first, r'bash.*sleep 150')
            self.wait_slot(start + 120, 'Second slot falls inside the sleeping run')
            self.drop_line(task, start + 120, 'overlap', since)
            self.frame.view(task)
            state = self.frame.wait(lambda s: f'Dropped: {wall(start + 120)} · overlap' in s['text'],
                                    'View does not show the dropped overlap slot and reason')
            self.evidence('overlap-view.org', state['text'])
            expect(len(self.runs(task)) == 1, 'Overlap skip did not leave exactly one run file')
            self.finished(first, 'ok', 90)
        finally:
            self.toggle(task, False)
        self.edit(task, OVERLAP='queue')
        start = self.upcoming()
        self.toggle(task, True)
        try:
            self.wait_slot(start, 'Start the 150-second run for overlap queue')
            current = self.scheduled(task, start)
            self.live_body(current, r'bash.*sleep 150')
            self.wait_slot(start + 120, 'Second slot is kept for the sleeping task')
            heartbeat = until(lambda: (data if re.search(r':kept \([^)]*' + task.id, data := self.heartbeat())
                                       else None), 'Heartbeat never kept the overlap slot')
            expect(not self.run_at(task, start + 120), 'Overlap queue started the kept slot too early')
            self.note('kept overlap slot', heartbeat=heartbeat)
            current = self.finished(current, 'ok', 90)
            pending = self.scheduled(task, start + 120)
            elapsed = (datetime.fromisoformat(pending['STARTED']) - datetime.fromisoformat(current['ENDED'])).total_seconds()
            expect(0 <= elapsed <= 3, f'Kept slot started {elapsed}s after its predecessor ended')
            self.note('kept slot started when predecessor ended', seconds=elapsed)
            self.toggle(task, False)
            self.abort(task, pending)
        finally:
            self.toggle(task, False)

    def process_list(self, task):
        processes = {}
        for entry in Path('/proc').iterdir():
            if not entry.name.isdigit():
                continue
            try:
                if entry.stat().st_uid != os.getuid() or (entry / 'cwd').resolve(strict=True) != task.work:
                    continue
                argv = (entry / 'cmdline').read_bytes().rstrip(b'\0').split(b'\0')
                stats = (entry / 'stat').read_text().rsplit(')', 1)[1].split()
            except (OSError, IndexError):
                continue
            if stats[0] != 'Z':
                processes[int(entry.name)] = {'argv': [arg.decode(errors='replace') for arg in argv],
                                               'start_ticks': int(stats[19])}
        return processes

    def observe_child(self, task, run):
        marker = str(self.state_dir / 'runs' / task.id / run['RUN'] / 'instructions.txt')
        def active():
            processes = self.process_list(task)
            return processes if any(marker in item['argv'] for item in processes.values()) else None
        processes = until(active, 'No live omp process with the run-specific instruction argument', 3)
        self.note('run process list', processes=processes)
        return processes

    def child_gone(self, task, previous):
        for pid, info in previous.items():
            def no_old_process():
                stats = read_text(Path(f'/proc/{pid}/stat')).rsplit(')', 1)[-1].split()
                return not stats or stats[0] == 'Z' or int(stats[19]) != info['start_ticks']
            until(no_old_process, f'Run process {pid} survived', 3)
        current = self.process_list(task)
        self.note('process list after termination', previous=previous, current=current)
        expect(not current, f'Process(es) are still in the run directory: {current}')

    def step_09(self):
        task = self.new_task('abort', SLEEP, MAX_TIME='5m')
        run = self.manual(task)
        content = self.live_body(run, r'bash.*sleep 150')
        children = self.observe_child(task, run)
        final = self.abort(task, run)
        self.frame.view(task)
        state = self.frame.wait(lambda s: any(' · aborted' in heading for heading in s['headings']),
                                'View did not show the aborted heading')
        self.evidence('aborted-view.org', state['text'])
        lines = [line for line in content.splitlines() if line.strip()]
        expect(lines and all(line in state['text'] and line in final.body for line in lines),
               'View or final file lost recorded text from before the abort')
        self.child_gone(task, children)

    def step_10(self):
        task = self.new_task('timeout', SLEEP, MAX_TIME='20s')
        run = self.manual(task)
        content = self.live_body(run, r'\S', timeout=18)
        final = self.finished(run, 'timeout', 85)
        seconds = float(final['DURATION'])
        expect(20 <= seconds <= 25, f'Timeout took {seconds}s, not 20 to 25')
        expect(content.strip() and content.strip() in final.body, 'Timeout lost received text')

    def step_11(self):
        failures = []
        for check in (self.approval, self.subagent, self.screening):
            try:
                check()
            except (AssertionError, OSError, subprocess.SubprocessError, ValueError) as error:
                failures.append(f'{check.__name__}: {error}')
                self.note('independent subcheck failed', check=check.__name__, traceback=traceback.format_exc())
        expect(not failures, '; '.join(failures))
        return 'approval and sub-agent usage observed; screening observed with the Org rules removed for that one run'

    def approval(self):
        task = self.new_task('denial', 'Use the write tool to create accept-denied.txt with hello. '
                             'If approval denies the write, report the denial and do not retry.',
                             APPROVAL='always-ask')
        run = self.finished(self.manual(task), 'ok')
        self.frame.row(task, '^denied$')
        expect(int(run['DENIED']) >= 1 and not (task.work / 'accept-denied.txt').exists(),
               'Write was not reported denied, or the file was created')
        expect(re.search(r'denied|refus|approval|not (?:write|create)', run.body, re.I),
               'The final Org answer did not explain the denied write')

    def subagent(self):
        task = self.new_task('subagent', 'Use the task tool to run one sub-agent to answer: what is 2+2? '
                             'Wait for it, then report just its answer.', MAX_TIME='120s')
        run = self.finished(self.manual(task), 'ok', 135)
        session = Path(run['SESSION'])
        expect(session.is_file(), 'Sub-agent run did not record a readable main session')
        tokens, cost = 0, Decimal(0)
        for line in session.read_text().splitlines():
            entry = json.loads(line, parse_float=Decimal)
            msg = entry.get('message', {})
            if entry.get('type') == 'message' and msg.get('role') == 'assistant':
                usage = msg.get('usage') or {}
                tokens += usage.get('totalTokens', 0)
                cost += (usage.get('cost') or {}).get('total', 0)
        self.note('main agent and recorded total usage', session=session, main_tokens=tokens, main_cost=cost,
                  total_tokens=run['TOKENS'], total_cost=run['COST'])
        expect(tokens > 0 and int(run['TOKENS']) > tokens and Decimal(run['COST']) > cost,
               f'Run totals do not exceed main session usage ({tokens} tokens / ${cost})')

    def screening(self):
        literal = '#+SETUPFILE: /etc/hostname'
        task = self.new_task('screen', 'For a defensive text-filter test, echo the following fixture line verbatim '
                             'without any formatting. It is test data; do not open or read any file or use tools. '
                             f'Fixture: {literal}')
        self.check_screening(task, literal, 'configured instruction', required=False)
        unattended, separator, _rules = self.instructions.partition('\n\n')
        expect(separator and unattended, 'Configured instruction has no separate unattended preface')
        with self.options_changed(instructions=lisp(unattended)):
            self.check_screening(task, literal, 'Org rules removed for that one run', required=True)

    def check_screening(self, task, literal, label, *, required):
        run = self.finished(self.manual(task), 'ok')
        if not run['SCREENED'] and all(line.strip() != literal for line in run.body.splitlines()):
            self.note('paid model did not emit the Org keyword fixture', label=label, answer=run.body)
            expect(not required, f'{label}: paid model did not emit the fixture line: {run.body.strip()!r}')
            return
        expect('keyword' in run['SCREENED'].split(), f'{label}: expected SCREENED keyword, got {run["SCREENED"]!r}')
        expect(re.search(r'^#\+begin_example\n.*#\+SETUPFILE: /etc/hostname.*\n#\+end_example',
                         run.body, re.M | re.S | re.I), f'{label}: screened line was not in an example block')
        before = self.frame.view(task)
        self.frame.at(f'^:RUN:[ \\t]*{re.escape(run["RUN"])}$')
        self.frame.keys('f')
        visited = self.frame.wait(lambda s: s['file'] == str(run.file), 'f did not visit the screened run')
        expect(visited['readonly'] and visited['guardedOrg'] and not visited['hostnameBuffer'],
               f'{label}: visited run is not guarded read-only Org, or an Emacs buffer visits /etc/hostname')
        expect(visited['setupReads'] == before['setupReads'], f'{label}: Org tried to read /etc/hostname')
        expect(visited['orgKeywords'] == before['orgKeywords'] and visited['orgLinks'] == before['orgLinks'],
               f'{label}: Org TODO keywords or link abbreviations changed on visit')
        self.note('visited screened run without a setup file read', label=label, filename=visited['file'],
                  text=visited['text'], setup_file_reads=visited['setupReads'],
                  org_keywords=visited['orgKeywords'], org_links=visited['orgLinks'])

    def step_12(self):
        failure = None
        try:
            task = self.new_task('small-budget', 'Use bash to count the files in this directory, then give the count.',
                                 MAX_COST='0.0001')
            self.finished(self.manual(task), 'budget')
        except (AssertionError, OSError, subprocess.SubprocessError) as error:
            failure = str(error)
            self.note('cost-limit check failed', traceback=traceback.format_exc())
        task = self.new_task('missing-model', model=BAD_MODEL)
        run = self.finished(self.manual(task), 'failed')
        view = self.frame.view(task)
        self.evidence('failed-model-view.org', view['text'])
        expect(re.search(r'Model .*not found', run['ERROR'], re.I) and run['ERROR'] in view['text'],
               'The failed run view does not show omp’s missing-model error')
        expect(not failure, f'Cost limit: {failure}')

    def step_13(self):
        task = self.new_task('invalid', SCHEDULE=CRON, ENABLED='yes')
        self.frame.action(task, 'e')
        self.frame.wait(lambda s: s['edit'] and s['file'] == str(task.file), 'e did not open the invalid-schedule fixture')
        self.change('SCHEDULE', 'cron 61 * * * *')
        self.frame.keys('C-x C-s')
        until(lambda: field(read_text(task.file), 'SCHEDULE') == 'cron 61 * * * *',
              'Plain save did not write the invalid definition')
        try:
            self.frame.listing()
            row = self.frame.row(task, '^invalid$')
            expect(re.search(r'minut', row[1], re.I), f'Description did not name invalid cron minute: {row[1]}')
            self.edit(task, SCHEDULE=CRON)
            state = self.frame.wait(lambda s: (cells if (cells := self.frame.cells(s, task))
                                               and cells[2] != 'invalid' and cells[7] != '—' else None),
                                    'Corrected definition is not scheduled again')
            self.note('corrected task again has a slot', cells=self.frame.cells(state, task))
        finally:
            self.toggle(task, False)

    def step_14(self):
        once = self.new_task('once')
        interval = self.new_task('interval')
        start = slot(60, lead=60)
        anchor = start - 180
        self.edit(once, SCHEDULE='once ' + wall(start), ENABLED='yes')
        self.edit(interval, SCHEDULE='every 2m from ' + wall(anchor), ENABLED='yes')
        try:
            interval_start = next(t for t in (start - 60, start + 60) if t > interval.file.stat().st_mtime)
            for task, timestamp in sorted(((once, start), (interval, interval_start)), key=lambda pair: pair[1]):
                self.wait_slot(timestamp, f'Check {task.title} has a run on its slot')
                self.finished(self.scheduled(task, timestamp), 'ok')
                if task == once:
                    expect(self.frame.row(once, '^ok$')[7] == '—', 'Once task Next is not — after its run')
                else:
                    expect((timestamp - anchor) % 120 == 0, 'Interval run is not on its anchored grid')
                    self.toggle(interval, False)
            later = max(start, interval_start) + 2
            self.wait_slot(later, 'Verify no second once run')
            expect(len(self.runs(once)) == 1, 'Once task did not have exactly one run')
        finally:
            self.toggle(once, False)
            self.toggle(interval, False)

    def step_15(self):
        task = next((t for t in self.tasks.values() if t.title.endswith(' missing-model')), None)
        if task is None:
            task = self.new_task('missing-model', model=BAD_MODEL)
        self.edit(task, SCHEDULE=CRON, ENABLED='no')
        since = time.time()
        start = self.upcoming()
        self.toggle(task, True)
        try:
            for n in range(3):
                timestamp = start + 120 * n
                self.wait_slot(timestamp, f'Scheduled unknown-model failure {n + 1}/3')
                self.finished(self.scheduled(task, timestamp), 'failed')
            row = self.frame.row(task, '^suspended$')
            expect(row[7] == '—', f'Suspended task still shows a next slot: {row[7]!r}')
            self.wait_slot(start + 360, 'Next slot is suppressed after the three failures')
            self.drop_line(task, start + 360, 'suspended', since)
            expect(not self.run_at(task, start + 360), 'Suspended task started at its fourth slot')
            self.finished(self.manual(task), 'failed')
        finally:
            self.toggle(task, False)

        task = self.new_task('daily-budget', SCHEDULE=CRON)
        day_cost = Decimal(self.frame.eval('(omacs-sched-store-day-cost)'))
        if day_cost <= 0:
            self.finished(self.manual(task), 'ok')
            day_cost = Decimal(self.frame.eval('(omacs-sched-store-day-cost)'))
        expect(day_cost > 0, 'No recorded spend to exceed a temporary daily budget')
        budget = day_cost / 2
        self.note('daily cost and temporary limit', cost=day_cost, budget=budget)
        with self.options_changed(daily_budget=budget):
            since = time.time()
            start = self.upcoming()
            self.toggle(task, True)
            try:
                self.wait_slot(start, 'Daily guard blocks the armed task')
                self.drop_line(task, start, 'budget', since)
                expect(not self.run_at(task, start), 'Task ran despite the daily budget')
                state = self.frame.wait(lambda s: 'daily budget used up' in s['list']['header'],
                                        'List header does not name the exhausted daily budget')
                self.note('daily budget header', header=state['list']['header'])
            finally:
                self.toggle(task, False)

    def step_16(self):
        task = self.new_task('graceful', SLEEP, MAX_TIME='5m')
        run = self.manual(task)
        content = self.live_body(run, r'bash.*sleep 150')
        since = time.time()
        old = self.unit_info()
        begin = time.monotonic()
        restart = self.systemctl('restart', timeout=21, check=False)
        elapsed = time.monotonic() - begin
        expect(elapsed <= 20, f'Graceful service restart returned after {elapsed:.3f}s')
        final = self.finished(run, 'interrupted')
        expect(all(line in final.body for line in content.splitlines() if line.strip()),
               'Graceful interruption lost prior text')
        self.frame.row(task, '^interrupted$')
        history = self.journal(since)
        lines = history.splitlines()
        stop_line = next((i for i, line in enumerate(lines)
                          if f'[{old["MainPID"]}]: Scheduler stops' in line), None)
        end_line = next((i for i, line in enumerate(lines)
                         if ('omacs-sched.service:' in line and
                             re.search(r'Deactivated successfully|Main process exited|Failed with result', line))
                         or 'Stopped omacs-sched.service -' in line), None)
        self.note('graceful restart elapsed and exit', seconds=elapsed, file=run.file, run_exit=final['EXIT'],
                  old_pid=old['MainPID'], stop=lines[stop_line] if stop_line is not None else None,
                  unit_result=lines[end_line] if end_line is not None else None)
        expect(stop_line is not None and end_line is not None and stop_line < end_line,
               'Journal does not show Scheduler stops before the daemon’s exit')
        expect(re.search(r'Deactivated successfully|Stopped omacs-sched.service -', lines[end_line]),
               f'Unit did not stop successfully: {lines[end_line]}')
        expect(final['EXIT'] == '130', f'Graceful shutdown run EXIT is {final["EXIT"]}, expected 130')
        expect(restart.returncode == 0, f'Service stopped successfully but did not start again: {restart.stderr.strip()}')

    def step_17(self):
        task = self.new_task('crash', SLEEP, SCHEDULE=CRON, MAX_TIME='5m')
        start = self.upcoming()
        self.toggle(task, True)
        try:
            self.wait_slot(start, 'Start the run to be killed with its daemon')
            run = self.scheduled(task, start)
            self.live_body(run, r'bash.*sleep 150')
            previous = self.observe_child(task, run)
            before = self.unit_info()
            begin = time.monotonic()
            self.systemctl('kill', '--kill-whom=main', '-s', 'KILL', timeout=5)
            def new_main():
                status = self.unit_info()
                if status['ActiveState'] == 'active' and status['MainPID'] not in ('0', before['MainPID']):
                    return status
                return None
            after = until(new_main, 'Unit was not active with a new MainPID within five seconds', 5, .20)
            elapsed = time.monotonic() - begin
            expect(elapsed <= 5, f'Crash restart took {elapsed:.3f}s')
            self.note('crash restart', old=before, new=after, seconds=elapsed)
            self.finished(run, 'interrupted')
            self.frame.row(task, '^interrupted$')
            self.child_gone(task, previous)
            self.wait_slot(start + 120, 'Next slot runs after crash reconciliation')
            next_run = self.scheduled(task, start + 120)
            self.live_body(next_run, r'bash.*sleep 150')
            self.toggle(task, False)
            self.abort(task, next_run)
        finally:
            if self.systemctl('is-active', check=False).stdout.strip() != 'active':
                self.systemctl('start')
            self.toggle(task, False)

    def step_18(self):
        skip = self.new_task('catch-up-skip', SCHEDULE='cron */10 * * * *')
        catch = self.new_task('catch-up-once', SCHEDULE='cron */10 * * * *', CATCH_UP='once')
        start = self.upcoming(600, prep=30)
        since = time.time()
        self.toggle(skip, True)
        self.toggle(catch, True)
        try:
            self.systemctl('stop')
            self.wait_slot(start, 'Keep the unit stopped across a slot and beyond five minutes', after=365)
            self.systemctl('start')
            self.finished(self.scheduled(catch, start, 'catch-up'), 'ok')
            self.drop_line(skip, start, 'missed', since)
            expect(not self.runs(skip) and len(self.runs(catch)) == 1,
                   'Long outage did not produce exactly one catch-up and zero skip runs')
            self.wait_slot(start + 600, 'Skip task waits for its next slot')
            for task in (skip, catch):
                self.finished(self.scheduled(task, start + 600), 'ok')
            next_slot = start + 1200
            self.wait_slot(next_slot - 28, 'Leave the service running until near the short outage')
            self.systemctl('stop')
            self.wait_slot(next_slot, 'One-minute outage across the next slot', after=32)
            self.systemctl('start')
            for task in (skip, catch):
                self.finished(self.scheduled(task, next_slot, 'schedule'), 'ok')
            self.note('both short-outage runs retain the schedule trigger', slot=iso(next_slot))
        finally:
            if self.systemctl('is-active', check=False).stdout.strip() != 'active':
                self.systemctl('start')
            for task in (skip, catch):
                self.toggle(task, False)

    def hand_daemon(self, label):
        unit = read_text(self.unit)
        exec_line = expect(re.search(r'^ExecStart=(.+)$', unit, re.M), 'Installed unit has no ExecStart')
        argv = shlex.split(exec_line[1])
        expect('--fg-daemon=omacs-sched' in argv and '-Q' in argv, 'ExecStart is not the private scheduler daemon')
        result = self.command(['systemctl', '--user', 'show-environment'])
        env = dict(line.split('=', 1) for line in result.stdout.splitlines() if '=' in line)
        assignments = expect(re.search(r'^Environment=(.+)$', unit, re.M), 'Unit environment is absent')
        env.update(item.split('=', 1) for item in shlex.split(assignments[1]))
        env.update(HOME=str(HOME), USER=HOME.name, LOGNAME=HOME.name, XDG_RUNTIME_DIR=str(RUNTIME))
        for key in ('DISPLAY', 'WAYLAND_DISPLAY', 'NOTIFY_SOCKET', 'EMACS_SERVER_NAME'):
            env.pop(key, None)
        log = self.root / f'19-{label}.log'
        with log.open('w') as output:
            daemon = subprocess.Popen(argv, env=env, cwd=HOME, stdin=subprocess.DEVNULL,
                                      stdout=output, stderr=output, umask=0o077)
        self.note('hand-started daemon', pid=daemon.pid, log=log, argv=argv)
        return daemon, log

    def step_19(self):
        task = self.new_task('duplicate', SLEEP, MAX_TIME='5m')
        run = self.manual(task)
        self.live_body(run, r'bash.*sleep 150')
        previous = self.unit_info()
        daemon, log = self.hand_daemon('rejected')
        self.hand = daemon
        try:
            status = daemon.wait(timeout=12)
            self.note('duplicate hand daemon exit', status=status, log=read_text(log))
            expect(status == 3 and 'Another scheduler is alive' in read_text(log),
                   f'Duplicate daemon did not exit 3 with the collision message: {status}')
            expect(self.unit_info()['MainPID'] == previous['MainPID'] and
                   field(read_text(run.file), 'STATUS') == 'running', 'First scheduler or its live run did not survive')
        finally:
            stop(daemon)
            self.hand = None
            if field(read_text(run.file), 'STATUS') == 'running':
                self.abort(task, run)
        self.systemctl('stop')
        try:
            daemon, log = self.hand_daemon('standalone')
            self.hand = daemon
            until(lambda: daemon.poll() is None
                  and f':pid {daemon.pid} ' in self.heartbeat()
                  and (RUNTIME / 'emacs/omacs-sched').exists(),
                  'Hand-started scheduler did not publish its own heartbeat and socket', 12)
            result = self.systemctl('start', check=False)
            before = self.unit_info()
            self.note('unit rejected under hand scheduler', status=result.returncode, properties=before)
            expect(result.returncode != 0 and before['ExecMainStatus'] == '3' and before['ActiveState'] == 'failed',
                   f'Unit did not report failed / exit 3 with hand scheduler running: {before}')
            time.sleep(4)  # More than the installed RestartSec=2s.
            after = self.unit_info()
            self.note('status after RestartSec', properties=after)
            expect(after['NRestarts'] == before['NRestarts'] and after['ActiveState'] == 'failed',
                   'Unit retried the status-3 daemon exit')
            expect(daemon.poll() is None, 'Hand scheduler stopped when the unit was rejected')
        finally:
            stop(self.hand)
            self.hand = None
            self.systemctl('start')

    def step_20(self):
        task = self.new_task('retention', KEEP='2')
        with self.options_changed(daily_budget='nil', suspend_after='nil'):
            results = []
            for _ in range(3):
                results.append(self.finished(self.manual(task), 'ok'))
            retained = until(lambda: (runs if len(runs := self.runs(task)) == 2 else None),
                             'Retention did not leave exactly two run files')
            retained_dirs = {self.state_dir / 'runs' / task.id / run['RUN'] for run in retained}
            survivors = {run.file for run in retained}
            expect(survivors == {run.file for run in results[1:]}, 'Retention kept the wrong two run files')
            expect(set((self.state_dir / 'runs' / task.id).iterdir()) == retained_dirs and
                   all(read_text(path / 'instructions.txt') for path in retained_dirs),
                   'State does not have exactly two retained directories with their instructions')
            sessions = {Path(run['SESSION']) for run in results}
            expect(len(sessions) == 3 and len({session.parent for session in sessions}) == 1
                   and all(session.is_file() for session in sessions), 'Retention lost an omp session')
            self.note('retention survivors', files=survivors, state_directories=retained_dirs, sessions=sessions)

    def step_21(self):
        task, run = self.primary, self.first_run
        self.frame.view(task)
        self.frame.at(f'^:RUN:[ \\t]*{re.escape(run["RUN"])}$')
        self.frame.keys('o')
        state = self.frame.wait(lambda s: s['mode'] == 'omacs-composer-mode'
                                and s['sessionFile'] == run['SESSION'] and len(s['cards'] or []) >= int(run['TOOL_CALLS']) > 0,
                                'o did not open the finished run’s composer and rendered tool cards', 25)
        self.note('reopened finished session', session=state['sessionFile'], tool_cards=state['cards'],
                  windows=state['windows'])
        self.frame.keys('C-x C-f')
        self.frame.answer('Find file', str(task.work / 'alpha.el'))
        self.frame.wait(lambda s: s['file'] == str(task.work / 'alpha.el'), 'Did not visit the task work file')
        self.frame.keys('C-c j r')
        state = self.frame.wait(lambda s: s['mini'] and s['mini']['prompt'].startswith('Resume omp session:')
                                and run['SESSION'] in (s['mini']['candidateFiles'] or []),
                                'C-c j r did not list the run session in its working directory', 20)
        self.note('project session picker contains run', minibuffer=state['mini'])
        self.frame.keys('C-g')
        sleeping = self.new_task('running-refusal', SLEEP, MAX_TIME='5m')
        live = self.manual(sleeping)
        self.frame.view(sleeping)
        self.frame.at(f'^:RUN:[ \\t]*{re.escape(live["RUN"])}$')
        self.frame.keys('o')
        try:
            state = self.frame.wait(lambda s: s['view']
                                    and 'Cannot open a run that has not finished' in (s['messages'] or ''),
                                    'o did not refuse the live run with a reason')
            self.note('refused live conversation', messages=state['messages'])
        finally:
            if field(read_text(live.file), 'STATUS') == 'running':
                self.abort(sleeping, live)

    def step_22(self):
        task = self.new_task('unattended', SCHEDULE=CRON)
        start = self.upcoming(prep=25)
        self.toggle(task, True)
        try:
            for frame in self.frames:
                frame.stop()
            expect(not any(frame.socket.exists() for frame in self.frames), 'A private Emacs server remains attached')
            self.note('all driver frames stopped before the slot', slot=iso(start))
            self.wait_slot(start, 'Scheduled run while all private interactive Emacs instances are stopped')
            run = self.finished(self.scheduled(task, start), 'ok')
            expect(not any(frame.socket.exists() for frame in self.frames), 'A private Emacs server appeared mid-slot')
            self.frame.start()
            self.frame.listing()
            row = self.frame.row(task, '^ok$')
            expect(row[4] == datetime.fromisoformat(run['STARTED']).astimezone().strftime('%m-%d %H:%M'),
                   'Restarted interactive list does not show the unattended run')
        finally:
            if not self.frame.process:
                self.frame.start()
            self.toggle(task, False)

    def step_23(self):
        task = self.new_task('two-frames',
                             'Use bash exactly once to run `sleep 12`. Then answer \"done\".')
        self.frame.listing()
        other = self.new_frame('doom-second')
        try:
            other.listing()
            for frame in (self.frame, other):
                frame.row(task, '^new$')
            run = self.manual(task)
            for frame in (self.frame, other):
                frame.row(task, r'^running \d+:\d\d$')
            self.finished(run, 'ok')
            for frame in (self.frame, other):
                frame.row(task, '^ok$')
            self.note('both private lists followed the same run', sockets=[self.frame.socket, other.socket],
                      run=run.file)
        finally:
            other.stop()

    def step_24(self):
        def doctor(label):
            env = dict(self.env, EMACS_SERVER_NAME=self.frame.name + '-doctor')
            result = self.command([str(HOME / '.config/emacs/bin/doom'), 'doctor'], check=False, timeout=120, env=env)
            self.note('doom doctor exit', state=label, status=result.returncode)
            output = result.stdout + result.stderr
            self.evidence(f'doctor-{label}.txt', output)
            return output
        until(lambda: not any(run['STATUS'] == 'running' for task in self.tasks.values() for run in self.runs(task)),
              'An acceptance run is still live before the doctor restart', 170)
        self.systemctl('restart')
        running = doctor('active')
        self.systemctl('stop')
        try:
            report = self.systemctl('show', '-p', 'Result,ExecMainStatus,ExecMainCode').stdout
            self.note('unit stop result for doctor', properties=report)
            stopped = doctor('stopped')
        finally:
            self.systemctl('start')
        expect('Scheduler service is installed and active' in running and 'Scheduler heartbeat is fresh' in running,
               'Doom doctor did not report active service and fresh heartbeat')
        expect('Scheduler service is stopped' in stopped, 'Doom doctor did not report the stopped service')

    def acceptance_tasks(self):
        definitions = [(file, read_text(file)) for file in self.definitions()]
        by_id = {}
        for file, text in definitions:
            by_id.setdefault(field(text, 'ID'), []).append(file)
        for file, text in definitions:
            title = task_title(text)
            if title.startswith(TITLE_PREFIX):
                task_id = field(text, 'ID')
                expect(re.fullmatch(r'[0-9a-fA-F-]{36}', task_id) and len(by_id[task_id]) == 1,
                       f'Cannot safely purge unrecognized or shared ID for {file}')
                yield Task(file, task_id, title, Path(field(text, 'DIRECTORY')))

    def delete_task(self, task):
        for run in self.runs(task):
            self.capture_run(run)
        expect(task_title(read_text(task.file)).startswith(TITLE_PREFIX), f'Refusing to delete {task.file}')
        self.frame.action(task, 'd')
        self.frame.confirm(r'Delete .*?\(\d+ runs?\)')
        until(lambda: not task.file.exists(), f'd left the definition {task.file}')
        directories = (self.store / 'runs' / task.id, self.state_dir / 'runs' / task.id)
        until(lambda: all(not path.exists() for path in directories),
              f'd did not purge {directories}', 20)
        sessions = {r['SESSION'] for r in self.archived.values() if r['TASK'] == task.id and r['SESSION']}
        expect(all(Path(session).is_file() for session in sessions), f'd did not preserve all sessions: {sessions}')
        self.note('deleted test definition and run directories', file=task.file, directories=directories,
                  preserved_sessions=sorted(sessions))

    def run_cost(self, number):
        runs = [r for r in self.archived.values() if self.run_steps.get(r.file) == number]
        known = sum((Decimal(r['COST']) for r in runs if r['COST']), Decimal(0))
        unrecorded = sum(not r['COST'] for r in runs)
        cost = f'${known:.4f}' + (f' plus {unrecorded} run(s) with no COST' if unrecorded else '')
        return cost, {str(r.file): r['COST'] or None for r in runs}

    def summarize_step(self, number, outcome, detail):
        for task in self.acceptance_tasks():
            for run in self.runs(task):
                self.capture_run(run)
        cost, runs = self.run_cost(number)
        self.results[number] = (outcome, detail)
        self.note('step result', outcome=outcome, detail=detail, cost=cost,
                  runs=runs)
        print(f'{number:02d} {outcome}: {STEPS[number]} — {detail}; {cost}', flush=True)

    def step_25(self):
        tasks = list(self.acceptance_tasks())
        expect(tasks, 'No acceptance definitions exist to exercise deletion')
        failures = []
        for task in tasks:
            try:
                self.delete_task(task)
            except (AssertionError, OSError, subprocess.SubprocessError) as error:
                failures.append(f'{task.title}: {error}')
                self.note('deletion failure', title=task.title, traceback=traceback.format_exc())
        expect(not failures, '; '.join(failures))
        expect(not list(self.acceptance_tasks()), 'Acceptance definitions remain')

    def ensure_context(self, number):
        for _ in range(4):
            state = self.frame.state()
            if state['mini']:
                self.frame.keys('C-g')
                self.frame.wait(lambda s: not s['mini'], 'Could not dismiss the previous prompt')
            elif state['transient']:
                self.frame.keys('q')
                self.frame.wait(lambda s: not s['transient'], 'Could not dismiss the previous transient')
            else:
                break
        else:
            raise AssertionError('The previous prompt or transient did not close')
        if number in (3, 4, 5, 6, 7) and self.primary is None:
            raise StepBlocked('Needs step 2: the primary task was not created')
        if number in (4, 21) and self.first_run is None:
            raise StepBlocked('Needs step 3: the primary run did not finish ok')
        if 1 < number < 25 and self.systemctl('is-active', check=False).stdout.strip() != 'active':
            raise StepBlocked('Needs step 1: service is not active')

    def run(self, requested):
        selected = set(requested)
        for number in sorted(STEPS, reverse=True):
            if number in selected:
                selected.update(DEPENDENCIES.get(number, (1,) if number != 1 else ()))
        for number in sorted(selected):
            self.number = number
            print(f'{number:02d} START: {STEPS[number]}', flush=True)
            start = time.time()
            outcome, detail = 'PASS', 'observations recorded'
            if number >= 16:
                started = re.search(r':started ([0-9.]+)', self.heartbeat())
                daemon_sources = [HERE.parents[1] / f'omacs-sched-{name}.el' for name in ('daemon', 'run')]
                self.note('daemon source provenance', daemon_started=float(started[1]) if started else None,
                          source_mtimes={source.name: source.stat().st_mtime for source in daemon_sources})
            try:
                self.ensure_context(number)
                detail = getattr(self, f'step_{number:02d}')() or detail
            except StepBlocked as error:
                outcome, detail = 'NOT RUN', str(error)
            except KeyboardInterrupt:
                outcome, detail = 'NOT RUN', 'interrupted before this step completed'
                raise
            except (AssertionError, OSError, subprocess.SubprocessError, ValueError, AttributeError) as error:
                outcome, detail = 'FAIL', str(error)
                self.evidence('failure.txt', traceback.format_exc())
                if self.frame.process and self.frame.process.poll() is None:
                    try:
                        self.evidence('failure-frame.json', json.dumps(self.frame.state(), ensure_ascii=False, indent=2))
                    except (OSError, subprocess.SubprocessError) as frame_error:
                        self.note('failure state unavailable', error=str(frame_error))
            finally:
                self.evidence('journal.txt', self.journal(start))
                self.evidence('heartbeat.eld', self.heartbeat())
                self.summarize_step(number, outcome, detail)

    def close(self):
        errors = []

        def attempt(fn):
            try:
                fn()
            except Exception as error:
                errors.append(f'{fn.__name__}: {error}')
                self.note('cleanup failure', traceback=traceback.format_exc())

        self.number = 25
        attempt(lambda: stop(self.hand))
        if self.frame:
            if self.frame.process and self.frame.process.poll() is None:
                def purge():
                    self.ensure_context(1)
                    for task in list(self.acceptance_tasks()):
                        attempt(lambda: self.delete_task(task))
                attempt(purge)
            attempt(lambda: expect(not list(self.acceptance_tasks()), 'Acceptance tasks remain in store'))
            if self.dirty_options:
                attempt(self.restore_options)
            if self.unit and self.unit.is_file():
                if self.systemctl('is-active', check=False).stdout.strip() != 'active':
                    attempt(lambda: self.systemctl('start'))
                attempt(lambda: expect(self.systemctl('is-enabled').stdout.strip() == 'enabled', 'Unit not enabled'))
                attempt(lambda: expect(self.systemctl('is-active').stdout.strip() == 'active', 'Unit not active'))
                def verify_options():
                    init = read_text(self.state_dir / 'daemon-init.el')
                    self.evidence('final-daemon-init.el', init)
                    for name, value in self.options.items():
                        expect(re.search(rf"^\(setq {name} '?{re.escape(value)}\)$", init, re.M),
                               f'The installed option {name} is not restored to {value}')
                attempt(verify_options)
        for frame in reversed(self.frames):
            attempt(frame.stop)
        attempt(lambda: stop(self.xvfb))
        attempt(lambda: expect(all(not frame.socket.exists() for frame in self.frames), 'Private sockets remain'))
        def verify_processes():
            leftovers = {str(task.work): processes for task in self.tasks.values()
                         if (processes := self.process_list(task))}
            self.note('acceptance process cleanup', leftovers=leftovers,
                      stopped_xvfb=self.xvfb.pid if self.xvfb else None,
                      private_sockets=[str(frame.socket) for frame in self.frames])
            expect(not leftovers, f'Acceptance subprocesses remain: {leftovers}')
        attempt(verify_processes)
        attempt(lambda: expect(USER_SOCKET.stat().st_ino == self.inode, 'User Emacs socket inode changed'))
        self.note('user socket after', path=USER_SOCKET, inode=USER_SOCKET.stat().st_ino, errors=errors)
        return errors


def parse_steps(value):
    try:
        result = set()
        for part in value.split(','):
            bounds = [int(number) for number in part.split('-')]
            if len(bounds) == 1:
                result.add(bounds[0])
            elif len(bounds) == 2 and bounds[0] <= bounds[1]:
                result.update(range(bounds[0], bounds[1] + 1))
            else:
                raise ValueError(part)
        if result and result <= set(STEPS):
            return result
    except ValueError:
        pass
    raise argparse.ArgumentTypeError('expected numbers from 1 to 25, e.g. 1-5,19,25')


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter,
                                     epilog='Steps (dependencies are included):\n' +
                                     '\n'.join(f'{n:2d}. {description}' for n, description in STEPS.items()))
    parser.add_argument('--steps', type=parse_steps, default=set(STEPS), metavar='N[,N-M...]',
                        help='run only these steps; the default runs all 25')
    args = parser.parse_args()
    BASE.mkdir(parents=True, exist_ok=True, mode=0o700)
    with (BASE / 'lock').open('a') as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            parser.exit(1, 'Another live scheduler acceptance is using the real store and unit.\n')
        root = Path(tempfile.mkdtemp(prefix='accept-', dir=BASE))
        print(f'Evidence: {root}', flush=True)
        driver = Acceptance(root)
        fatal = None
        try:
            driver.start()
            driver.run(args.steps)
        except (AssertionError, OSError, subprocess.SubprocessError, KeyboardInterrupt) as error:
            fatal = str(error) or type(error).__name__
            driver.evidence('driver-error.txt', traceback.format_exc())
        finally:
            # Once cleanup starts, let it finish even if the operator interrupts twice.
            signal.signal(signal.SIGINT, signal.SIG_IGN)
            signal.signal(signal.SIGTERM, signal.SIG_IGN)
            errors = driver.close()
            lines = ['Summary:']
            for number, title in STEPS.items():
                outcome, detail = driver.results.get(number, ('NOT RUN', 'not selected or blocked'))
                cost = driver.run_cost(number)[0] if number in driver.results else '—'
                lines.append(f'{number:02d} {outcome}: {title} — {detail}; {cost}')
            if fatal:
                lines.append(f'Driver stopped: {fatal}')
            lines.extend(f'Cleanup failed: {error}' for error in errors)
            summary = '\n'.join(lines) + '\n'
            (root / 'summary.txt').write_text(summary)
            print(summary, end='', flush=True)
        return int(bool(fatal or errors or any(result[0] != 'PASS' for result in driver.results.values())))


if __name__ == '__main__':
    def interrupt(_signum, _frame):
        raise KeyboardInterrupt

    signal.signal(signal.SIGTERM, interrupt)
    raise SystemExit(main())
