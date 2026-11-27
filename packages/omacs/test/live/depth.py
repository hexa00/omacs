# Copyright (C) 2026 Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Roadmap scenarios driven through the phase-one live Emacs harness."""

import base64
import json
import os
from pathlib import Path
import random
import re
import signal
import sqlite3
import struct
import subprocess
import zlib


SCENARIOS = {
    'images': 'Attachment chips, inline data, large mention, graphical tool image',
    'generated-image': 'Assistant-generated image block',
    'agents': 'Task rows, roster, child transcript, steering, cancellation and ledger',
    'btw': 'Side question streams outside the main transcript',
    'tree': 'Label, rewind, revise, branch and fork',
    'review': 'Mark reviewed, revert hunk/file and conflict Ediff',
    'shell': 'Git reconciliation of raw shell file changes',
    'compact': 'Manual compaction and archived history',
    'auto-compact': 'Automatic compaction under a reduced threshold',
    'export': 'Export the conversation as HTML',
    'modes': 'Steering, follow-up, interrupt, retry, auto-compaction, fast and slow',
    'interrupt': 'Interrupt and send a replacement draft',
    'ask': 'One extension ask with mixed answers',
    'host': 'Three host tools and a URI for unsaved text',
    'goal': 'Create, pause and drop a bounded goal',
    'todo': 'Create phase and task, then edit its state',
    'ghost': 'Show and accept a prediction',
    'login': 'Observe OAuth URL without a browser, then cancel',
}
GRAPHICAL = {'images', 'generated-image'}
BASELINE = {'README.txt': 'Scratch project for live omacs depth checks.\n',
            'review.txt': 'before\noriginal\nafter\n',
            'shell-only.txt': 'shell original\n', 'host.txt': 'DISK-SENTINEL\n'}
TRANSIENT = ('child-depth.txt', 'revert-new.txt', 'shell-new.txt', 'small.png', 'large.png',
             'compaction-input.txt')


def prepare(command, work, evidence):
    # The reconciliation checks need an actual tracked file. Only this private
    # scratch checkout is initialized and committed; never the project checkout.
    if not (work / '.git').exists():
        for name, text in BASELINE.items():
            (work / name).write_text(text)
        command(['git', 'init', '-q', str(work)])
        command(['git', '-C', str(work), 'add', '--', *BASELINE])
        command(['git', '-C', str(work), '-c', 'user.name=Live fixture', '-c',
                 'user.email=live@invalid', '-c', 'commit.gpgSign=false', 'commit',
                 '-qm', 'Disposable live fixture baseline'])
    common = ('goal:\n  continuationModes: []\nspelling:\n  autocomplete: auto\n'
              'advisor:\n  enabled: false\n')
    (evidence / 'depth.yml').write_text('compaction:\n  enabled: false\n  keepRecentTokens: 64\n'
                                        + common)
    (evidence / 'depth-auto.yml').write_text(
        'compaction:\n  enabled: true\n  asyncEnabled: false\n  autoContinue: false\n'
        '  modelThresholdsEnabled: false\n  midTurnEnabled: false\n'
        # The system prompt and tool schemas must fit below omp's 80% recovery
        # band, in addition to the incoming turn crossing the trigger.
        '  keepRecentTokens: 64\n  thresholdTokens: 13000\n' + common)


def prediction_environment(evidence):
    # The real local predictor learns from its history database. Use a private
    # agent directory so neither synthetic history nor feedback touches the user.
    agent = evidence / 'predictor'
    agent.mkdir()
    with sqlite3.connect(agent / 'history.db') as history:
        history.execute('CREATE TABLE history (id INTEGER PRIMARY KEY, prompt TEXT NOT NULL UNIQUE, '
                        'created_at INTEGER NOT NULL DEFAULT (unixepoch()), cwd TEXT, session_id TEXT, '
                        'use_count INTEGER NOT NULL DEFAULT 1)')
        history.executemany('INSERT INTO history (prompt) VALUES (?)', [
            (f'The quick brown fox jumps over the lazy dog near the {word}.',)
            for word in ('barn', 'house', 'gate', 'bridge', 'hill', 'river', 'pond', 'tree')
        ])
    return {'PI_CODING_AGENT_DIR': str(agent), 'OMACS_LIVE_LOCAL_PREDICTION': '1'}


def require(value, message):
    if not value:
        raise AssertionError(message)
    return value


def pane(state, kind):
    return next((view for view in state['windows'] if view['kind'] == kind), {})


def image_blocks(value):
    if isinstance(value, dict):
        if value.get('type') == 'image' and value.get('data'):
            yield value
        else:
            for child in value.values():
                yield from image_blocks(child)
    elif isinstance(value, list):
        for child in value:
            yield from image_blocks(child)


def png(width, height, random_pixels=False):
    def chunk(kind, payload):
        return (struct.pack('>I', len(payload)) + kind + payload
                + struct.pack('>I', zlib.crc32(kind + payload)))
    rng = random.Random(1729)
    rows = b''.join(b'\0' + (rng.randbytes(width * 3) if random_pixels else b'\x27\x92\xdf' * width)
                    for _ in range(height))
    return (b'\x89PNG\r\n\x1a\n'
            + chunk(b'IHDR', struct.pack('>IIBBBBB', width, height, 8, 2, 0, 0, 0))
            + chunk(b'IDAT', zlib.compress(rows)) + chunk(b'IEND', b''))


class Depth:
    def __init__(self, live, work, selected):
        self.live = live
        self.work = work
        self.selected = set(selected or SCENARIOS)

    def run(self):
        live = self.live
        results = {}
        for name, description in SCENARIOS.items():
            if name not in self.selected or (name in GRAPHICAL) != live.gui:
                results[name] = ('N/A', 'other selection or frame kind')
                continue
            for path in TRANSIENT:
                (self.work / path).unlink(missing_ok=True)
            for path, content in BASELINE.items():
                (self.work / path).write_text(content)
            live.number = name
            live.server = live.dir / f'server-{name}'
            live.note(start=description)
            try:
                env = None
                if name == 'ghost':
                    env = prediction_environment(live.dir)
                elif name == 'auto-compact':
                    env = {'OMACS_LIVE_DEPTH_CONFIG': str(live.dir.parent / 'depth-auto.yml')}
                live.start(extra_env=env)
                live.keys('C-c', 'j', 'c')
                live.idle('ready', 40)
                detail = getattr(self, name.replace('-', '_'))()
                live.observe('pass')
                status = 'PASS'
            except NotObserved as error:
                status, detail = 'UNOBSERVED', str(error)
                live.observe('unobserved')
            except (AssertionError, OSError, ValueError, TypeError, KeyError, subprocess.SubprocessError) as error:
                status, detail = 'FAIL', str(error)
                live.observe('fail')
            finally:
                live.exit_emacs()
            results[name] = (status, detail or '')
            live.note(status=status, detail=detail)
            print(f'{live.profile:8} {name} {status}: {detail or description}', flush=True)
        cost = live.max_cost_by_session
        live.note(cost_by_session=cost, observed_total=sum(cost.values()))
        return results, cost

    def minibuffer(self, fragment, text=None, keys=('RET',)):
        state = self.live.until(lambda s: fragment in (s['mini'] or {}).get('prompt', '') and s,
                                f'No minibuffer prompt containing {fragment!r}', 12, 'minibuffer')
        if text is not None:
            if state['mini']['text']:
                self.live.keys('C-a', 'C-k')
            if text:
                self.live.text(text)
            self.live.until(lambda s: (s['mini'] or {}).get('text') == text,
                            f'Minibuffer did not receive {text!r}', 6)
        self.live.keys(*keys)

    def response(self, command, after, *, timeout=25, successful=True):
        def saw(_):
            return next((f for f in self.live.incoming('response', after)
                         if f.get('command') == command), None)
        reply = self.live.until(saw, f'No {command} response', timeout)
        if successful:
            require(reply.get('success'), f'omp refused {command}: {reply.get("error")}')
        self.live.note(response=reply.get('command'), success=reply.get('success'), error=reply.get('error'))
        return reply

    def turn(self, text, label='turn'):
        before = len(self.live.wire())
        self.live.prompt(text)
        self.live.settled_after(before, label)
        return before

    def place(self, kind, text):
        self.live.until(lambda s: text in pane(s, kind).get('text', ''),
                        f'{kind} did not show {text!r}')
        self.live.navigate(f"(progn (omacs-live--select '{kind}) (goto-char (point-min)) "
                           f'(search-forward {json.dumps(text)}) (beginning-of-line))')

    def code(self, name):
        path = json.dumps(str(self.work / name))
        # Redisplaying a known visitor must not call find-file-noselect: it
        # offers to discard an unsaved buffer that just changed on disk.
        self.live.navigate("(progn (select-window (seq-find #'omacs-code-window-p (window-list nil 'nomini))) "
                           f'(switch-to-buffer (or (find-buffer-visiting {path}) (find-file-noselect {path}))))')

    def images(self):
        live = self.live
        small, large = png(240, 160), png(460, 460, True)
        for name, data in [('small.png', small), ('large.png', large)]:
            (self.work / name).write_bytes(data)
            live.invoke('omacs-attach-image')
            self.minibuffer('Attach image:', str(self.work / name))
            live.until(lambda s: f'[{name}]' in pane(s, 'composer')['header'], f'Missing {name} chip')
        live.observe('two-image-chips')
        before = len(live.wire())
        live.prompt('Use the read tool on small.png, then reply briefly.')
        prompt = live.until(lambda s: next(iter(live.outgoing('prompt', before)), None),
                            'No prompt with attachments', 15, 'image-prompt')
        require(len(prompt.get('images', ())) == 1 and base64.b64decode(prompt['images'][0]['data']) == small,
                'Prompt did not carry exactly the small PNG inline')
        mention = require(re.search(r'@(?:"([^"]+)"|([^\s]+))', prompt['message']),
                          'Prompt did not include a large-image mention')
        path = Path(mention[1] or mention[2])
        if not path.is_absolute():
            path = self.work / path
        if path.is_file():
            require(path.read_bytes() == large, 'Large image mention did not carry the attached bytes')
            (live.dir / 'large-image-mention.png').write_bytes(large)
        else:
            raise AssertionError(f'Large image mention was unreadable while the prompt ran: {path}')
        live.settled_after(before)
        result = require(next((f for f in live.incoming('tool_execution_end', before)
                               if f.get('toolName') == 'read' and any(image_blocks(f.get('result')))), None),
                         'Real omp did not return an image from read')
        call = {'id': result['toolCallId']}
        # An input image may already be drawn; compare changes when opening
        # the particular read card so that it cannot satisfy the tool check.
        live.card(call)
        count = len(pane(live.snapshot(), 'transcript')['depth']['images'])
        live.keys('TAB')
        live.until(lambda s: len(pane(s, 'transcript')['depth']['images']) > count,
                   'Read tool image did not draw when opening its card', label='read-tool-image')

    def generated_image(self):
        live = self.live
        before = self.turn('Generate one tiny blue square as a native assistant image attachment, not as text, a file or a tool result. If unsupported, say why in one line.')
        messages = [f.get('message') or {} for f in live.incoming('message_end', before)]
        assistants = [m for m in messages if m.get('role') == 'assistant']
        if not any(any(image_blocks(m.get('content'))) for m in assistants):
            text = ' '.join(b.get('text', '') for m in assistants for b in m.get('content', ())
                            if isinstance(b, dict) and b.get('type') == 'text')
            raise NotObserved(f'No assistant image block from the test model: {text[:300]}')
        live.until(lambda s: pane(s, 'transcript')['depth']['images'],
                   'Assistant sent an image but the transcript did not draw it',
                   label='assistant-image')

    def btw(self):
        live = self.live
        question = 'Side probe: name the color obtained by mixing red and blue.'
        live.invoke('omacs-btw')
        before = len(live.wire())
        self.minibuffer('Side question', question)
        self.response('btw', before)
        live.until(lambda s: question in pane(s, 'btw').get('text', '')
                   and live.incoming('btw_delta', before), 'Side question did not stream', 55, 'side-delta')
        state = live.until(lambda s: any(a.get('record', {}).get('answer') for a in live.incoming('btw_record', before)) and s,
                           'No final side answer', 25, 'side-final')
        answer = next(a['record']['answer'] for a in reversed(live.incoming('btw_record', before))
                      if a.get('record', {}).get('answer'))
        require(answer.strip() in pane(state, 'btw')['text'] and question not in pane(state, 'transcript')['text'],
                'Side answer absent from side pane or question leaked into conversation')

    def tree(self):
        live = self.live
        first = 'Reply with only alpha. Do not edit files.'
        second = 'Reply with only beta. Do not edit files.'
        self.turn(first)
        self.turn(second)
        original = live.snapshot()['session']['id']
        live.invoke('omacs-tree')
        live.until(lambda s: second in pane(s, 'tree').get('text', ''), 'Tree omitted the second prompt', label='tree')
        self.place('tree', second)
        before = len(live.wire())
        live.keys('L')
        self.minibuffer('Label (', 'live-label')
        self.response('set_label', before)
        live.until(lambda s: 'live-label' in pane(s, 'tree').get('text', ''), 'Label did not redraw', label='tree-label')
        live.select('composer')
        live.text('existing scratch draft')
        self.place('tree', second)
        before = len(live.wire())
        live.keys('RET')
        self.minibuffer('Summarize the abandoned branch?', 'no')
        self.response('navigate_tree', before)
        live.until(lambda s: s['session']['draft'].startswith(second)
                   and s['session']['draft'].endswith('existing scratch draft'),
                   'Rewind did not prepend returned prompt', 20, 'rewind-draft')
        live.clear()
        revised = 'Reply with only gamma. Do not edit files.'
        self.turn(revised)
        live.invoke('omacs-tree')
        live.until(lambda s: revised in pane(s, 'tree').get('text', ''), 'Revised prompt absent from tree')
        self.place('tree', revised)
        before = len(live.wire())
        live.keys('B')
        self.minibuffer('Branch conversation into', 'yes')
        self.response('branch', before)
        branched = live.until(lambda s: s['session']['id'] != original and s['session']['draft'].startswith(revised) and s,
                              'Branch did not switch identity and return the prompt', 25, 'branched')['session']['id']
        live.invoke('omacs-tree')
        live.until(lambda s: first in pane(s, 'tree').get('text', ''), 'Branched tree omitted first prompt')
        self.place('tree', first)
        before = len(live.wire())
        live.keys('F')
        self.minibuffer('Fork conversation into', 'yes')
        self.response('fork', before)
        live.until(lambda s: s['session']['id'] not in (original, branched), 'Fork did not switch identity', 25, 'forked')
        require((self.work / 'review.txt').read_text() == BASELINE['review.txt'], 'Tree operations changed a project file')

    def agents(self):
        live = self.live
        before = len(live.wire())
        live.prompt('Use task once: child named LiveChild, model openai-codex/gpt-6.1-sol:low, no isolation. '
                    'Child: write child-depth.txt containing child-ok, then run bash sleep 30.')
        started = live.until(lambda s: next((f['payload'] for f in live.incoming('subagent_progress', before)
                                            if f.get('payload', {}).get('progress', {}).get('id')), None),
                             'No live sub-agent progress', 45, 'child-started')
        child = started['progress']['id']
        live.until(lambda s: (self.work / 'child-depth.txt').is_file()
                   and any(c['name'] == 'bash' and c['agent'] == child and c['status'] == 'running'
                           for c in s['session']['calls']),
                   'Child did not write the file and begin harmless sleep', 50, 'child-tool-running')
        live.card({'id': started['parentToolCallId']})
        if child not in pane(live.snapshot(), 'transcript')['text']:
            live.keys('TAB')
        live.until(lambda s: child in pane(s, 'transcript')['text'], 'Task card does not list child',
                   label='task-card-row')
        live.invoke('omacs-agents')
        self.place('agents', child)
        live.keys('RET')
        self.response('get_subagent_messages', before)
        live.until(lambda s: 'child-depth.txt' in pane(s, 'agent').get('text', ''),
                   'Child transcript lacked its own tool call', 12, 'child-transcript')
        self.place('agents', child)
        live.keys('s')
        self.minibuffer('Steer ', 'No additional work is needed.')
        self.response('steer_subagent', before)
        self.place('agents', child)
        live.keys('K')
        self.minibuffer('Cancel sub-agent', 'yes')
        reply = self.response('cancel_subagent', before)
        require(reply.get('data', {}).get('cancelled'), 'Child was already stopped, not cancelled')
        require(not live.outgoing('abort', before), 'Child control aborted the parent')
        live.until(lambda s: any(e['path'].endswith('/child-depth.txt') for e in s['session']['ledger']),
                   'Child edit missing from ledger', label='child-ledger')
        live.select('composer')
        live.keys('C-c', 'j', 'l')
        live.until(lambda s: any('child-depth.txt' in row and child in row
                                 for row in pane(s, 'files').get('text', '').splitlines()),
                   'Changed-files row does not attribute edit to child', label='child-files')

    def open_files(self, content):
        live = self.live
        live.select('composer')
        live.keys('C-c', 'j', 'l')
        return live.until(lambda s: content in pane(s, 'files').get('text', '') and s,
                          f'Changed-files lacks {content}', label='changed-files')

    def review(self):
        live = self.live
        path = self.work / 'review.txt'
        self.turn('Use edit to replace original with changed on line 2 of review.txt.')
        require(path.read_text() == 'before\nchanged\nafter\n', 'Agent did not make the exact small edit')
        self.open_files('review.txt')
        self.place('files', 'review.txt')
        live.keys('=')
        live.until(lambda s: '+changed' in pane(s, 'review').get('text', ''), 'Session diff did not show the change',
                   label='review-diff')
        self.place('review', '@@')
        live.keys('M')
        live.until(lambda s: any(e['path'] == str(path) and e['reviewed'] for e in s['session']['ledger']),
                   'Mark reviewed did not record disk hash', label='reviewed')
        require(path.read_text() == 'before\nchanged\nafter\n', 'Mark reviewed modified the file')
        live.keys('u')
        self.minibuffer('Revert hunk', 'yes')
        live.until(lambda s: path.read_text() == BASELINE['review.txt'], 'Hunk revert did not restore disk',
                   label='reverted-hunk')
        created = self.work / 'revert-new.txt'
        require(not created.exists() and not created.is_symlink(), 'Creation fixture already exists')
        self.turn('Use write to create revert-new.txt with just temporary on one line.')
        require(created.exists(), 'Agent did not create revert-new.txt')

        def created_entry(state):
            if re.search(r'^\s*A\s+revert-new\.txt\b', pane(state, 'files').get('text', ''), re.M):
                return next((e for e in state['session']['ledger']
                             if e['path'] == str(created) and e['state'] == 'created'), None)

        self.open_files('revert-new.txt')
        entry = live.until(created_entry, 'Created review fixture lacks the A row', label='created-file-row')
        original = created.read_bytes()
        live.note(created_file_seen_absent=entry['seen-absent'])
        self.place('files', 'revert-new.txt')
        live.keys('R')
        if entry['seen-absent']:
            self.minibuffer('Delete revert-new.txt (created in this session)?', 'yes')
            live.until(lambda s: not created.exists(), 'Revert file did not remove the creation',
                       label='reverted-file')
            outcome = 'seen-absent=true: deletion confirmed'
        else:
            live.until(lambda s: 'Omacs did not see this path before the agent wrote it' in (s['message'] or '')
                       and not s['mini'], 'Revert file did not explain why deletion was refused',
                       label='revert-file-refused')
            require(created.is_file() and created.read_bytes() == original,
                    'Refused revert changed the creation')
            outcome = 'seen-absent=false: deletion refused and bytes preserved'
        self.code('review.txt')
        live.keys('M->')
        live.text('LOCAL-CONFLICT')
        self.turn('Use edit to replace original with disk-changed on line 2 of review.txt.')
        live.until(lambda s: any(e['path'] == str(path) and e['conflict'] for e in s['session']['ledger']),
                   'Live edit did not flag the unsaved conflict', label='conflict')
        self.code('review.txt')
        live.invoke('omacs-resolve-conflict')
        state = live.until(lambda s: any('(on disk)' in w['buffer'] for w in s['windows']) and s,
                           'Conflict Ediff did not open the disk side', label='conflict-ediff')
        require(any(w['file'] == str(path) and w['modified'] and 'LOCAL-CONFLICT' in w['text']
                    for w in state['windows'])
                and any('(on disk)' in w['buffer'] and 'disk-changed' in w['text'] and 'LOCAL-CONFLICT' not in w['text']
                        for w in state['windows']), 'Conflict Ediff does not show the separate unsaved and disk sides')
        return outcome

    def shell(self):
        live = self.live
        self.turn('Use edit to replace original with agent-changed on line 2 of review.txt.')
        self.open_files('review.txt')
        live.keys('q')
        before = self.turn(
            "Use only bash with this exact command, then stop: "
            "printf 'shell later\\n' >> review.txt; "
            "printf 'shell only\\n' > shell-only.txt; "
            "printf 'new shell file\\n' > shell-new.txt")
        require(any(f.get('toolName') == 'bash' and not f.get('isError')
                    for f in live.incoming('tool_execution_end', before)),
                'Agent did not run a successful bash tool')
        self.open_files('shell-only.txt')
        live.until(lambda s: 'shell-new.txt' in pane(s, 'files').get('text', ''),
                   'Changed-files lacks new untracked shell file', label='untracked-shell-file')
        rows = pane(live.snapshot(), 'files')['text'].splitlines()
        require(all(any(re.match(rf'^\s*\?\s+{re.escape(name)}\b', row) for row in rows)
                    for name in ('shell-only.txt', 'shell-new.txt'))
                and any('review.txt' in row and 'edited since' in row for row in rows),
                'Changes outside tool results lacked ? or edited since in the ledger')
        require((self.work / 'shell-only.txt').read_text() == 'shell only\n'
                and (self.work / 'shell-new.txt').read_text() == 'new shell file\n'
                and (self.work / 'review.txt').read_text().endswith('shell later\n'), 'Shell outcomes differ on disk')

    def compact(self):
        live = self.live
        for word in ('archive-first', 'archive-second', 'archive-third'):
            self.turn(f'Reply only {word}. No tools.')
        live.invoke('omacs-compact')
        before = len(live.wire())
        self.minibuffer('Compaction instructions', 'Keep the three archive markers.')
        manual = self.response('compact', before, timeout=65)
        require(manual.get('data', {}).get('summary'), 'Successful compact response lacked a summary')
        # The live transcript retains its original turns. Resume from the
        # same journal to see the compacted view described in design §5.3.
        live.select('composer')
        live.invoke('omacs-rename-session')
        self.minibuffer('Name this omp session', live.title)
        live.until(lambda s: s['session']['name'] == live.title, 'Compacted session was not named')
        saved = live.snapshot()['session']
        journal = require(saved['file'], 'Compaction did not persist a journal')
        live.exit_emacs()
        live.start()
        live.navigate(f'(setq omacs-sessions-directory {json.dumps(str(live.dir))})')
        live.resume_named(live.title, 'compacted-session-picker')
        require(live.snapshot()['session']['file'] == journal, 'Did not resume the compacted journal')
        live.until(lambda s: 'Compaction summary' in pane(s, 'transcript').get('text', ''),
                   'Resumed compacted journal did not draw a summary card', 30, 'compaction-summary')
        require('Reply only archive-first. No tools.' not in pane(live.snapshot(), 'transcript')['text'],
                'The first turn is still visible before requesting archived history')
        live.find('Compaction summary')
        live.keys('TAB')
        live.until(lambda s: '[Load full history]' in pane(s, 'transcript').get('text', ''),
                   'Compaction did not offer full archived history', 25, 'compacted')
        live.find('[Load full history]')
        before = len(live.wire())
        live.keys('RET')
        self.response('get_entries', before)
        live.until(lambda s: 'Reply only archive-first. No tools.' in pane(s, 'transcript')['text'],
                   'Loading history did not restore the first archived turn', label='full-history')

    def export(self):
        live = self.live
        marker = 'live-html-export'
        self.turn(f'Reply only {marker}. No tools.')
        path = live.dir / 'conversation.html'
        live.select('composer')
        live.invoke('omacs-export')
        before = len(live.wire())
        self.minibuffer('HTML export path', str(path))
        self.response('export_html', before)
        require(path.is_file(), 'omp did not write the exported HTML')
        embedded = require(re.search(r'<script id="session-data" type="application/json">\s*([^<]+)</script>',
                                     path.read_text()), 'Export lacks an embedded session')
        session = json.loads(base64.b64decode(embedded[1].strip()))
        require(any(entry.get('message', {}).get('role') == 'user'
                    and marker in json.dumps(entry['message']) for entry in session['entries']),
                'Export omitted the conversation')
        live.until(lambda s: '[Open HTML in browser]' in pane(s, 'transcript').get('text', ''),
                   'Export did not offer to open its HTML')
        live.observe('entry-exported')

    def auto_compact(self):
        live = self.live
        self.turn('Reply only north. No tools.')
        self.turn('Reply only south. No tools.')
        fixture = self.work / 'compaction-input.txt'
        rng = random.Random(149)
        fixture.write_text(''.join(f'{i:03d} ' + ''.join(f'{rng.randrange(65536):04x} ' for _ in range(20))
                                   + '\n' for i in range(72)))
        trigger = len(live.wire())
        live.prompt(f'Use read once on {fixture.name}. Then reply in one sentence.')
        try:
            end = live.until(lambda s: next((f for f in live.incoming('auto_compaction_end', trigger)
                                            if f.get('result') and not f.get('aborted')), None),
                             'No successful automatic compaction event', 80, 'auto-compaction')
        except AssertionError as error:
            starts = live.incoming('auto_compaction_start', trigger)
            ends = [{k: f.get(k) for k in ('action', 'errorMessage', 'aborted', 'skipped')}
                    for f in live.incoming('auto_compaction_end', trigger)]
            notices = [f.get('message') for f in live.incoming('notice', trigger)
                       if f.get('source') == 'compaction']
            raise NotObserved(f'{error}; starts={starts}, ends={ends}, notices={notices}') from error
        return f"omp reported {end['result'].get('tokensBefore')} pre-compaction tokens"

    def modes(self):
        live = self.live
        unsupported = []
        for mode in ('steering_mode', 'follow_up_mode', 'interrupt_mode', 'auto_retry', 'auto_compaction',
                     'fast_mode', 'slow_mode'):
            before = len(live.wire())
            live.invoke('omacs-toggle-' + mode.replace('_', '-'))
            if mode == 'auto_retry':
                event = live.until(lambda s: ('Automatic retry' in (s['mini'] or {}).get('prompt', '')
                                              or live.outgoing('set_auto_retry', before)) and s,
                                   'Retry did not toggle or offer a choice')
                if event['mini']:
                    self.minibuffer('Automatic retry', 'Disable')
            if mode == 'slow_mode':
                state = live.until(lambda s: (live.outgoing('set_slow_mode', before)
                                             or 'Slow mode is unavailable' in (s.get('message') or '')) and s,
                                   'Slow mode neither sent nor explained its refusal')
                if not live.outgoing('set_slow_mode', before):
                    unsupported.append(state['message'])
                    continue
            command = 'set_' + mode
            reply = self.response(command, before, successful=False)
            request = require(next(iter(live.outgoing(command, before)), None), f'No {command} request')
            require(isinstance(request.get('mode', request.get('enabled')), (str, bool)),
                    f'{command} lacked a toggle value')
            if not reply.get('success'):
                if 'unavailable for the current model' in (reply.get('error') or ''):
                    unsupported.append(reply['error'])
                else:
                    raise AssertionError(f'{command} was refused: {reply.get("error")}')
            live.observe(mode)
        if unsupported:
            raise NotObserved('Other mode toggles passed; ' + '; '.join(unsupported))

    def interrupt(self):
        live = self.live
        live.sleep_call()
        before = len(live.wire())
        live.select('composer')
        message = 'Reply only replacement. Do not run tools.'
        live.text(message)
        live.invoke('omacs-interrupt-and-send')
        self.response('abort_and_prompt', before)
        live.settled_after(before, 'replacement-settled')
        requests = live.outgoing('abort_and_prompt', before)
        require(len(requests) == 1 and requests[0].get('message') == message
                and not live.outgoing('prompt', before), 'Replacement sent zero or multiple times')
        require(any((end.get('message') or {}).get('stopReason') == 'aborted'
                    for end in live.incoming('message_end', before)), 'Original run did not end as aborted')
        require(pane(live.snapshot(), 'transcript')['text'].count(message) == 1,
                'Replacement is not present exactly once in the transcript')

    def ask(self):
        live = self.live
        before = len(live.wire())
        live.prompt('/omacs-live-ask')
        live.until(lambda s: 'Which test color?' in pane(s, 'transcript').get('text', ''),
                   'Extension ask did not show a request card', label='ask-card')
        requests = [f for f in live.incoming('extension_ui_request', before) if f.get('method') == 'ask']
        require(len(requests) == 1, 'Expected one batched extension ask')
        # No key: the prompt was sent from the composer, so the form takes the cursor itself.
        live.until(lambda s: 'Which test tag?' in pane(s, 'form').get('text', '')
                   and pane(s, 'form').get('selected'),
                   'Ask form did not open by itself with the cursor, or omitted a question', label='ask-form')
        live.navigate('(omacs-live--ask-point \"color\" \"Blue\")')
        live.keys('RET')
        live.navigate('(omacs-live--ask-point \"tag\" \"Other\")')
        live.keys('RET')
        live.navigate('(omacs-live--ask-point \"tag\" nil)')
        live.text('unique-custom')
        live.keys('C-c', 'C-c')
        result = live.until(lambda s: next((f for f in live.outgoing('extension_ui_response', before)
                                           if f.get('id') == requests[0]['id']), None),
                            'Form did not send an extension reply', label='ask-replied')
        require(result.get('answers') == [{'id': 'color', 'selectedOptions': ['Blue']},
                                          {'id': 'tag', 'selectedOptions': [], 'customInput': 'unique-custom'}],
                f'Incorrect combined answers: {result.get("answers")}')
        live.until(lambda s: not pane(s, 'form'), 'Ask dialog stayed open after its answers were sent',
                   label='ask-closed')

    def host(self):
        live = self.live
        self.code('host.txt')
        live.keys('M->')
        live.text('UNSAVED-HOST-SENTINEL')
        live.navigate('(omacs-live--enable-diagnostic)')
        live.until(lambda s: any('Synthetic live-check diagnostic' in w['depth']['diagnostics']
                                 for w in s['windows'] if w['file'] == str(self.work / 'host.txt')),
                   'Scratch Flymake diagnostic did not appear', label='host-diagnostic')
        live.invoke('omacs-add-buffer')
        self.minibuffer('Add a link to this buffer', 'yes')
        draft = live.until(lambda s: s['session']['draft'] if 'emacs://' in s['session']['draft'] else None,
                           'Buffer sharing did not add an Emacs URL', label='host-link')
        url = require(re.search(r'emacs://\S+', draft), 'Draft has no URI')[0]
        live.select('composer')
        live.keys('M->', 'C-j')
        live.text('Call emacs_buffers, emacs_selection and emacs_diagnostics, then use read to open the Emacs URL above. No other work.')
        before = len(live.wire())
        live.keys('RET')
        live.settled_after(before, 'host-settled')
        expected = {'emacs_buffers': 'host.txt', 'emacs_selection': 'UNSAVED-HOST-SENTINEL',
                    'emacs_diagnostics': 'Synthetic live-check diagnostic'}

        def host_results(_):
            calls = {f['toolName']: f['id'] for f in live.incoming('host_tool_call', before)}
            results = {f['id']: f for f in live.outgoing('host_tool_result', before)}
            if all(calls.get(name) in results for name in expected):
                return {name: results[calls[name]] for name in expected}
            return None

        results = live.until(host_results, 'Some host-tool calls did not return a result', 12,
                             'host-tool-results')
        for tool, marker in expected.items():
            result = results[tool]
            require(not result.get('isError') and marker in json.dumps(result),
                    f'{tool} did not return the expected scratch value: {result}')
        uri = live.until(lambda s: next((f for f in live.incoming('host_uri_request', before)
                                        if f.get('url') == url), None),
                         f'omp did not read shared URL {url!r}', label='host-uri-request')
        result = live.until(lambda s: next((f for f in live.outgoing('host_uri_result', before)
                                           if f['id'] == uri['id']), None),
                            'Emacs never answered the URI request')
        require(result.get('content') == 'DISK-SENTINEL\nUNSAVED-HOST-SENTINEL'
                and (self.work / 'host.txt').read_text() == BASELINE['host.txt'],
                'URI did not deliver exact unsaved buffer contents without modifying disk')

    def goal(self):
        live = self.live
        for op, status in [('Create', 'active'), ('Pause', 'paused'), ('Drop', 'dropped')]:
            before = len(live.wire())
            live.invoke('omacs-goal')
            self.minibuffer('Goal: ', op)
            if op == 'Create':
                self.minibuffer('Goal objective', 'Record a harmless live check.')
                self.minibuffer('Goal token budget', '100')
            self.response('goal', before)
            live.until(lambda s: any((f.get('goal') or {}).get('status') == status
                                     or (status == 'dropped' and not f.get('goal'))
                                     for f in live.incoming('goal_updated', before))
                       and ((f'Goal {status}' in pane(s, 'transcript')['header']) if status != 'dropped'
                            else 'Goal ' not in pane(s, 'transcript')['header']),
                       f'Goal {status} not reflected in event and header', label=f'goal-{status}')
            require(not live.incoming('agent_start', before), 'Goal unexpectedly started a model continuation')

    def todo(self):
        live = self.live
        live.invoke('omacs-todos')
        live.until(lambda s: 'No todos' in pane(s, 'todos').get('text', ''), 'Todo pane missing')
        before = len(live.wire())
        live.keys('A')
        self.minibuffer('Phase name', 'Live phase')
        self.response('set_todos', before)
        live.until(lambda s: 'Live phase' in pane(s, 'todos').get('text', ''), 'Phase did not draw')
        self.place('todos', 'Live phase')
        before = len(live.wire())
        live.keys('a')
        self.minibuffer('Task: ', 'Live task')
        self.response('set_todos', before)
        live.until(lambda s: '[pending] Live task' in pane(s, 'todos').get('text', ''), 'New task did not draw')
        self.place('todos', 'Live task')
        before = len(live.wire())
        live.keys('RET')
        self.minibuffer('Task state', 'Done')
        self.response('set_todos', before)
        live.until(lambda s: '[done] Live task' in pane(s, 'todos').get('text', ''), 'Edited task did not redraw',
                   label='todo-done')

    def ghost(self):
        live = self.live
        live.navigate('(setq omacs-composer-predict-word t)')
        prefix = 'The quick brown fox jumps over the lazy do'
        before = len(live.wire())
        live.text(prefix)
        reply = self.response('predict_word', before, timeout=50, successful=False)
        suggestion = (reply.get('data') or {}).get('suffix')
        if not suggestion:
            raise NotObserved(f'omp prediction returned no suffix: {reply.get("error") or reply.get("data")}')
        live.until(lambda s: pane(s, 'composer')['depth']['ghost'] == suggestion
                   and s['session']['draft'] == prefix, 'Suffix did not render without changing the draft',
                   label='ghost-visible')
        live.keys('M-<right>' if live.gui else 'M-Right')
        live.until(lambda s: s['session']['draft'] == prefix + suggestion, 'Accept did not insert ghost suffix',
                   label='ghost-accepted')
        self.response('predict_word_feedback', before)
        require(any(f.get('accepted') is True for f in live.outgoing('predict_word_feedback', before)),
                'Feedback did not report acceptance')

    def login(self):
        live = self.live
        before = len(live.wire())
        live.invoke('omacs-login')
        data = self.response('get_login_providers', before).get('data', {})
        available = {p['id'] for p in data.get('providers', ()) if p.get('available')}
        provider = next((p for p in ('openai-codex-device', 'openai-codex') if p in available), None)
        if not provider:
            raise NotObserved('omp listed no eligible OpenAI browser OAuth provider')
        self.minibuffer('Log in to provider', provider)
        frame = live.until(lambda s: next((f for f in live.incoming('extension_ui_request', before)
                                          if f.get('method') == 'open_url'), None)
                           or next((f for f in live.incoming('response', before)
                                    if f.get('command') == 'login'), None),
                           'No OAuth URL or login response', 30)
        if frame.get('type') == 'response':
            require(not frame.get('success'), 'Login unexpectedly completed without user input')
            raise NotObserved(f'{provider} did not reach a browser URL: {frame.get("error")}')
        url = frame.get('launchUrl') or frame.get('url')
        require(url and url.startswith('https://'), 'OAuth did not provide an HTTPS URL')
        live.until(lambda s: '[Open URL]' in pane(s, 'transcript').get('text', '')
                   and any(r['frame'].get('browserSuppressed') == url for r in live.wire()[before:]),
                   'URL was not shown and intercepted', label='oauth-url-suppressed')
        # Device and callback login RPC have no cancel command. Stop this
        # dedicated omp process without responding to any UI input.
        pid = live.snapshot()['session']['pid']
        live.note(signal='SIGTERM', purpose='Cancel OAuth without input or a browser', pid=pid)
        os.kill(pid, signal.SIGTERM)
        live.until(lambda s: s['session']['activity'] == 'stopped', 'OAuth process did not stop', 10,
                   'oauth-cancelled')
        require(not any(r['frame'].get('type') == 'logout' for r in live.wire()[before:]), 'Unexpected logout')


class NotObserved(Exception):
    """An external service did not produce the phenomenon being sought."""
