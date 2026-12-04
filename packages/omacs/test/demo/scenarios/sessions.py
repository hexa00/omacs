# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Name, stop, and reopen a Trail Notes conversation from its journal."""

import json

from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait

MODEL = {"provider": "openai-codex", "id": "gpt-5.4", "name": "GPT-5.4",
         "contextWindow": 500000, "maxTokens": 128000, "reasoning": True}
FILE = "trailnotes/titles.py"
SOURCE = '''"""Title formatting for Trail Notes."""


def normalize_title(title: str) -> str:
    """Trim and collapse whitespace."""
    return " ".join(title.split())
'''
PROMPT = "How does normalize_title handle tabs?"
ANSWER = "Tabs and runs of spaces become a single space. Leading and trailing whitespace disappears."
NAME = "Title whitespace"
SESSION_ID = "01a10000-b412-7da1-871a-7de4182f9a01"
STAMP = "2026-12-01T15:00:00.000Z"


def journal(path, project, identity, title, entries):
    path.parent.mkdir(parents=True, exist_ok=True)
    title_slot = json.dumps({"type": "title", "v": 1, "title": title})
    header = {"type": "session", "version": 3, "id": identity, "cwd": str(project),
              "timestamp": STAMP}
    path.write_text(f"{title_slot:255}\n" + "".join(json.dumps(r) + "\n" for r in [header, *entries]),
                    encoding="utf-8")


def setup(workspace):
    workspace.write(FILE, SOURCE)
    workspace.commit("Normalize whitespace in trail note titles")
    store = workspace.home / ".omp/agent/sessions/-src-trail-notes"
    path = store / "title-whitespace.jsonl"
    initial = {"sessionId": SESSION_ID, "sessionFile": str(path)}
    script = Script(model=MODEL, thinking="medium", state=initial)
    script.prompt(PROMPT)
    snippet = "\n".join(f"{i}:{line}" for i, line in enumerate(SOURCE.splitlines(), 1))
    script.start_assistant(delay=0.6)
    script.tool("read", "read-title", {"path": FILE}, f"[{FILE}#72A1]\n{snippet}",
                details={"totalLines": 6, "rowPrefixes": True}, delay=0.9)
    script.start_assistant(delay=0.6)
    script.text(ANSWER, chars_per_second=34)
    script.finish()

    entries = []
    for number, message in enumerate(script.messages, 1):
        entries.append({"type": "message", "id": f"entry-{number}",
                        "parentId": entries[-1]["id"] if entries else None,
                        "timestamp": STAMP, "message": message})
    journal(path, workspace.project, SESSION_ID, NAME, entries)
    journal(store / "note-layout.jsonl", workspace.project,
            "01a10000-b412-7da1-871a-7de4182f9a02", "Note layout", [])
    resume = Script(model=MODEL, thinking="medium",
                    state=initial | {"sessionName": NAME, "messageCount": len(entries)})
    resume.reply("get_entries", "saved-entries", {"entries": entries, "leafId": entries[-1]["id"]})
    workspace.env["OMACS_DEMO_RESUME_REPLAY"] = str(resume.write(workspace.root / "reopened.jsonl"))

    # This clip starts a fresh RPC replay on --resume. Mark the fixture's
    # journals free and select its preloaded history on that launch only.
    wrapper = workspace.root / "bin" / "omp"
    wrapper.write_text('''#!/bin/sh
set -eu
if [ "${1:-}" = session ] && [ "${2:-}" = lease ]; then
    printf '%s\\n' '{"held":[],"unknown":[]}'
    exit 0
fi
for arg do
    if [ "$arg" = --resume ]; then
        export OMACS_FAKE_FIXTURE="$OMACS_DEMO_RESUME_REPLAY"
        break
    fi
done
exec stdbuf -oL "$OMACS_DEMO_TEST_DIR/fake-omp" "$@"
''', encoding="utf-8")
    return script


CHECK_PREFIX = '''(progn
  (require 'omacs)
  (dolist (pair '(("C-c j n" . omacs-new-session) ("C-c j r" . omacs-resume)
                  ("C-c j x" . omacs-kill-session) ("C-c j h" . omacs-tree)))
    (unless (eq (key-binding (kbd (car pair))) (cdr pair))
      (error "Wrong session command for %S in %S" pair major-mode))))'''
CHECK_MENU = '''(dolist (pair '(("S" . omacs-menu--suffix-omacs-rename-session)
                               ("W" . omacs-menu--suffix-omacs-rewind)
                               ("B" . omacs-menu--suffix-omacs-branch)
                               ("K" . omacs-menu--suffix-omacs-fork)
                               ("J" . omacs-menu--suffix-omacs-label)
                               ("X" . omacs-menu--suffix-omacs-export)))
  (unless (eq (key-binding (kbd (car pair))) (cdr pair))
    (error "Wrong menu command for %S: %S" pair (key-binding (kbd (car pair))))))'''
CHECK_EMBARK = '''(with-current-buffer (window-buffer (active-minibuffer-window))
  (require 'embark)
  (let* ((metadata (completion-metadata (minibuffer-contents-no-properties)
                                        minibuffer-completion-table
                                        minibuffer-completion-predicate))
         (map (symbol-value (alist-get (completion-metadata-get metadata 'category)
                                       embark-keymap-alist))))
    (dolist (pair '(("o" . +omacs-embark-show-session) ("r" . +omacs-embark-rename-session)
                    ("s" . +omacs-embark-stop-session) ("w" . +omacs-embark-copy-session-file)))
      (unless (eq (keymap-lookup map (car pair)) (cdr pair))
        (error "Wrong Embark command for %S" pair)))))'''
IDLE = "(omacs-session-idle-p (omacs-session-for-buffer))"
COMPOSER = "(eq major-mode 'omacs-composer-mode)"
PICKER = '(and (active-minibuffer-window) (string-prefix-p "Resume omp session:" (minibuffer-prompt)))'
REPLY_STREAMING = f'''(let* ((session (omacs-session-for-buffer))
                            (pane (and session (omacs-session-transcript-buffer session))))
                       (and pane (get-buffer-window pane)
                            (eq (omacs-session-activity session) 'working)
                            (with-current-buffer pane
                              (and (string-search "Tabs and runs of spaces" (buffer-string))
                                   (not (string-search {json.dumps(ANSWER)} (buffer-string)))))))'''
REPLY_VISIBLE = f'''(let* ((session (omacs-session-for-buffer))
                          (pane (and session (omacs-session-transcript-buffer session))))
                     (and pane (get-buffer-window pane) {IDLE}
                          (with-current-buffer pane
                            (string-search {json.dumps(ANSWER)} (buffer-string)))))'''


SCENARIO = Scenario(
    project="trail-notes", entry=FILE, setup=setup,
    steps=(
        evaluate(CHECK_PREFIX),
        pause(1.5, "Start from a project file"),
        keys("C-c j n", "Start a new conversation"),
        wait(IDLE),
        pause(1.3),
        keys("C-c j c", "Focus the composer"),
        wait(COMPOSER),
        type_text(PROMPT, "Ask about the title formatter", interval=0.079),
        keys("RET", "Send the prompt"),
        wait(REPLY_STREAMING),
        wait(REPLY_VISIBLE),
        pause(2.55),
        keys("C-c j .", "Open the session menu"),
        wait("(eq (key-binding (kbd \"S\")) 'omacs-menu--suffix-omacs-rename-session)"),
        evaluate(CHECK_MENU),
        pause(1.65),
        keys("S", "Rename this session"),
        wait('(and (active-minibuffer-window) (string-prefix-p "Name this omp session:" (minibuffer-prompt)))'),
        keys("C-a C-k", "Replace the prompt-based name"),
        type_text(NAME, "Enter the session name", interval=0.075),
        keys("RET", "Save the name"),
        wait(f'(equal (omacs-session-name omacs-buffer-session) "{NAME}")'),
        keys("C-c j r", "See live and saved sessions"),
        wait(PICKER),
        evaluate(CHECK_EMBARK),
        pause(2.6),
        keys("RET", "Return to the live conversation"),
        wait(f"(and (not (active-minibuffer-window)) {COMPOSER})"),
        type_text("What about blank titles?", "Leave an unsent draft", interval=0.054),
        keys("C-c j x", "Stop omp and keep its journal"),
        wait("(and omacs-buffer-session (eq (omacs-session-activity omacs-buffer-session) 'stopped))"),
        wait('(equal (omacs-composer-text omacs-buffer-session) "What about blank titles?")'),
        pause(2.1),
        keys("C-c <right>", "Return to the project file"),
        wait(f'(and buffer-file-name (string-suffix-p "/{FILE}" buffer-file-name))'),
        keys("C-u C-c j r", "Find saved sessions across projects"),
        wait(PICKER),
        type_text(NAME, "Narrow to the saved session", interval=0.075),
        pause(1.0),
        keys("RET", "Resume the saved conversation"),
        wait(REPLY_VISIBLE),
        pause(3.8),
    ),
)
