# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Rewind a prompt and make branch and fork journals from its history."""

import json

from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait

MODEL = {"provider": "openai-codex", "id": "gpt-5.4", "name": "GPT-5.4",
         "contextWindow": 500000, "maxTokens": 128000, "reasoning": True}
FILE = "trailnotes/titles.py"
FIRST = "How do we clean up a note title?"
SECOND = "Should we change capitalization?"
SUMMARY = "We considered title case and kept the author's capitalization."
LABEL = "Title case"
NAMES = ("Formatting notes", "Title case branch", "Formatting fork")
IDS = tuple(f"01a10000-b412-7da1-871a-7de4182f9a0{i}" for i in (1, 2, 3))
STAMP = "2026-12-01T15:00:00.000Z"


def message(identity, parent, role, content):
    data = {"role": role, "content": content}
    if role == "assistant":
        data.update(content=[{"type": "text", "text": content}], model=MODEL["id"],
                    provider=MODEL["provider"], stopReason="stop")
    return {"type": "message", "id": identity, "parentId": parent,
            "timestamp": STAMP, "message": data}


def setup(workspace):
    workspace.write(FILE, '''"""Title formatting for Trail Notes."""


def normalize_title(title: str) -> str:
    """Trim and collapse whitespace."""
    return " ".join(title.split())
''')
    workspace.commit("Add title formatting for trail notes")
    store = workspace.home / ".omp/agent/sessions/-src-trail-notes"
    store.mkdir(parents=True)
    paths = [store / (name.lower().replace(" ", "-") + ".jsonl") for name in NAMES]
    entries = [
        message("u1", None, "user", FIRST),
        message("a1", "u1", "assistant", "Trim the ends and collapse whitespace to single spaces."),
        message("u2", "a1", "user", SECOND),
        message("a2", "u2", "assistant", "Keep the author's capitalization, especially for place names."),
    ]
    summary = {"type": "branch_summary", "id": "summary", "parentId": "a1", "fromId": "a2",
               "timestamp": STAMP, "summary": SUMMARY}

    def state(index, count):
        return {"sessionId": IDS[index], "sessionFile": str(paths[index]), "sessionName": NAMES[index],
                "model": MODEL, "thinkingLevel": "medium", "isStreaming": False,
                "isSettled": True, "messageCount": count}

    def snapshot(script, name, records, leaf):
        script.reply("get_entries", name, {"entries": records, "leafId": leaf})

    for index, records in enumerate(([*entries, summary], entries[:2], entries[:1])):
        title = json.dumps({"type": "title", "v": 1, "title": NAMES[index]})
        header = {"type": "session", "version": 3, "id": IDS[index],
                  "cwd": str(workspace.project), "timestamp": STAMP}
        paths[index].write_text(f"{title:255}\n" + "".join(json.dumps(r) + "\n" for r in [header, *records]),
                                encoding="utf-8")

    script = Script(model=MODEL, thinking="medium", state=state(0, 4))
    snapshot(script, "original", entries, "a2")
    script.request("navigate_tree", "rewind", entryId="u2", summarize=True)
    script.reply("navigate_tree", "rewind", {"cancelled": False, "editorText": SECOND})
    snapshot(script, "rewound", [*entries, summary], "summary")
    script.reply("get_state", "after-rewind", state(0, 3))
    script.request("branch", "branch", entryId="u2")
    script.reply("branch", "branch", {"cancelled": False, "text": SECOND})
    script.reply("get_state", "after-branch", state(1, 2))
    snapshot(script, "branched", entries[:2], "a1")
    script.request("fork", "fork", entryId="u1")
    script.reply("fork", "fork", {"cancelled": False})
    script.reply("get_state", "after-fork", state(2, 1))
    snapshot(script, "forked", entries[:1], "u1")

    (workspace.root / "bin" / "omp").write_text('''#!/bin/sh
set -eu
if [ "${1:-}" = session ] && [ "${2:-}" = lease ]; then
    printf '%s\\n' '{"held":[],"unknown":[]}'
    exit 0
fi
exec "$OMACS_DEMO_TEST_DIR/fake-omp" "$@"
''', encoding="utf-8")
    return script


CHECK_TREE = '''(progn
  (dolist (pair '(("RET" . omacs-rewind) ("B" . omacs-branch) ("F" . omacs-fork)
                  ("L" . omacs-label) ("g" . omacs-sessions--tree-refresh-command)
                  ("q" . +popup/quit-window)))
    (unless (eq (key-binding (kbd (car pair))) (cdr pair))
      (error "Wrong tree binding for %S: %S" pair (key-binding (kbd (car pair))))))
  (unless (eq (key-binding (kbd "q") nil t) 'quit-window)
    (error "The tree no longer inherits quit-window"))
  (unless (eq (key-binding (kbd "C-c l")) 'omacs-command-map)
    (error "Wrong tree command map: %S" (key-binding (kbd "C-c l")))))'''
TREE = "(eq major-mode 'omacs-tree-mode)"
TREE_READY = f"(and {TREE} (not omacs-sessions--tree-request))"
COMPOSER = "(eq major-mode 'omacs-composer-mode)"
PICKER = '(and (active-minibuffer-window) (string-prefix-p "Resume omp session:" (minibuffer-prompt)))'


def tree_contains(text):
    return f"(and {TREE_READY} (string-search {json.dumps(text)} (buffer-string)))"


def row(identity):
    return f'(equal (get-text-property (line-beginning-position) \'omacs-tree-entry-id) "{identity}")'


def transition(index, draft, transcript_includes, transcript_omits):
    return f'''(and {TREE_READY}
      (let* ((session omacs-buffer-session) (pane (omacs-session-transcript-buffer session)))
        (and (omacs-session-idle-p session) (equal (omacs-session-id session) "{IDS[index]}")
             (equal (omacs-composer-text session) {json.dumps(draft)})
             (with-current-buffer pane
               (and (string-search {json.dumps(transcript_includes)} (buffer-string))
                    (not (string-search {json.dumps(transcript_omits)} (buffer-string))))))))'''


SCENARIO = Scenario(
    project="trail-notes", entry=FILE, setup=setup,
    steps=(
        evaluate('''(progn
          (require 'omacs)
          (omacs-sessions-reopen (omacs-project-root)
            (expand-file-name "~/.omp/agent/sessions/-src-trail-notes/formatting-notes.jsonl")))'''),
        pause(1.2, "Start from a project file"),
        keys("C-c j c", "Open the conversation"),
        wait(f'''(and {COMPOSER} (omacs-session-idle-p omacs-buffer-session)
                       (with-current-buffer (omacs-session-transcript-buffer omacs-buffer-session)
                         (string-search {json.dumps(SECOND)} (buffer-string))))'''),
        pause(2.0),
        keys("C-c j h", "Open the session tree"),
        wait(tree_contains("Current leaf")),
        evaluate(CHECK_TREE),
        pause(1.25),
        keys("M-< C-n", "Select the second prompt"),
        wait(row("u2")),
        keys("L", "Label this entry"),
        wait('(and (active-minibuffer-window) (string-prefix-p "Label (" (minibuffer-prompt)))'),
        type_text(LABEL, "Name the point to return to", interval=0.062),
        keys("RET", "Save the label"),
        wait(tree_contains(f"[{LABEL}]")),
        pause(1.9),
        keys("RET", "Rewind before this prompt"),
        wait('(and (active-minibuffer-window) (string-search "Summarize the abandoned branch?" (minibuffer-prompt)))'),
        keys("y", "Keep a summary of the abandoned path"),
        wait(transition(0, SECOND, "Branch summary", SECOND)),
        pause(2.6),
        keys("C-c j c", "Focus the returned prompt"),
        wait(COMPOSER),
        keys("C-a C-k", "Clear the draft before branching"),
        wait('(string-empty-p (omacs-composer-text omacs-buffer-session))'),
        keys("C-c j h", "Return to the labelled entry"),
        wait(tree_contains(f"[{LABEL}]")),
        wait(row("u2")),
        keys("B", "Branch before the labelled prompt"),
        wait('(and (active-minibuffer-window) (string-prefix-p "Branch conversation" (minibuffer-prompt)))'),
        keys("y", "Continue in a new journal"),
        wait(transition(1, SECOND, FIRST, "Branch summary")),
        pause(2.75),
        keys("M-<", "Select the first prompt"),
        wait(row("u1")),
        keys("F", "Fork through the selected prompt"),
        wait('(and (active-minibuffer-window) (string-prefix-p "Fork conversation" (minibuffer-prompt)))'),
        keys("y", "Keep that prompt in the fork"),
        wait(transition(2, SECOND, FIRST, "Trim the ends")),
        wait(tree_contains("Current leaf")),
        pause(2.1),
        keys("C-c j r", "Find the fork and its saved journals"),
        wait(PICKER),
        pause(3.35),
    ),
)
