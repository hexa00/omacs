# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Follow a pair of edits, inspect Changed Files, and open a row in Magit."""

import json
from pathlib import Path
import runpy

from scenario import Scenario, Script, keys, pause, type_text, wait

MODEL = runpy.run_path(str(Path(__file__).with_name("conversation.py")))["MODEL"]
PROMPT = "Use two spaces to indent exported notes. Update the README too."
EXPORT = "trailnotes/export.py"
OLD = "INDENT = 4"
NEW = "INDENT = 2"
SOURCE = rf'''"""Export trail notes as an indented list."""

{OLD}


def format_note(title: str, body: str) -> str:
    """Format a note for the trail log."""
    lines = body.splitlines()
    prefix = " " * INDENT
    details = "\n".join(prefix + line for line in lines)
    return f"- {{title}}\n{{details}}\n"
'''
README = "# Trail Notes\n\nA pocket log for day hikes and longer trips.\n\nExported note details use four spaces of indentation.\n"


def setup(workspace):
    workspace.write(EXPORT, SOURCE)
    workspace.write("README.md", README)
    workspace.commit("Document the Trail Notes export format")
    script = Script(model=MODEL, thinking="medium")
    script.prompt(PROMPT)
    script.start_assistant(delay=0.25)
    script.text("I'll update the export width and its documentation together.",
                thinking=True, chars_per_second=85)
    for file, text, old, new, line, tag in (
        (EXPORT, SOURCE, OLD, NEW, 3, "6A2F"),
        ("README.md", README, "Exported note details use four spaces of indentation.",
         "Exported note details use two spaces of indentation.", 5, "8B21"),
    ):
        patch = f"*** Begin Patch\n[{file}#{tag}]\nPUT {line}.={line}:\n+{new}\n*** End Patch\n"
        script.tool("edit", f"update-{tag}", {"input": patch}, f"{file}:{line}",
                    details={"path": str(workspace.project / file), "op": "update",
                             "firstChangedLine": line, "oldText": text,
                             "newText": text.replace(old, new), "diff": f"-{line}|{old}\n+{line}|{new}"},
                    effect=(file, old, new), delay=0.95)
        script.start_assistant(delay=1.55)
    script.text("Exported note details now use two spaces, and the README matches.",
                chars_per_second=44)
    script.finish()
    return script


def code_at(file, line, contents, *, selected=False):
    return f'''(seq-some (lambda (win)
                    (with-current-buffer (window-buffer win)
                      (and buffer-file-name (string-suffix-p {json.dumps('/' + file)} buffer-file-name)
                           {"(eq win (selected-window))" if selected else "t"}
                           (= (line-number-at-pos (window-point win)) {line})
                           (save-excursion (goto-char (window-point win))
                             (string= (buffer-substring-no-properties (line-beginning-position)
                                                                     (line-end-position))
                                      {json.dumps(contents)})))))
                  (window-list))'''


SCENARIO = Scenario(
    project="trail-notes",
    entry=EXPORT,
    setup=setup,
    steps=(
        pause(1.2, "Start in the project"),
        keys("C-c j c", "Open the conversation"),
        wait("(and (eq major-mode 'omacs-composer-mode) (omacs-session-startup-ready omacs-buffer-session))"),
        keys("C-c j F", "Follow edits without moving focus"),
        wait("(omacs-ledger-follow (omacs-ledger omacs-buffer-session))"),
        pause(1.1),
        type_text(PROMPT, "Ask for an export-format change", interval=0.071),
        pause(0.65),
        keys("RET", "Send the prompt"),
        pause(0.8, "Follow brings each edit into view"),
        wait(code_at(EXPORT, 3, NEW)),
        wait(code_at("README.md", 5, "Exported note details use two spaces of indentation.")),
        wait("(and (eq major-mode 'omacs-composer-mode) (eq (omacs-session-activity omacs-buffer-session) 'idle))"),
        pause(1.4),
        keys("C-c j c", "Make room for the file list"),
        wait("(not (get-buffer-window (omacs-session-transcript-buffer (omacs-session-for-buffer))))"),
        keys("C-c j l", "Open Changed Files"),
        wait('''(and (eq major-mode 'omacs-files-mode) (= (length tabulated-list-entries) 2)
                     (seq-every-p (lambda (row) (equal (aref (cadr row) 0) "M")) tabulated-list-entries)
                     (string-suffix-p "/export.py" (tabulated-list-get-id)))'''),
        pause(2.7),
        keys("o", "Peek at the export change"),
        wait("(eq major-mode 'omacs-files-mode)"),
        wait(code_at(EXPORT, 3, NEW)),
        pause(1.6),
        keys("RET", "Visit the edited line"),
        wait(code_at(EXPORT, 3, NEW, selected=True)),
        pause(1.2),
        keys("C-c j j", "Jump to the latest edit"),
        wait(code_at("README.md", 5, "Exported note details use two spaces of indentation.", selected=True)),
        pause(1.35),
        keys("C-c j l", "Return to Changed Files"),
        wait("(eq major-mode 'omacs-files-mode)"),
        keys("M-< n", "Select the export file"),
        wait("(and (eq major-mode 'omacs-files-mode) (string-suffix-p \"/export.py\" (tabulated-list-get-id)))"),
        keys("G", "Jump to this file in Magit"),
        wait('''(and (derived-mode-p 'magit-status-mode)
                     (equal (oref (magit-current-section) value) "trailnotes/export.py"))''', timeout=24),
        pause(3),
    ),
)
