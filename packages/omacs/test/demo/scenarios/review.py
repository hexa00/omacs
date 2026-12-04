# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Review two turns, reverse a hunk, and mark the remaining edit reviewed."""

from pathlib import Path
import runpy

from scenario import Scenario, Script, keys, pause, type_text, wait

MODEL = runpy.run_path(str(Path(__file__).with_name("conversation.py")))["MODEL"]
FIRST = "Give the example note a clearer title."
SECOND = "Use kilometres by default and update the title in the README."
EXAMPLE = "examples/ridge.md"
CONFIG = "trailnotes/units.py"
README = "README.md"
EDITS = (
    (EXAMPLE, "# Ridge\n\nA clear view from the saddle.\n", "# Ridge", "# Cedar Ridge", 1, "1C5A"),
    (CONFIG, '"""Units used in trail reports."""\n\nDISTANCE_UNIT = "mi"\n',
     'DISTANCE_UNIT = "mi"', 'DISTANCE_UNIT = "km"', 3, "7B6C"),
    (README, "# Trail Notes\n\nLog your hikes and distances.\n", "# Trail Notes", "# Trail Journal", 1, "18D2"),
)


def edit(script, workspace, change):
    path, text, old, new, line, tag = change
    patch = f"*** Begin Patch\n[{path}#{tag}]\nPUT {line}.={line}:\n+{new}\n*** End Patch\n"
    script.tool("edit", f"update-{tag}", {"input": patch}, f"{path}:{line}",
                details={"path": str(workspace.project / path), "op": "update",
                         "firstChangedLine": line, "oldText": text,
                         "newText": text.replace(old, new), "diff": f"-{line}|{old}\n+{line}|{new}"},
                effect=(path, old, new), delay=0.75)


def setup(workspace):
    for path, text, *_ in EDITS:
        workspace.write(path, text)
    workspace.commit("Add the trail log and a sample note")
    script = Script(model=MODEL, thinking="medium")
    script.prompt(FIRST, request_id="sample-title")
    script.start_assistant(delay=0.33)
    edit(script, workspace, EDITS[0])
    script.start_assistant(delay=0.65)
    script.text("The sample note is now titled Cedar Ridge.", chars_per_second=57)
    script.finish(request_id="sample-title")
    script.prompt(SECOND, request_id="units-and-title")
    script.start_assistant(delay=0.4)
    edit(script, workspace, EDITS[1])
    script.start_assistant(delay=0.75)
    edit(script, workspace, EDITS[2])
    script.start_assistant(delay=0.8)
    script.text("Reports now default to kilometres. I also changed the README title to Trail Journal.",
                chars_per_second=55)
    script.finish(request_id="units-and-title")
    return script


def review_ready(title, *, sample=False, heading=True):
    return f'''(and (bound-and-true-p omacs-review-mode)
                     (member "{title}" header-line-format)
                     (not omacs-review--process) (not omacs-review--pending)
                     (string-search "+DISTANCE_UNIT" (buffer-string))
                     ({"identity" if sample else "not"} (string-search "+# Cedar Ridge" (buffer-string)))
                     ({"identity" if heading else "not"} (string-search "+# Trail Journal" (buffer-string))))'''


def idle_after(turn):
    return f'''(and (eq major-mode 'omacs-composer-mode)
                     (eq (omacs-session-activity omacs-buffer-session) 'idle)
                     (= (omacs-session-turn omacs-buffer-session) {turn}))'''


SCENARIO = Scenario(
    project="trail-notes",
    entry=CONFIG,
    setup=setup,
    steps=(
        pause(1.0, "Start with the project defaults"),
        keys("C-c j c", "Open the conversation"),
        wait("(and (eq major-mode 'omacs-composer-mode) (omacs-session-startup-ready omacs-buffer-session))"),
        type_text(FIRST, "Ask for a clearer sample-note title", interval=0.057),
        pause(0.65),
        keys("RET", "Send the first prompt"),
        wait(idle_after(1)),
        pause(0.9),
        type_text(SECOND, "Ask for a unit change and a README title", interval=0.058),
        pause(0.65),
        keys("RET", "Send the second prompt"),
        wait(idle_after(2)),
        pause(0.9),
        keys("C-c j d", "Review the latest turn"),
        wait(review_ready("Turn 2")),
        pause(2.3),
        keys("C-u C-c j d", "Review the whole session"),
        wait(review_ready("Session changes", sample=True)),
        pause(2.8),
        keys("C-c j d", "Return to the latest turn"),
        wait(review_ready("Turn 2")),
        keys("M-< C-s", "Find the changed README heading"),
        type_text("+# Trail Journal", "", interval=0.06),
        keys("RET", "Select the README hunk"),
        wait('''(and (bound-and-true-p omacs-review-mode) (not isearch-mode)
                     (save-excursion (beginning-of-line) (looking-at-p (regexp-quote "+# Trail Journal"))))'''),
        pause(0.85),
        keys("u", "Revert this hunk"),
        wait('(and (active-minibuffer-window) (string-match-p "Revert hunk in README.md" (minibuffer-prompt)))'),
        pause(1.05),
        keys("y", "Confirm the revert"),
        wait('''(and (not (active-minibuffer-window))
                     (with-temp-buffer (insert-file-contents "README.md")
                                       (search-forward "# Trail Notes" nil t)))'''),
        keys("RET", "Visit the restored heading"),
        wait('''(and buffer-file-name (string-suffix-p "/README.md" buffer-file-name)
                     (save-excursion (beginning-of-line) (looking-at-p "# Trail Notes")))'''),
        pause(1.2),
        keys("C-c j d", "Refresh the turn diff"),
        wait(review_ready("Turn 2", heading=False)),
        keys("TAB", "Go to the remaining hunk"),
        wait('(looking-at-p "@@")'),
        keys("M", "Mark the unit change reviewed"),
        wait('''(let ((entry (omacs-ledger-entry (omacs-ledger omacs-buffer-session) "trailnotes/units.py")))
                  (and entry (omacs-ledger-entry-reviewed-hash entry)))'''),
        pause(1.2),
        keys("C-c j c C-c j c", "Make room for the file list"),
        wait("(not (get-buffer-window (omacs-session-transcript-buffer (omacs-session-for-buffer))))"),
        keys("C-c j l", "Check the review status in Changed Files"),
        wait('''(and (eq major-mode 'omacs-files-mode)
                     (equal (aref (cadr (seq-find (lambda (row) (equal (aref (cadr row) 1) "trailnotes/units.py"))
                                                 tabulated-list-entries)) 6) "reviewed")
                     (equal (aref (cadr (seq-find (lambda (row) (equal (aref (cadr row) 1) "README.md"))
                                                 tabulated-list-entries)) 6) "edited since"))'''),
        pause(3.2),
    ),
)
