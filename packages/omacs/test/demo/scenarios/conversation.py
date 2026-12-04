# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Normalize a note title, follow the changed line, then return to code."""

import json

from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait

PROMPT = "Collapse repeated spaces in note titles."
OLD = "    return title.strip()"
NEW = '    return " ".join(title.split())'
FILE = "trailnotes/titles.py"
LINE = 6
MODEL = {"provider": "openai-codex", "id": "gpt-5.4", "name": "GPT-5.4",
         "contextWindow": 500000, "maxTokens": 128000, "reasoning": True}

CLI = r'''"""Capture a trail note."""

from argparse import ArgumentParser
from pathlib import Path

from trailnotes.titles import (
    normalize_title,
)


def main() -> None:
    parser = ArgumentParser()
    parser.add_argument("title")
    parser.add_argument("body")
    args = parser.parse_args()

    draft = args.title
    title = normalize_title(draft)
    if not title:
        parser.error("Blank title")

    notes = Path("notes.md")
    body = args.body
    entry = f"## {title}\n\n{body}"
    with notes.open("a") as output:
        output.write(entry + "\n\n")

if __name__ == "__main__":
    main()
'''

TITLES = f'''"""Formatting for Trail Notes."""


def normalize_title(title) -> str:
    """Clean whitespace in a title."""
{OLD}
'''

REPLY = '''### Title cleanup

Titles now collapse runs of whitespace:

```python
return " ".join(title.split())
```

Changed [normalize_title](trailnotes/titles.py#L6).'''


def setup(workspace):
    workspace.write("trailnotes/cli.py", CLI)
    workspace.write(FILE, TITLES)
    workspace.commit("Add a command to capture a trail note")
    script = Script(model=MODEL, thinking="medium")
    script.prompt(PROMPT)
    script.start_assistant(delay=0.55)
    script.text("I'll check how the title helper handles whitespace.", thinking=True, chars_per_second=133)
    snippet = "\n".join(f"{number}:{row}" for number, row in enumerate(TITLES.splitlines(), 1))
    script.tool("read", "read-title", {"path": FILE}, f"[{FILE}#72A1]\n{snippet}",
                details={"totalLines": LINE, "rowPrefixes": True}, delay=0.85)
    script.start_assistant(delay=1.05)
    patch = f"*** Begin Patch\n[{FILE}#72A1]\nPUT {LINE}.={LINE}:\n+{NEW}\n*** End Patch\n"
    script.tool("edit", "edit-title", {"input": patch}, f"[{FILE}#96B2]\n{LINE}:{NEW}",
                details={"path": str(workspace.project / FILE), "firstChangedLine": LINE, "op": "update",
                         "diff": f"-{LINE}|{OLD}\n+{LINE}|{NEW}"},
                effect=(FILE, OLD, NEW), delay=1.15)
    script.start_assistant(delay=2.3)
    script.text(REPLY, chars_per_second=134)
    script.finish()
    return script


SCENARIO = Scenario(
    project="trail-notes",
    entry="trailnotes/cli.py",
    setup=setup,
    steps=(
        wait('(and buffer-file-name (string-suffix-p "/trailnotes/cli.py" buffer-file-name))'),
        evaluate('(setq omacs-conversation-width 0.56 doom-modeline-env-python-executable "python3")'),
        pause(1.7, "Start from a project file"),
        keys("C-c j c", "Open the conversation"),
        wait("""(and (eq major-mode 'omacs-composer-mode)
                     (omacs-session-startup-ready omacs-buffer-session)
                     (eq (omacs-session-activity omacs-buffer-session) 'idle)
                     (with-current-buffer (omacs-session-transcript-buffer omacs-buffer-session)
                       (string-search "~/src/trail-notes" (omacs-transcript--header))))"""),
        pause(1.35),
        type_text(PROMPT, interval=0.096),
        pause(0.6),
        keys("RET", "Send the prompt"),
        wait('''(seq-some (lambda (window)
                    (with-current-buffer (window-buffer window)
                      (and (eq major-mode 'omacs-transcript-mode)
                           (eq (omacs-session-activity omacs-buffer-session) 'idle)
                           (save-excursion
                             (goto-char (point-max))
                             (and (search-backward "normalize_title" nil t)
                                  (eq (get-text-property (point) 'omacs-line) 6))))))
                  (window-list))'''),
        pause(2.2),
        keys("C-c C-o", "Move into the transcript"),
        wait("(eq major-mode 'omacs-transcript-mode)"),
        keys("M-> M-p", "Move to the edit card"),
        wait('(eq (omacs-transcript-element-at) (gethash "edit-title" omacs-transcript--tools))'),
        pause(1.3),
        keys("M-p", "Move to the read card"),
        wait('(eq (omacs-transcript-element-at) (gethash "read-title" omacs-transcript--tools))'),
        pause(0.6),
        keys("TAB", "Expand the read result"),
        wait("(not (omacs-element-folded (omacs-transcript-element-at)))"),
        pause(2.45),
        keys("TAB", "Fold the read result"),
        wait("(omacs-element-folded (omacs-transcript-element-at))"),
        pause(0.65),
        keys("M-> C-r", "Find the file reference"),
        type_text("normalize_title", "", interval=0.08),
        keys("RET", "Finish the search"),
        wait(f"(and (not isearch-mode) (eq (get-text-property (point) 'omacs-line) {LINE}))"),
        pause(0.75),
        keys("RET", "Open the file at the referenced line"),
        wait(f'''(and buffer-file-name (string-suffix-p "/{FILE}" buffer-file-name)
                       (= (line-number-at-pos) {LINE})
                       (string= (buffer-substring-no-properties (line-beginning-position) (line-end-position))
                                {json.dumps(NEW)}))'''),
        pause(2.65),
        keys("C-c j c", "Focus the composer"),
        wait("(eq major-mode 'omacs-composer-mode)"),
        pause(0.65),
        keys("C-c j c", "Hide the conversation"),
        wait("""(not (seq-some (lambda (window)
                         (memq (buffer-local-value 'major-mode (window-buffer window))
                               '(omacs-composer-mode omacs-transcript-mode)))
                       (window-list)))"""),
        pause(2.8),
    ),
)
