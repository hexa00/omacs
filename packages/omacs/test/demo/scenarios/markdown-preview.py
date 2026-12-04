# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Edit a field guide beside its live Pandoc preview."""

import json

from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait

FILE = "field-guide.md"
GUIDE = """# Trail Notes field guide

Take a weather sensor on your next hike.
Log your readings in Trail Notes.

## Pack the kit

- [x] USB cable
- [ ] Spare batteries
- [ ] Weather sleeve

| Part | Quantity |
| --- | ---: |
| Sensor | 1 |
| Batteries | 2 |

## Take a reading

Set the sensor on level ground for ten
minutes. Keep it in the shade while the
temperature settles.

> Keep the vents clear, even in light rain.

## Record the location

Write down the trail name, the nearest marker,
and the direction you were facing. Add a photo
if the spot is hard to find again.

## After the hike

Wipe down the case and recharge the batteries.
File your readings before putting the kit away.
"""


def setup(workspace):
    workspace.write(FILE, GUIDE)
    workspace.commit("Add the field guide for trail readings")
    return Script()


def check_bindings(bindings):
    entries = " ".join(f'("{key}" . {command})' for key, command in bindings.items())
    return evaluate(f"""(dolist (entry '({entries}))
      (let ((actual (key-binding (kbd (car entry)))))
        (unless (eq actual (cdr entry))
          (error "%s in %s: expected %s, got %s" (car entry) major-mode (cdr entry) actual))))""")


def check_page(condition):
    expression = json.dumps(f"({condition}) ? 'ready' : 'different'")
    return (
        evaluate(f"""(progn
          (setq omacs-demo-markdown-page nil)
          (with-current-buffer my/markdown-preview--buffer
            (xwidget-webkit-execute-script
             (xwidget-at (point-min)) {expression}
             (lambda (result) (setq omacs-demo-markdown-page result)))))"""),
        wait('(equal omacs-demo-markdown-page "ready")'),
    )


SOURCE = '(and (eq major-mode \'markdown-mode) (equal (buffer-name) "field-guide.md"))'
TITLE = "document.querySelector('h1')?.textContent === 'Trail Notes field guide'"
EDITED = (
    "[...document.querySelectorAll('li')].some(li => "
    "li.innerText.includes('Spare batteries (two AA cells)') && li.querySelector('input')?.checked)"
)
LIGHT = "parseInt(getComputedStyle(document.documentElement).backgroundColor.match(/[0-9]+/)[0]) > 190"

SCENARIO = Scenario(
    project="trail-notes",
    entry=FILE,
    setup=setup,
    steps=(
        wait(SOURCE),
        check_bindings({
            "C-c l p": "my/markdown-toggle-preview",
            "C-+": "text-scale-increase",
            "C--": "text-scale-decrease",
            "C-x o": "other-window",
        }),
        pause(2.5, "Start with a Markdown field guide"),
        keys("C-c l p", "Open the live preview", interval=0.20),
        wait("(and (buffer-live-p my/markdown-preview--buffer) (my/markdown-preview--visible-p my/markdown-preview--buffer))"),
        pause(3.2),
        *check_page(f"{TITLE} && !!document.querySelector('table') && document.querySelectorAll('input:checked').length === 1"),
        keys("C-s", "Find the checklist entry"),
        type_text("Spare batteries", "Search for Spare batteries", interval=0.065),
        keys("RET C-a C-f C-f C-f C-d", "Edit the checkbox in the source"),
        type_text("x", "Check off the spare batteries"),
        keys("C-e", "Add a detail to the entry"),
        type_text(" (two AA cells)", "Add a detail without saving", interval=0.08),
        pause(3.8, "Watch the unsaved edit appear in the preview"),
        wait(f"(and {SOURCE} (buffer-modified-p) (verify-visited-file-modtime (current-buffer)))"),
        *check_page(EDITED),
        keys("M-:", "Switch from Doom One to Tango"),
        type_text(
            "(progn (disable-theme 'doom-one) (load-theme 'tango))",
            "Replace the current theme with Tango",
            interval=0.045,
        ),
        keys("RET", "Apply the theme to both panes"),
        wait("(and (memq 'tango custom-enabled-themes) (not (memq 'doom-one custom-enabled-themes)))"),
        pause(3.6),
        *check_page(f"{EDITED} && {LIGHT}"),
        keys("C-x o", "Select the preview pane"),
        wait("(eq major-mode 'xwidget-webkit-mode)"),
        check_bindings({
            "C-+": "xwidget-webkit-zoom-in",
            "C--": "xwidget-webkit-zoom-out",
            "<next>": "xwidget-webkit-scroll-up",
            "<prior>": "xwidget-webkit-scroll-down",
            "SPC": "xwidget-webkit-scroll-up",
            "DEL": "xwidget-webkit-scroll-down",
            "q": "quit-window",
        }),
        pause(0.8),
        keys("C-+ C-+", "Zoom in on the rendered page", interval=0.3),
        pause(2.7),
        keys("C-- C--", "Return to the original zoom", interval=0.3),
        pause(1),
        keys("<next>", "Scroll the preview without moving the source"),
        pause(4),
        *check_page("window.scrollY > 0"),
        keys("q", "Close the preview"),
        wait(f"(and {SOURCE} (buffer-modified-p) (one-window-p) (not my/markdown-preview--buffer))"),
        pause(3.8),
    ),
)
