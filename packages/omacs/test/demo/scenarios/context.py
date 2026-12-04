# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Add an excerpt, file mentions, a diagnostic, and a preview to a prompt."""

import base64
import json
from pathlib import Path

from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait
from scenarios.conversation import MODEL

FILE = "lisp/export.el"
MANUAL = "docs/export.md"
SAMPLE = "examples/weekend hikes.md"
IMAGE = "assets/export-preview.png"
PROMPT_PREFIX = "Check the export against this pre"
PROMPT_SUFFIX = "view."
PROMPT = PROMPT_PREFIX + PROMPT_SUFFIX
DIAGNOSTIC = "Reference to free variable: notes-dir"
FUNCTION = '''(defun trail-notes-export (title)
  (let ((name (concat title ".md")))
    (expand-file-name name notes-dir)))'''
CODE = f";;; export.el --- Export trail notes -*- lexical-binding: t; -*-\n\n{FUNCTION}\n"
DRAFT = f'''{PROMPT}

```{FILE}:3-5
{FUNCTION}
```

@{FILE}

{FILE}:5:   {DIAGNOSTIC}

@{MANUAL}

Compare @"{SAMPLE}"'''
REPLY = "Define `notes-dir` before exporting. The title yields `Weekend hikes.md`; the sample uses lowercase."


def setup(workspace):
    png = (Path(__file__).with_name("context") / "export-preview.png").read_bytes()
    workspace.write(FILE, CODE)
    workspace.write(MANUAL, "# Exporting a note\n\nSave each title as a Markdown file in the notes folder.\n")
    workspace.write(SAMPLE, "# Weekend hikes\n\n- Cedar Ridge Loop\n- Juniper Pass\n")
    workspace.write("examples/weeknight walks.md", "# Weeknight walks\n\n- Lake Trail\n")
    workspace.write(IMAGE, png)
    workspace.commit("Add Markdown export examples")

    script = Script(model=MODEL, thinking="medium")
    script.request("predict_word", "suggestion")
    script.reply("predict_word", "suggestion", {"suffix": PROMPT_SUFFIX})
    image = {"type": "image", "mimeType": "image/png", "data": base64.b64encode(png).decode()}
    script.prompt(DRAFT, images=[image])
    script.messages[0]["content"] = [{"type": "text", "text": DRAFT}, image]
    script.frame("message_end", messageId="export-files", message={
        "role": "fileMention", "files": [{"path": path} for path in (FILE, MANUAL, SAMPLE)],
    })
    script.start_assistant(delay=0.7)
    script.text(REPLY, chars_per_second=66)
    script.finish()
    return script


CHECK_CODE_KEYS = '''(dolist (pair '(("C-c j a" . omacs-add-region)
                        ("C-c j b" . omacs-add-buffer)
                        ("C-c j f" . omacs-add-file)
                        ("C-c j e" . omacs-add-diagnostics)
                        ("C-c j i" . omacs-attach-image)))
  (let ((actual (key-binding (kbd (car pair)))))
    (unless (eq actual (cdr pair))
      (error "In %s, %s is %s, expected %s" major-mode (car pair) actual (cdr pair)))))'''

CHECK_COMPOSER_KEYS = '''(dolist (pair '(("TAB" . completion-at-point)
                        ("<tab>" . completion-at-point)
                        ("C-c C-a" . omacs-composer-attach)
                        ("RET" . omacs-composer-send)
                        ("<return>" . omacs-composer-send)))
  (let ((actual (key-binding (kbd (car pair)))))
    (unless (eq actual (cdr pair))
      (error "In %s, %s is %s, expected %s" major-mode (car pair) actual (cdr pair)))))'''

DIAGNOSTIC_SETUP = f'''(progn
   (when (bound-and-true-p flycheck-mode) (flycheck-mode -1))
   (require 'flymake)
   (defun trail-notes-export-diagnostic (report &rest _)
     (save-excursion
       (goto-char (point-min))
       (search-forward \"notes-dir\")
       (funcall report (list (flymake-make-diagnostic
         (current-buffer) (match-beginning 0) (point) :warning \"{DIAGNOSTIC}\")))))
   (put 'trail-notes-export-diagnostic 'flymake-always-safe t)
   (setq-local flymake-diagnostic-functions '(trail-notes-export-diagnostic))
   (flymake-mode 1)
   (flymake-start))'''


def composer_has(fragment):
    return f'''(let ((session (omacs-session-for-buffer)))
      (and session (string-search {json.dumps(fragment)} (omacs-composer-text session))))'''


SCENARIO = Scenario(
    project="trail-notes",
    entry=FILE,
    setup=setup,
    steps=(
        wait("(eq major-mode 'emacs-lisp-mode)"),
        evaluate(DIAGNOSTIC_SETUP),
        wait("(flymake-diagnostics)"),
        evaluate("(setq omacs-composer-height 14)"),
        pause(1.3, "Start with the export function"),
        keys("C-c j c", "Open the conversation"),
        wait("""(and (eq major-mode 'omacs-composer-mode)
                      (omacs-session-startup-ready omacs-buffer-session)
                      (eq (omacs-session-activity omacs-buffer-session) 'idle))"""),
        evaluate(CHECK_COMPOSER_KEYS),
        evaluate("(setq-local omacs-composer-predict-word t)"),
        type_text(PROMPT_PREFIX, "Draft a question about the export", interval=0.045),
        wait("(omacs-composer--prediction-visible)"),
        evaluate('''(unless (eq (key-binding (kbd "M-<right>")) 'omacs-composer-accept-prediction)
                      (error "M-<right> is not bound to prediction acceptance"))'''),
        pause(0.85),
        keys("M-<right>", "Accept the optional word suggestion"),
        wait(composer_has(PROMPT)),
        evaluate("(setq-local omacs-composer-predict-word nil)"),
        keys("C-c <right>", "Return to the source"),
        wait("(eq major-mode 'emacs-lisp-mode)"),
        evaluate(CHECK_CODE_KEYS),
        keys("M-> C-p C-p C-f", "Move inside the export function"),
        keys("C-c j a", "Add the function to the draft"),
        wait(composer_has(f"```{FILE}:3-5")),
        pause(1.2),
        keys("C-c j b", "Mention the source file"),
        wait(composer_has(f"@{FILE}")),
        pause(0.7),
        evaluate('''(progn
          (when (bound-and-true-p flycheck-mode) (flycheck-mode -1))
          (unless (omacs-composer-diagnostics t)
            (error "Diagnostics unavailable (Flycheck %s, Flymake %s): %S"
                   (bound-and-true-p flycheck-mode) flymake-mode (flymake-diagnostics))))'''),
        keys("C-u C-c j e", "Add the buffer diagnostics"),
        wait(composer_has(DIAGNOSTIC)),
        pause(1.1),
        keys("C-c j f", "Choose a file to mention"),
        wait('(active-minibuffer-window)'),
        type_text(MANUAL, "Choose the export guide", interval=0.05),
        keys("RET", "Add the export guide"),
        wait(composer_has(f"@{MANUAL}")),
        keys("C-c j c M->", "Read the added context in the draft"),
        wait("(eq major-mode 'omacs-composer-mode)"),
        pause(1.1),
        keys("C-c j i", "Choose an image to attach"),
        wait('(active-minibuffer-window)'),
        type_text(IMAGE, "Choose the export preview", interval=0.04),
        keys("RET", "Attach the preview"),
        wait('''(let ((session (omacs-session-for-buffer)))
                   (and session (omacs-session-get session :composer-images)))'''),
        pause(1.0),
        keys("C-j C-j", "Add a reference to the sample"),
        type_text("Compare @examples/week", "Type the start of a file name", interval=0.055),
        keys("TAB", "Complete the file mention"),
        wait('''(and (bound-and-true-p completion-in-region-mode)
                     (= (length corfu--candidates) 2))'''),
        pause(1.1),
        keys("M-> <up>", "Highlight the weekend sample"),
        wait(f'''(and (= corfu--index 0)
                      (equal (car corfu--candidates) {json.dumps(SAMPLE)}))'''),
        keys("RET", "Accept the selected file name"),
        evaluate(f'''(unless (equal (buffer-string) {json.dumps(DRAFT)})
                          (error \"Unexpected composer draft: %S\" (buffer-string)))'''),
        pause(1.6),
        keys("RET", "Send the draft with its context"),
        wait('''(and (eq (omacs-session-activity omacs-buffer-session) 'idle)
                     (string-empty-p (omacs-composer-text omacs-buffer-session))
                     (with-current-buffer (omacs-transcript-buffer omacs-buffer-session)
                       (string-search \"the sample uses lowercase\" (buffer-string))))'''),
        pause(3.5),
    ),
)
