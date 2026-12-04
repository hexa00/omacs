# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Answer two questions, approve the export preview, and skip a summary."""

import json

from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait
from scenarios.conversation import MODEL

FILE = "trailnotes/export.py"
PROMPT = "Preview a trail note export. Ask me about the format and fields first."
PREVIEW = "python -m trailnotes.export --preview"
SUMMARY = "python -m trailnotes.export --summary"
EXPORT = '''"""Preview exports of local trail notes."""

import argparse
import json
from pathlib import Path

NOTES = Path("notes.json")


def main():
    parser = argparse.ArgumentParser()
    for mode in ("--preview", "--summary"):
        parser.add_argument(mode, action="store_true")
    args = parser.parse_args()
    with NOTES.open(encoding="utf-8") as source:
        notes = json.load(source)
    if args.preview:
        print(json.dumps(notes[0]))
    if args.summary:
        print(f"{len(notes)} trail notes")


if __name__ == "__main__":
    main()
'''
NOTE = {"Trail": "Fern Loop", "Distance": "6 km", "Weather": "Clear"}
QUESTIONS = [
    {"id": "format", "question": "Which format?", "recommended": 0,
     "options": [{"label": "JSON"}, {"label": "Plain text"}]},
    {"id": "fields", "question": "Which fields?", "multi": True,
     "options": [{"label": "Trail"}, {"label": "Distance"}]},
]
ANSWERS = [
    {"id": "format", "selectedOptions": ["JSON"]},
    {"id": "fields", "selectedOptions": ["Trail", "Distance"], "customInput": "Weather"},
]


def approved_shell(script, call_id, command, answer, result):
    args = {"command": command}
    tool = {"type": "toolCall", "id": call_id, "name": "bash", "arguments": args}
    script.start_assistant(delay=0.55)
    script.update("toolcall_start", block=tool | {"arguments": {}})
    script.update("toolcall_delta", delay=0.15, delta=json.dumps(args))
    script.update("toolcall_end", toolCall=tool)
    script.pending.append(tool)
    script.end_assistant(reason="toolUse")
    script.frame("tool_execution_start", toolCallId=call_id, toolName="bash", args=args)
    script.frame("extension_ui_request", id=f"allow-{call_id}", method="select",
                 title=f"Allow tool: bash\nCommand: {command}",
                 options=["Approve", "Approve bash for this session", "Deny"])
    script.request("extension_ui_response", f"allow-{call_id}", gate=True, value=answer)
    content = [{"type": "text", "text": result}]
    failed = answer == "Deny"
    script.frame("tool_execution_end", delay=0.55, toolCallId=call_id, toolName="bash",
                 result={"content": content, "details": {}}, isError=failed)
    script.message_number += 1
    message = {"role": "toolResult", "toolCallId": call_id, "toolName": "bash",
               "content": content, "details": {}, "isError": failed}
    script.frame("message_end", messageId=f"message-{script.message_number}", message=message)
    script.messages.append(message)


def setup(workspace):
    workspace.write(FILE, EXPORT)
    workspace.write("notes.json", json.dumps([NOTE], indent=2) + "\n")
    workspace.commit("Add a preview command for trail note exports")
    workspace.env["OMACS_FAKE_LOG"] = str(workspace.root / "requests-wire.jsonl")
    script = Script(model=MODEL, thinking="medium")
    script.prompt(PROMPT)
    script.start_assistant(delay=0.28)
    script.text("I'll confirm the format and fields before previewing a note.", chars_per_second=58)
    script.end_assistant()
    script.frame("extension_ui_request", delay=1.7, id="export-options", method="ask",
                 questions=QUESTIONS)
    script.request("extension_ui_response", "export-options", gate=True, answers=ANSWERS)
    approved_shell(script, "preview", PREVIEW, "Approve", json.dumps(NOTE))
    approved_shell(script, "summary", SUMMARY, "Deny", "Tool call denied by user: bash")
    script.start_assistant(delay=0.6)
    script.text("The JSON preview includes trail, distance, and weather. I skipped the optional summary.",
                chars_per_second=45)
    script.finish()
    return script


# Assert the active bindings in the real Doom profile; the graphical run also
# exercises the native keys in a live form. Each helper is silent on success.
CHECK_BINDINGS = '''
(progn
  (defun omacs-demo-request-check (key expected)
    (let ((actual (key-binding (kbd key))))
      (unless (eq actual expected)
        (error "Binding %s in %s: expected %S, got %S" key major-mode expected actual))))
  (defun omacs-demo-request-map ()
    (let ((prefix (key-binding (kbd "C-c l"))))
      (unless (or (eq prefix 'omacs-command-map) (eq prefix omacs-command-map))
        (error "C-c l in %s: expected omacs-command-map, got %S" major-mode prefix)))
    (omacs-demo-request-check "C-c l RET" 'omacs-respond))
  (omacs-demo-request-check "C-c j RET" 'omacs-respond)
  (omacs-demo-request-check "C-c j y" 'omacs-approve)
  (omacs-demo-request-check "C-c j N" 'omacs-deny))'''

CHECK_FORM_BUTTONS = '''
(progn
  (omacs-demo-request-check "C-c C-c" 'omacs-form-submit)
  (omacs-demo-request-check "C-c C-k" 'omacs-form-cancel)
  (omacs-demo-request-check "TAB" 'widget-forward)
  (omacs-demo-request-check "<backtab>" 'widget-backward)
  (omacs-demo-request-check "RET" 'widget-button-press)
  (omacs-demo-request-map))'''

CHECK_FIELDS_AND_EDITOR = '''
(let ((form (omacs-form-open "<form><input name=title><textarea name=body></textarea></form>")))
  (unwind-protect
      (with-current-buffer form
        (dolist (view omacs-form--views)
          (goto-char (widget-field-start (omacs-form--control-view-entry view)))
          (omacs-demo-request-check "C-c C-c" 'omacs-form-submit)
          (omacs-demo-request-check "C-c C-k" 'omacs-form-cancel)
          (omacs-demo-request-check "TAB" 'widget-forward)
          (omacs-demo-request-check "<backtab>" 'widget-backward)
          (omacs-demo-request-check "RET" 'widget-field-activate)
          (omacs-demo-request-map)))
    (kill-buffer form))
  (with-temp-buffer
    (omacs-edit-mode)
    (omacs-demo-request-check "C-c C-c" 'omacs-dialog--edit-submit)
    (omacs-demo-request-check "C-c C-k" 'omacs-dialog--edit-cancel)
    (omacs-demo-request-map)))'''


def pending_approval(request_id):
    return f'''(let* ((session (omacs-session-for-buffer))
                     (request (car (and session (omacs-dialog-requests session)))))
                (and request (omacs-dialog-request-approval request)
                     (equal (omacs-dialog--id request) "{request_id}")
                     (let ((call (omacs-dialog-request-call request)))
                       (and call (eq (omacs-tool-call-status call) 'running)))
                     (seq-some (lambda (window)
                                 (with-current-buffer (window-buffer window)
                                   (and (eq major-mode 'omacs-transcript-mode)
                                        (text-property-any (point-min) (point-max)
                                                           'omacs-dialog-request request))))
                               (window-list))))'''


def check_wire(request_id, **fields):
    expected = json.dumps({"type": "extension_ui_response", "id": request_id, **fields})
    return f'''(let ((expected (json-parse-string {json.dumps(expected)} :object-type 'alist)))
                 (with-temp-buffer
                   (insert-file-contents (getenv "OMACS_FAKE_LOG"))
                   (seq-some (lambda (line)
                               (equal expected (json-parse-string line :object-type 'alist)))
                             (split-string (buffer-string) "\\n" t))))'''


SCENARIO = Scenario(
    project="trail-notes",
    entry=FILE,
    setup=setup,
    steps=(
        evaluate("(setq omacs-layout 'left omacs-approval-mode 'always-ask)"),
        pause(1.4, "Start from the trail note exporter"),
        keys("C-c j c", "Open the conversation"),
        wait("(and (eq major-mode 'omacs-composer-mode) (omacs-session-startup-ready omacs-buffer-session))"),
        evaluate(CHECK_BINDINGS),
        evaluate("""(progn
                      (omacs-demo-request-check "C-c C-r" 'omacs-respond)
                      (with-current-buffer (omacs-session-transcript-buffer omacs-buffer-session)
                        (omacs-demo-request-check "C-c C-r" 'omacs-respond)))"""),
        type_text(PROMPT, "Ask for an export preview", interval=0.060),
        pause(0.65),
        keys("RET", "Send the prompt"),
        wait("(and (eq major-mode 'omacs-composer-mode) (equal (buffer-string) \"\"))"),
        keys("C-x o", "Return to the code while the agent works"),
        wait('''(and buffer-file-name (string-suffix-p "/trailnotes/export.py" buffer-file-name)
                     (string-search "1 waiting" (or (omacs-modeline-string) ""))
                     (seq-some (lambda (window)
                                 (eq (buffer-local-value 'major-mode (window-buffer window)) 'omacs-form-mode))
                               (window-list)))'''),
        pause(2.0, "The question form opens without taking the cursor"),
        keys("C-c j RET", "Go to the pending question form"),
        wait("(eq major-mode 'omacs-form-mode)"),
        evaluate(CHECK_FORM_BUTTONS),
        evaluate(CHECK_FIELDS_AND_EDITOR),
        keys("TAB S-TAB", "Move between choices", interval=0.35),
        wait('''(string-match-p "JSON" (thing-at-point 'line t))'''),
        keys("RET", "Choose JSON"),
        pause(0.75),
        keys("TAB TAB TAB TAB", "Move to the second question", interval=0.26),
        keys("RET TAB RET", "Select Trail and Distance", interval=0.34),
        keys("TAB RET", "Choose Other and enter a field name", interval=0.32),
        type_text("Weather", "Add Weather as a third field", interval=0.14),
        pause(2.2),
        keys("C-c C-c", "Submit both answers"),
        wait(check_wire("export-options", answers=ANSWERS)),
        wait("""(not (seq-some (lambda (window)
                                (eq (buffer-local-value 'major-mode (window-buffer window)) 'omacs-form-mode))
                              (window-list)))"""),
        wait(pending_approval("allow-preview")),
        pause(3.1, "Review the requested preview command"),
        keys("C-c j y", "Approve the preview once"),
        wait(check_wire("allow-preview", value="Approve")),
        wait(pending_approval("allow-summary")),
        pause(3.0, "The optional summary asks for its own approval"),
        keys("C-c j N", "Deny the optional summary"),
        wait(check_wire("allow-summary", value="Deny")),
        wait('''(let ((session (omacs-session-for-buffer)))
                   (and session (eq (omacs-session-activity session) 'idle)
                        (not (omacs-dialog-requests session))
                        (with-current-buffer (omacs-session-transcript-buffer session)
                          (string-search "I skipped the optional summary." (buffer-string)))))'''),
        pause(3.8, "The preview ran; the optional summary was skipped"),
    ),
)
