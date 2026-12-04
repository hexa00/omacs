# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Ask from code, run slash and shell commands, and open a side answer."""

import json

from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait
from scenarios.conversation import MODEL

FILE = "trailnotes/titles.py"
FUNCTION = '''def normalize_title(title: str) -> str:
    """Keep each note title on one line."""
    return " ".join(title.split())'''
PROMPT = "What happens to line breaks in a title?"
REPLY = "`split()` treats line breaks as whitespace. `join()` replaces each gap with a single space so the heading stays on one line."
SHELL = "git ls-files"
QUESTION = "Why does split() work without an argument?"
ANSWER = ("With no separator, Python splits on any run of whitespace, including spaces, tabs, and line breaks. "
          "It also drops empty fields at the edges.")


def setup(workspace):
    workspace.write(FILE, f'"""Title formatting for Trail Notes."""\n\n\n{FUNCTION}\n')
    workspace.write("README.md", "# Trail Notes\n\nCapture a trail note from the command line.\n")
    workspace.commit("Format note titles as single lines")
    script = Script(model=MODEL, thinking="medium")
    commands = [
        {"name": "session", "source": "builtin", "description": "Manage the current session",
         "input": {"hint": "[info|delete]"}, "subcommands": [
             {"name": "info", "description": "Show session info and stats"},
             {"name": "delete", "description": "Delete the current session"}]},
        {"name": "context", "source": "builtin", "description": "Show context usage"},
    ]
    script.reply("get_available_commands", "catalog", {"commands": commands})
    script.frame("available_commands_update", commands=commands)
    script.prompt(f"{PROMPT}\n\n```{FILE}:4-6\n{FUNCTION}\n```", request_id="quick")
    script.start_assistant(delay=1.5)
    script.text(REPLY, chars_per_second=67)
    script.finish(request_id="quick")

    script.request("prompt", "slash", message="/session info", streamingBehavior="steer")
    script.frame("command_output", delay=0.45, text="Title: Trail Notes\nModel: GPT-5.4")
    script.reply("prompt", "slash", {"agentInvoked": False})
    script.frame("prompt_result", id="slash", agentInvoked=False, status="completed", sessionSettled=True)

    script.request("bash", "shell", command=SHELL, excludeFromContext=True)
    script.frame("response", delay=0.65, command="bash", id="shell", success=True,
                 data={"output": f"README.md\n{FILE}\n", "exitCode": 0, "cancelled": False,
                       "truncated": False, "totalLines": 2, "outputLines": 2})

    script.request("btw", "side", question=QUESTION)
    record = {"id": "title-question", "question": QUESTION, "status": "running", "answer": "",
              "createdAt": 1796356800000, "updatedAt": 1796356800000, "leafId": "title-turn"}
    script.frame("btw_record", record=record)
    script.reply("btw", "side", {"record": record})
    for sentence in ("With no separator, Python splits on any run of whitespace, ",
                     "including spaces, tabs, and line breaks. ",
                     "It also drops empty fields at the edges."):
        script.frame("btw_delta", delay=0.55, recordId=record["id"], delta=sentence)
    script.frame("btw_record", record=record | {"status": "complete", "answer": ANSWER,
                                              "updatedAt": 1796356801650})
    return script


CHECK_CODE_KEYS = '''(dolist (pair '(("C-c j q" . omacs-quick-prompt)
                        ("C-c j /" . omacs-slash-command)
                        ("C-c j !" . omacs-shell-command)
                        ("C-c j ?" . omacs-btw)))
  (let ((actual (key-binding (kbd (car pair)))))
    (unless (eq actual (cdr pair))
      (error "In %s, %s is %s, expected %s" major-mode (car pair) actual (cdr pair)))))'''

CHECK_SIDE_KEYS = '''(progn
  (dolist (pair '(("q" . quit-window) ("C-c C-k" . omacs-btw--cancel)
                  ("SPC" . scroll-up-command) ("DEL" . scroll-down-command)
                  ("<" . beginning-of-buffer) (">" . end-of-buffer)))
    (let ((actual (key-binding (kbd (car pair)) nil t)))
      (unless (eq actual (cdr pair))
        (error "In %s, %s is %s, expected %s" major-mode (car pair) actual (cdr pair)))))
  (unless (eq (key-binding (kbd \"q\")) '+popup/quit-window)
    (error \"Doom did not remap q to +popup/quit-window in %s\" major-mode))
  (unless (eq (key-binding (kbd "C-c l q")) 'omacs-quick-prompt)
    (error "C-c l does not reach the omacs command prefix in %s" major-mode)))'''


def transcript_has(fragment):
    return f'''(when-let ((session (omacs-session-for-buffer)))
                (with-current-buffer (omacs-transcript-buffer session)
                  (string-search {json.dumps(fragment)} (buffer-string))))'''


SCENARIO = Scenario(
    project="trail-notes",
    entry=FILE,
    setup=setup,
    steps=(
        wait(f'(and buffer-file-name (string-suffix-p "/{FILE}" buffer-file-name))'),
        evaluate(CHECK_CODE_KEYS),
        pause(1.25, "Start from the title helper"),
        keys("M-> C-SPC M-< C-n C-n C-n", "Select the title function"),
        wait("(and (use-region-p) (= (line-number-at-pos) 4))"),
        keys("C-c j q", "Open a quick prompt from the code"),
        wait('(active-minibuffer-window)'),
        type_text(PROMPT, "Ask about line breaks", interval=0.045),
        keys("RET", "Send without opening the conversation"),
        wait('''(and buffer-file-name
                    (not (seq-some (lambda (window)
                       (memq (buffer-local-value 'major-mode (window-buffer window))
                             '(omacs-transcript-mode omacs-composer-mode)))
                      (window-list))))'''),
        pause(0.65),
        keys("C-c j c", "Show the conversation"),
        wait("(eq major-mode 'omacs-composer-mode)"),
        wait(transcript_has("the heading stays on one line")),
        pause(1.8),
        keys("C-c j /", "Browse omp's slash commands"),
        wait('(active-minibuffer-window)'),
        pause(0.8),
        type_text("/session", "Choose the session command", interval=0.065),
        keys("RET", "Insert the slash command"),
        wait('(equal (buffer-string) "/session ")'),
        type_text("info", "Add the info subcommand", interval=0.09),
        keys("RET", "Run /session info"),
        wait(transcript_has("Title: Trail Notes")),
        pause(1.75),
        keys("C-c j !", "Open the session shell prompt"),
        wait('(active-minibuffer-window)'),
        type_text(f"!!{SHELL}", "List tracked files outside model context", interval=0.07),
        keys("RET", "Run the shell command"),
        wait(transcript_has("exit 0")),
        keys("C-c C-o M-> C-r", "Find the shell result"),
        type_text(SHELL, "", interval=0.065),
        keys("RET", "Move to the shell card"),
        wait("""(when-let ((card (omacs-transcript-element-at)))
                  (eq 'shell (omacs-element-kind card)))"""),
        keys("TAB", "Expand the shell output"),
        wait('(string-search "README.md" (buffer-string))'),
        keys("M->", "Read both tracked file names"),
        pause(1.9),
        keys("C-c j ?", "Open a side question"),
        wait('(active-minibuffer-window)'),
        type_text(QUESTION, "Ask about Python's split()", interval=0.046),
        keys("RET", "Ask in a separate window"),
        wait("(eq major-mode 'omacs-btw-mode)"),
        evaluate(CHECK_SIDE_KEYS),
        wait(f'(and (string-search "Question · complete" (buffer-string)) (string-search {json.dumps(ANSWER)} (buffer-string)))'),
        wait(f'(not {transcript_has(QUESTION)})'),
        pause(2.7),
        keys("q", "Close the side answer"),
        wait("(not (eq major-mode 'omacs-btw-mode))"),
        keys("C-c j c", "Focus the composer"),
        wait("(eq major-mode 'omacs-composer-mode)"),
        type_text("/git", "Type an Emacs-handled slash command", interval=0.07),
        keys("RET", "Open Magit for the project"),
        wait("""(and (derived-mode-p 'magit-status-mode)
                     (string-suffix-p "/trail-notes/" default-directory))"""),
        pause(2.2),
    ),
)
