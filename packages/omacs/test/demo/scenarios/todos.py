# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Add and reorder a verification task while the agent updates its list."""

from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait

FILE = "trailnotes/stops.py"
MODEL = {"provider": "openai-codex", "id": "gpt-5.4", "name": "GPT-5.4",
         "contextWindow": 500000, "maxTokens": 128000, "reasoning": True}
SOURCE = '''"""Format a route's stops for the terminal."""

from dataclasses import dataclass


@dataclass(frozen=True)
class Stop:
    name: str
    distance_km: float


def render_stops(stops: list[Stop]) -> str:
    """Show a table with a blue heading."""
    heading = "\\033[34mStop                  Distance\\033[0m"
    rows = [f"{stop.name:20}  {stop.distance_km:6.1f} km" for stop in stops]
    return "\\n".join([heading, *rows])
'''
PROMPT = "Add JSON output for trail stops. Keep a todo list; I'll add a check."
INSPECT = "Inspect the stop-list output"
ADD_FLAG = "Add a --json flag"
RUN_CLI = "Run the stop command"
CHECK = "Check that JSON has no ANSI escapes"


def setup(workspace):
    workspace.write(FILE, SOURCE)
    workspace.commit("Render trail stops in a terminal table")
    workspace.env["OMACS_FAKE_LOG"] = str(workspace.root / "todo-requests.jsonl")
    script = Script(model=MODEL, thinking="medium", state={"todoPhases": []})
    script.prompt(PROMPT)
    script.start_assistant(delay=0.45)
    script.text("I'll track implementation and verification separately.", chars_per_second=64)

    inspect = {"content": INSPECT, "status": "in_progress"}
    flag = {"content": ADD_FLAG, "status": "pending"}
    run_cli = {"content": RUN_CLI, "status": "pending"}
    check = {"content": CHECK, "status": "pending"}

    def phases(verify, *, inspected=False):
        return [{"name": "JSON output", "tasks": [inspect | {"status": "completed"}, flag]
                 if inspected else [inspect, flag]},
                {"name": "Verify", "tasks": verify}]

    script.tool("todo", "plan-json", {"op": "init", "list": [
        {"phase": "JSON output", "items": [INSPECT, ADD_FLAG]},
        {"phase": "Verify", "items": [RUN_CLI]},
    ]}, "Set up the stop-list work in two phases.",
                details={"op": "init", "phases": phases([run_cli]), "storage": "memory"})
    excerpt = "\n".join(f"{n}:{line}" for n, line in enumerate(SOURCE.splitlines(), 1) if n >= 12)
    script.tool("read", "read-stops", {"path": FILE}, f"[{FILE}#72A1]\n{excerpt}",
                details={"totalLines": 16, "rowPrefixes": True})

    for request, edited in (("add-verification", phases([run_cli, check])),
                            ("move-verification", phases([check, run_cli]))):
        script.request("set_todos", request, phases=edited)
        script.reply("set_todos", request, {"todoPhases": edited})
    script.start_assistant(delay=2.6)
    script.tool("todo", "inspected-output", {"op": "done", "task": INSPECT},
                "Marked stop-list inspection done.", delay=0.85,
                details={"op": "done", "phases": phases([check, run_cli], inspected=True), "storage": "memory",
                         "completedTasks": [{"phase": "JSON output", "content": INSPECT}]})
    script.start_assistant(delay=0.4)
    script.text("The table renderer adds the color codes. I'll keep JSON output separate.", chars_per_second=45)
    script.finish()
    # Keep subsequent get_state replies consistent with the agent's last todo result.
    script.reply("get_state", "completed-todo-state", {
        "model": MODEL, "thinkingLevel": "medium", "sessionFile": None,
        "sessionId": "01a10000-b412-7da1-871a-7de4182f9a01",
        "isStreaming": False, "isSettled": True, "messageCount": len(script.messages),
        "todoPhases": phases([check, run_cli], inspected=True),
    })
    return script


SCENARIO = Scenario(
    project="trail-notes",
    entry=FILE,
    setup=setup,
    steps=(
        evaluate("(setq omacs-conversation-width 0.33)"),
        pause(1.1, "Start in the terminal renderer"),
        keys("C-c j c", "Open the conversation"),
        wait("""(and (eq major-mode 'omacs-composer-mode)
                     (omacs-session-startup-ready omacs-buffer-session))"""),
        evaluate("""(unless (eq (key-binding (kbd "C-c j o")) 'omacs-todos)
                      (error "C-c j o does not open todos"))"""),
        type_text(PROMPT, "Ask the agent to keep a todo list", interval=0.07),
        keys("RET", "Send the prompt"),
        wait("(= (length (omacs-session-todo-phases omacs-buffer-session)) 2)"),
        pause(1.6),
        keys("C-c j o", "Open the todo popup"),
        wait(f'''(and (eq major-mode 'omacs-todos-mode)
                      (string-search "[in progress] {INSPECT}" (buffer-string))
                      (string-search "Verify\\n  [pending] {RUN_CLI}" (buffer-string)))'''),
        evaluate('''(progn
          (dolist (pair '(("g" . revert-buffer) ("q" . +popup/quit-window) ("C-c l" . omacs-command-map)))
            (let ((actual (key-binding (kbd (car pair)))))
              (unless (eq actual (cdr pair))
                (error "Todo %s gives %S, expected %S" (car pair) actual (cdr pair)))))
          (dolist (key '("RET" "a" "A" "d" "M-p" "M-n"))
            (let ((actual (key-binding (kbd key))))
              (unless (and (functionp actual) (not (symbolp actual))
                           (eq actual (lookup-key omacs-todos-mode-map (kbd key))))
                (error "Todo %s does not resolve to its anonymous command: %S" key actual)))))'''),
        pause(2.6),
        keys("C-s", "Find the Verify phase"),
        type_text("Verify", "", interval=0.065),
        keys("RET C-a", "Put point on Verify"),
        wait("(equal (get-text-property (point) 'omacs-todo-row) '(1))"),
        keys("a", "Append a verification task"),
        wait("(minibufferp)"),
        type_text(CHECK, "Add a check for uncolored JSON", interval=0.055),
        keys("RET", "Send the edit to omp"),
        wait(f'''(and (eq major-mode 'omacs-todos-mode)
                      (string-search "{RUN_CLI}\\n  [pending] {CHECK}" (buffer-string)))'''),
        pause(1.9),
        keys("C-n C-n", "Move to the new task"),
        wait("(equal (get-text-property (point) 'omacs-todo-row) '(1 1))"),
        keys("M-p", "Move the new task up"),
        wait(f'''(and (equal (get-text-property (point) 'omacs-todo-row) '(1 0))
                      (string-search "{CHECK}\\n  [pending] {RUN_CLI}" (buffer-string)))'''),
        pause(1.45),
        wait(f'''(and (eq major-mode 'omacs-todos-mode)
                      (string-search "[done] {INSPECT}" (buffer-string))
                      (string-search "{CHECK}\\n  [pending] {RUN_CLI}" (buffer-string)))'''),
        evaluate('''(let ((sent nil) (expected nil))
          (with-temp-buffer
            (insert-file-contents (getenv "OMACS_FAKE_LOG"))
            (while (not (eobp))
              (let ((frame (json-parse-buffer)))
                (when (equal (omacs-get frame "type") "set_todos")
                  (push (omacs-get frame "phases") sent)))
              (forward-line)))
          (with-temp-buffer
            (insert-file-contents (getenv "OMACS_FAKE_FIXTURE"))
            (while (not (eobp))
              (let ((frame (omacs-get (json-parse-buffer) "frame")))
                (when (equal (omacs-get frame "type") "set_todos")
                  (push (omacs-get frame "phases") expected)))
              (forward-line)))
          (unless (and (= (length sent) (length expected) 2)
                       (omacs-session-json-equal-p (vconcat sent) (vconcat expected)))
            (error "Todo edits did not send both complete phase lists")))'''),
        pause(2.8, "The agent finishes inspection; your check stays first"),
        keys("q", "Close the todo popup"),
        wait('''(not (seq-some (lambda (window)
                       (eq (buffer-local-value 'major-mode (window-buffer window)) 'omacs-todos-mode))
                     (window-list)))'''),
        pause(1.6),
    ),
)
