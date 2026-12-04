# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Watch a scout trace the stop order and open the source from its report."""

import json

from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait

FILE = "trailnotes/stops.py"
MODEL = {"provider": "openai-codex", "id": "gpt-5.4", "name": "GPT-5.4",
         "contextWindow": 500000, "maxTokens": 128000, "reasoning": True}
SOURCE = '''"""List the stops along a route."""

from dataclasses import dataclass
from typing import Iterable


@dataclass(frozen=True)
class Stop:
    name: str
    distance_km: float


def list_stops(stops: Iterable[Stop]) -> str:
    """Show each stop with its distance from the trailhead."""
    rows = list(stops)
    if not rows:
        return "No stops recorded."
    rows.sort(key=lambda stop: stop.name)
    return "\\n".join(f"{stop.name}  {stop.distance_km:g} km" for stop in rows)
'''
PROMPT = "Ask a scout why lowercase stop names sort last. Leave the files unchanged."
ASSIGNMENT = "Trace the sort order for trail-notes stops. Leave the files unchanged."
STEER = "Check whether it sorts by the displayed stop name."
REPORT = ("The list sorts by the raw stop name. Use `name.casefold()` at "
          f"[the sort key]({FILE}:18) to compare names without case.")
CHILD = "SortScout"
TASK = "task-stop-order"


def bindings(*pairs):
    """Check the effective bindings in the selected Doom buffer."""
    forms = " ".join(f'({json.dumps(key)} . {command})' for key, command in pairs)
    return evaluate(f"""(dolist (pair '({forms}))
        (let ((actual (key-binding (kbd (car pair)))))
          (unless (eq actual (cdr pair))
            (error "%s: %s gives %S, expected %S" major-mode (car pair) actual (cdr pair)))))""")


def setup(workspace):
    workspace.write(FILE, SOURCE)
    workspace.commit("Show trail stops with distances")
    script = Script(model=MODEL, thinking="medium")
    script.prompt(PROMPT)
    script.start_assistant(delay=0.55)
    script.text("I'll ask a scout to trace how the stop names are ordered.", chars_per_second=62)
    task = {"tasks": [{"name": CHILD, "agent": "scout", "task": ASSIGNMENT,
                       "solutionSpace": "Trace the existing ordering"}]}
    block = {"type": "toolCall", "id": TASK, "name": "task", "arguments": task}
    script.update("toolcall_start", block=block | {"arguments": {}})
    script.update("toolcall_end", toolCall=block)
    script.pending.append(block)
    script.end_assistant(reason="toolUse")
    script.frame("tool_execution_start", toolCallId=TASK, toolName="task", args=task)

    parent = {"agent": "scout", "index": 0, "parentToolCallId": TASK}
    running = {"id": CHILD, "status": "running", "resolvedModel": "openai-codex/gpt-5.4:low",
               "toolCount": 1, "tokens": 614, "cost": 0.0015,
               "currentTool": "read", "currentToolArgs": FILE}
    script.frame("subagent_lifecycle", payload=parent | {"id": CHILD, "status": "started"})
    script.frame("subagent_progress", payload=parent | {"progress": running})
    script.request("steer_subagent", "steer-scout", subagentId=CHILD, message=STEER)
    script.reply("steer_subagent", "steer-scout")

    read_id = "read-stops"
    read_block = {"type": "toolCall", "id": read_id, "name": "read", "arguments": {"path": FILE}}
    read_assistant = {"role": "assistant", "content": [read_block], "stopReason": "toolUse",
                      "model": MODEL["id"], "provider": MODEL["provider"]}
    excerpt = "\n".join(f"{n}:{line}" for n, line in enumerate(SOURCE.splitlines(), 1) if n >= 13)
    read_result = {"role": "toolResult", "toolCallId": read_id, "toolName": "read",
                   "content": [{"type": "text", "text": f"[{FILE}#72A1]\n{excerpt}"}],
                   "details": {"totalLines": 19, "rowPrefixes": True}, "isError": False}
    report = {"role": "assistant", "content": [{"type": "text", "text": REPORT}],
              "stopReason": "stop", "model": MODEL["id"], "provider": MODEL["provider"]}
    messages = [{"role": "user", "content": ASSIGNMENT}, read_assistant, read_result]
    script.request("get_subagent_messages", "first-page", gate=True, subagentId=CHILD)
    script.reply("get_subagent_messages", "first-page",
                 {"nextByte": 1400, "fromByte": 0, "reset": False, "messages": messages})
    script.request("get_subagent_messages", "report-page", gate=True, subagentId=CHILD, fromByte=1400)
    script.reply("get_subagent_messages", "report-page",
                 {"nextByte": 1800, "fromByte": 1400, "reset": False, "messages": [report]}, delay=2.2)
    script.request("get_subagent_messages", "final-page", subagentId=CHILD, fromByte=1800)
    script.reply("get_subagent_messages", "final-page",
                 {"nextByte": 1800, "fromByte": 1800, "reset": False, "messages": []})

    script.frame("subagent_event", payload={"id": CHILD, "event": {"type": "message_end", "message": report}})
    completed = running | {"status": "completed", "tokens": 843, "cost": 0.0021,
                           "currentTool": None, "currentToolArgs": None,
                           "recentOutput": ["Traced the stop-name sort"]}
    script.frame("subagent_progress", payload=parent | {"progress": completed})
    script.frame("subagent_lifecycle", payload=parent | {"id": CHILD, "status": "completed"})
    details = {"progress": [completed | {"agent": "scout", "index": 0}]}
    result = {"content": [{"type": "text", "text": "The scout traced the stop-name sort."}],
              "details": details}
    script.frame("tool_execution_end", toolCallId=TASK, toolName="task", result=result, isError=False)
    task_result = {"role": "toolResult", "toolCallId": TASK, "toolName": "task", "isError": False, **result}
    script.frame("message_end", message=task_result)
    script.messages.append(task_result)
    script.start_assistant(delay=0.35)
    script.text("The scout found the ordering in the stop-name sort.", chars_per_second=48)
    script.finish()
    return script


SCENARIO = Scenario(
    project="trail-notes",
    entry=FILE,
    setup=setup,
    steps=(
        evaluate('''(progn (set-frame-font (font-spec :family "Cousine" :size 14) t)
                           (setq omacs-conversation-width 0.31))'''),
        pause(1.4, "Start in the stop list"),
        keys("C-c j c", "Open the conversation"),
        wait("""(and (eq major-mode 'omacs-composer-mode)
                     (omacs-session-startup-ready omacs-buffer-session))"""),
        bindings(("C-c j g", "omacs-agents"), ("C-c j o", "omacs-todos")),
        type_text(PROMPT, "Ask a scout to trace the sort", interval=0.06),
        keys("RET", "Send the prompt"),
        wait(f'(omacs-session-tool-call omacs-buffer-session "{TASK}")'),
        pause(1.8),
        keys("C-c j g", "Open the sub-agent roster"),
        wait(f'''(and (eq major-mode 'omacs-agents-mode)
                      (equal (tabulated-list-get-id) "{CHILD}")
                      (equal (aref (tabulated-list-get-entry) 2) "running")
                      (equal (aref (tabulated-list-get-entry) 5) "$0.0015")
                      (equal (aref (tabulated-list-get-entry) 6) "openai-codex/gpt-5.4:low"))'''),
        bindings(("RET", "omacs-agents--visit"), ("s", "omacs-agents--steer"),
                 ("K", "omacs-agents--cancel"), ("q", "+popup/quit-window"), ("n", "next-line"),
                 ("p", "previous-line"), ("g", "revert-buffer"), ("C-c l", "omacs-command-map")),
        pause(2.4),
        keys("s", "Steer the running scout"),
        wait("(minibufferp)"),
        type_text(STEER, "Ask the scout to check the displayed name", interval=0.055),
        keys("RET", "Send the scout a message"),
        wait(f'''(and (eq major-mode 'omacs-agents-mode)
                      (equal (current-message) "Steered {CHILD}"))'''),
        pause(1.2),
        keys("RET", "Open the scout's transcript"),
        wait('''(and (eq major-mode 'omacs-agents-transcript-mode)
                     (omacs-code-window-p (selected-window))
                     (string-search "read" (buffer-string))
                     (eq (omacs-agent-status (omacs-agents--view-child omacs-agents--view)) 'running))'''),
        bindings(("g", "omacs-agents-refresh"), ("q", "quit-window"),
                 ("n", "omacs-transcript-next-turn"), ("p", "omacs-transcript-previous-turn"),
                 ("M-n", "omacs-transcript-next-card"), ("M-p", "omacs-transcript-previous-card"),
                 ("TAB", "omacs-transcript-toggle-fold"), ("<backtab>", "omacs-transcript-toggle-all-folds"),
                 ("RET", "omacs-transcript-activate"), ("C-u", "universal-argument"),
                 ("o", "omacs-peek"), ("=", "omacs-transcript-review"), ("w", "omacs-copy"),
                 ("i", "omacs-goto-composer"), ("C-c C-o", "omacs-goto-composer"),
                 ("C-c C-r", "omacs-respond"), ("C-c C-k", "omacs-interrupt"),
                 ("?", "omacs-menu"), ("C-c l", "omacs-command-map")),
        pause(0.6, "Watch the scout's transcript update"),
        wait('''(and (string-search "The list sorts" (buffer-string))
                     (eq (omacs-agent-status (omacs-agents--view-child omacs-agents--view)) 'completed))'''),
        pause(2.6),
        keys("S-TAB", "Open the scout's read result"),
        wait('''(not (omacs-element-folded (gethash "read-stops" omacs-transcript--tools)))'''),
        pause(1.5),
        keys("i", "Return to the composer"),
        wait("(eq major-mode 'omacs-composer-mode)"),
        keys("C-c C-o", "Move into the main transcript"),
        wait("(eq major-mode 'omacs-transcript-mode)"),
        keys("M-> M-p", "Move to the task card"),
        wait(f'(eq (omacs-transcript-element-at) (gethash "{TASK}" omacs-transcript--tools))'),
        keys("TAB", "Expand the task card and read the scout's report"),
        wait('''(and (not (omacs-element-folded (omacs-transcript-element-at)))
                     (string-search "the sort key" (buffer-string)))'''),
        pause(2.2),
        keys("C-s", "Find the source link"),
        type_text("the sort key", "", interval=0.05),
        keys("RET C-b", "Put point on the link"),
        wait("(eq (get-text-property (point) 'omacs-line) 18)"),
        keys("RET", "Open the sort key in the code window"),
        wait(f'''(and buffer-file-name (string-suffix-p "/{FILE}" buffer-file-name)
                     (= (line-number-at-pos) 18)
                     (omacs-code-window-p (selected-window)))'''),
        pause(3.1),
    ),
)
