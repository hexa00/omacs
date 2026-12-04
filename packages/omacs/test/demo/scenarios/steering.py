# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Steer a running turn, revise a follow-up, then deliver the queue."""

import json

from scenario import Scenario, Script, keys, pause, type_text, wait

MODEL = {"provider": "openai-codex", "id": "gpt-5.4", "name": "GPT-5.4",
         "contextWindow": 500000, "maxTokens": 128000, "reasoning": True}
CLI = r'''"""Capture a note from the command line."""

import argparse
from pathlib import Path


def main() -> None:
    parser = argparse.ArgumentParser(prog="trail-notes")
    parser.add_argument("title", help="Title of the note")
    parser.add_argument("body", help="Text of the note")
    args = parser.parse_args()

    title = args.title.strip()
    if not title:
        parser.error("Title cannot be blank")

    with Path("notes.md").open("a", encoding="utf-8") as output:
        output.write(f"## {title}\n\n{args.body}\n\n")


if __name__ == "__main__":
    main()
'''

PROMPT = "Check how the CLI handles empty titles."
STEER = "Focus on whitespace-only titles."
FOLLOW_UP = "Draft a changelog entry."
ADDITION = " for blank titles."
REVISED = FOLLOW_UP[:-1] + ADDITION
TOOL = "run-cli"
REPLY = (
    "Whitespace-only titles are rejected after trimming.\n\n"
    "**Changelog:** Report an error when a note title contains only whitespace."
)


def queue(script, steering=(), follow_up=()):
    script.frame("queue_update", steering=steering, followUp=follow_up, liveSteered=0)


def queued_prompt(script, kind, request_id, text, steering, follow_up):
    script.request(kind, request_id, message=text)
    queue(script, steering, follow_up)
    script.reply(kind, request_id)


def setup(workspace):
    workspace.write("trailnotes/cli.py", CLI)
    workspace.write("trailnotes/__init__.py", "")
    workspace.commit("Add a command to capture a trail note")
    script = Script(model=MODEL, thinking="medium")
    script.prompt(PROMPT)
    script.start_assistant(delay=0.4)
    script.text("I'll check the CLI's title validation.", chars_per_second=62)
    args = {"command": "python -m trailnotes.cli '   ' 'Creek crossing'"}
    empty = {"type": "toolCall", "id": TOOL, "name": "bash", "arguments": {}}
    call = empty | {"arguments": args}
    script.update("toolcall_start", delay=0.30, block=empty)
    script.update("toolcall_delta", delay=0.20, delta=json.dumps(args))
    script.update("toolcall_end", toolCall=call)
    script.pending.append(call)
    script.end_assistant(reason="toolUse")
    script.frame("tool_execution_start", toolName="bash", toolCallId=TOOL, args=args)

    queued_prompt(script, "steer", "steer", STEER, (STEER,), ())
    queued_prompt(script, "follow_up", "follow-up", FOLLOW_UP, (STEER,), (FOLLOW_UP,))
    script.request("remove_queued_message", "edit-follow-up", queue="followUp", message=FOLLOW_UP)
    queue(script, (STEER,))
    script.reply("remove_queued_message", "edit-follow-up", {"removed": True})
    queued_prompt(script, "follow_up", "revised", REVISED, (STEER,), (REVISED,))

    script.request("abort_and_deliver_queue", "deliver")
    result = {"content": [{"type": "text", "text": "Command aborted"}], "details": {}}
    script.frame("tool_execution_end", toolName="bash", toolCallId=TOOL, result=result, isError=True)
    tool_message = {"role": "toolResult", "toolName": "bash", "toolCallId": TOOL,
                    **result, "isError": True}
    script.frame("message_end", messageId="tool-result", message=tool_message)
    script.messages.append(tool_message)
    script.frame("turn_end", message=script.messages[-2], toolResults=[tool_message])
    script.reply("abort_and_deliver_queue", "deliver", {"aborted": True})
    queue(script)
    script.frame("agent_end", messages=script.messages, isTerminal=False)
    script.frame("agent_start", delay=0.55)
    script.frame("prompt_result", id="prompt", agentInvoked=True, status="aborted", sessionSettled=False)
    script.frame("turn_start")
    script.messages = []
    for index, text in enumerate((STEER, REVISED), 1):
        user = {"role": "user", "content": text}
        script.frame("message_start", messageId=f"delivered-{index}", message=user)
        script.frame("message_end", messageId=f"delivered-{index}", message=user)
        script.messages.append(user)
    script.start_assistant(delay=1.3)
    script.text(REPLY, chars_per_second=50)
    script.finish(request_id="revised")
    return script


def queue_is(steering=(), follow_up=()):
    def vector(items):
        return "[" + " ".join(json.dumps(item) for item in items) + "]"

    return f'''(and (equal (vconcat (omacs-session-queue-steering omacs-buffer-session))
                          {vector(steering)})
                    (equal (vconcat (omacs-session-queue-follow-up omacs-buffer-session))
                          {vector(follow_up)}))'''


def transcript_has(text, *, user=False):
    kind = (
        "(when-let* ((element (omacs-transcript-element-at))) (eq (omacs-element-kind element) 'user))"
        if user else "t"
    )
    return f'''(with-current-buffer (omacs-transcript-buffer omacs-buffer-session)
                   (save-excursion (goto-char (point-max))
                     (and (search-backward {json.dumps(text)} nil t) {kind})))'''


def tool_is(status):
    return f'''(when-let* ((call (omacs-session-tool-call omacs-buffer-session "{TOOL}")))
                 (eq (omacs-tool-call-status call) '{status}))'''


SCENARIO = Scenario(
    project="trail-notes",
    entry="trailnotes/cli.py",
    setup=setup,
    steps=(
        keys("C-c j c", "Open the conversation"),
        wait("""(and (eq major-mode 'omacs-composer-mode)
                     (omacs-session-startup-ready omacs-buffer-session)
                     (eq (omacs-session-activity omacs-buffer-session) 'idle))"""),
        pause(1.4),
        keys("C-x 1", "Make room for the queue"),
        wait("""(and (eq major-mode 'omacs-composer-mode)
                     (= (length (window-list nil 'nomini)) 2)
                     (eq (window-parameter (selected-window) 'omacs--layout) 'here))"""),
        pause(0.8),
        type_text(PROMPT, "Ask about empty titles", interval=0.077),
        keys("RET", "Send the prompt"),
        wait(f"""(and (eq (omacs-session-activity omacs-buffer-session) 'working)
                     {tool_is("running")})"""),
        pause(1.7),
        type_text(STEER, "Write a correction", interval=0.073),
        keys("RET", "Steer the running turn"),
        wait(queue_is((STEER,))),
        wait(transcript_has(STEER)),
        pause(1.8),
        type_text(FOLLOW_UP, "Write a follow-up", interval=0.080),
        keys("S-RET", "Queue the follow-up"),
        wait(queue_is((STEER,), (FOLLOW_UP,))),
        wait(transcript_has(FOLLOW_UP)),
        pause(2.2),
        keys("C-c C-u", "Bring the follow-up back into the draft"),
        wait(queue_is((STEER,))),
        wait(f'(equal (buffer-string) {json.dumps(FOLLOW_UP)})'),
        pause(1.4),
        keys("M-> DEL", "Revise the follow-up"),
        type_text(ADDITION, "", interval=0.075),
        keys("S-RET", "Queue the revised follow-up"),
        wait(queue_is((STEER,), (REVISED,))),
        wait(transcript_has(REVISED)),
        pause(2.0),
        keys("C-c j .", "Open the menu"),
        wait("(eq (key-binding (kbd \"Q\")) 'omacs-menu--suffix-omacs-deliver-queue)"),
        pause(2.1),
        keys("Q", "Interrupt and deliver the queue"),
        wait(queue_is()),
        wait(tool_is("aborted")),
        wait(transcript_has(REVISED, user=True)),
        wait(transcript_has(STEER, user=True)),
        wait(transcript_has("Report an error when a note title contains only whitespace.")),
        wait("(eq (omacs-session-activity omacs-buffer-session) 'idle)"),
        pause(4.4),
    ),
)
