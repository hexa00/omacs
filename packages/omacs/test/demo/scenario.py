# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Scenario steps, disposable project fixtures, and timed omp RPC scripts."""

from dataclasses import dataclass
import json
from pathlib import Path
import re
import subprocess


@dataclass(frozen=True)
class Step:
    kind: str
    value: str | float
    label: str = ""
    interval: float = 0


def keys(sequence, label, *, interval=0.15):
    return Step("keys", sequence, label, interval)


def type_text(text, label="Type a prompt", *, interval=0.054):
    return Step("type", text, label, interval)


def wait(predicate, *, timeout=12):
    return Step("wait", predicate, interval=timeout)


def pause(seconds, label=""):
    return Step("pause", seconds, label)


def evaluate(form):
    return Step("eval", form)


@dataclass(frozen=True)
class Scenario:
    project: str
    entry: str | None
    setup: object
    steps: tuple
    helpers: object = None


@dataclass
class Workspace:
    root: Path
    env: dict
    project: Path

    @property
    def home(self):
        return Path(self.env["HOME"])

    def write(self, name, contents):
        target = (self.project / name).resolve()
        if not target.is_relative_to(self.project):
            raise ValueError(f"Project fixture escapes project: {name}")
        target.parent.mkdir(parents=True, exist_ok=True)
        if isinstance(contents, str):
            target.write_text(contents, encoding="utf-8")
        else:
            target.write_bytes(contents)
        return target

    def git(self, *args):
        date = "2026-01-15T12:00:00Z"
        env = self.env | {"GIT_AUTHOR_DATE": date, "GIT_COMMITTER_DATE": date}
        return subprocess.check_output(["git", *args], text=True, cwd=self.project, env=env).strip()

    def commit(self, message):
        if not (self.project / ".git").exists():
            self.git("init", "--initial-branch=main")
            self.git("config", "user.name", "Mira Chen")
            self.git("config", "user.email", "mira@example.org")
        self.git("add", "--all")
        self.git("commit", "-m", message)
        return self.git("rev-parse", "HEAD")


MODEL = {"provider": "openai-codex", "id": "gpt-6.1-sol", "name": "GPT-6.1 Sol",
         "contextWindow": 500000, "maxTokens": 128000, "reasoning": True}


class Script:
    """Build JSONL in the same timed in/out format as the RPC test fixtures."""

    def __init__(self, *, model=None, thinking="low", state=None):
        self.model = model or MODEL
        self.thinking = thinking
        self.entries = []
        self.time = 0.0
        self.message_number = 0
        self.pending = None
        self.messages = []
        self.frame("ready", protocolVersion=1, supportedProtocolVersions=[1, 2],
                   maxFrameBytes=1048576, maxReassembledFrameBytes=67108864,
                   supportsBashExcludeFromContext=True)
        self.reply("get_state", "initial-state", {
            "model": self.model, "thinkingLevel": thinking,
            "sessionId": "01a10000-b412-7da1-871a-7de4182f9a01", "sessionFile": None,
            "isStreaming": False, "isSettled": True, "messageCount": 0,
        } | (state or {}))

    def entry(self, direction, frame, *, delay=0, gate=False):
        if delay < 0:
            raise ValueError("A replay delay cannot be negative")
        self.time += delay
        entry = {"t": round(self.time, 4), "dir": direction, "frame": frame}
        if gate:
            entry["gate"] = True
        self.entries.append(entry)

    def frame(self, kind, *, delay=0, **fields):
        self.entry("in", {"type": kind, **fields}, delay=delay)

    def request(self, kind, request_id, *, gate=False, **fields):
        self.entry("out", {"type": kind, "id": request_id, **fields}, gate=gate)

    def reply(self, command, request_id, data=None, *, success=True, **fields):
        self.frame("response", command=command, id=request_id, success=success,
                   data={} if data is None else data, **fields)

    def prompt(self, text, *, request_id="prompt", **fields):
        self.request("prompt", request_id, **fields)
        self.reply("prompt", request_id)
        self.frame("agent_start", delay=0.12)
        self.frame("turn_start")
        self.message_number += 1
        mid = f"message-{self.message_number}"
        user = {"role": "user", "content": text}
        self.messages = [user]
        self.frame("message_start", messageId=mid, message=user)
        self.frame("message_end", messageId=mid, message=user)

    def start_assistant(self, *, delay=0):
        if self.pending is not None:
            raise ValueError("Previous assistant message is still open")
        self.message_number += 1
        self.pending = []
        self.frame("message_start", delay=delay, messageId=f"message-{self.message_number}",
                   message={"role": "assistant", "content": []})

    def update(self, event, *, delay=0, **fields):
        if self.pending is None:
            raise ValueError("Start an assistant message before streaming")
        self.frame("message_update", delay=delay, messageId=f"message-{self.message_number}",
                   message={"role": "assistant"},
                   assistantMessageEvent={"type": event, "contentIndex": len(self.pending), **fields})

    def text(self, text, *, thinking=False, delay=0, chars_per_second=200):
        kind = "thinking" if thinking else "text"
        self.update(f"{kind}_start", delay=delay, block={"type": kind, kind: ""})
        # Small bursts like a provider stream; roughly 50 tokens/sec at the default.
        chunks = re.findall(r".{1,12}", text, re.DOTALL)
        for chunk in chunks:
            self.update(f"{kind}_delta", delay=len(chunk) / chars_per_second, delta=chunk)
        block = {"type": kind, kind: text}
        self.update(f"{kind}_end", content=text, block=block)
        self.pending.append(block)

    def effect(self, path, before, after, *, delay=0):
        self.entry("effect", {"path": path, "before": before, "after": after}, delay=delay)

    def tool(self, name, call_id, args, result, *, details=None, effect=None, delay=0.60):
        if self.pending is None:
            self.start_assistant()
        empty = {"type": "toolCall", "id": call_id, "name": name, "arguments": {}}
        block = empty | {"arguments": args}
        self.update("toolcall_start", block=empty)
        self.update("toolcall_delta", delay=0.14, delta=json.dumps(args, ensure_ascii=False))
        self.update("toolcall_end", toolCall=block)
        self.pending.append(block)
        self.end_assistant(reason="toolUse")
        self.frame("tool_execution_start", toolCallId=call_id, toolName=name, args=args)
        if effect is not None:
            self.effect(*effect, delay=delay / 2)
            delay /= 2
        content = [{"type": "text", "text": result}]
        self.frame("tool_execution_end", delay=delay, toolCallId=call_id, toolName=name,
                   result={"content": content, "details": details or {}}, isError=False)
        self.message_number += 1
        message = {"role": "toolResult", "toolCallId": call_id, "toolName": name,
                   "content": content, "details": details or {}, "isError": False}
        self.frame("message_end", messageId=f"message-{self.message_number}", message=message)
        self.messages.append(message)

    def end_assistant(self, *, reason="stop"):
        if self.pending is None:
            raise ValueError("No open assistant message")
        message = {"role": "assistant", "content": self.pending, "model": self.model["id"],
                   "provider": self.model["provider"], "stopReason": reason}
        self.frame("message_end", messageId=f"message-{self.message_number}", message=message)
        self.messages.append(message)
        self.pending = None

    def finish(self, *, request_id="prompt"):
        if self.pending is not None:
            self.end_assistant()
        self.frame("turn_end", message=self.messages[-1])
        self.frame("agent_end", messages=self.messages, isTerminal=True)
        self.frame("prompt_result", id=request_id, agentInvoked=True, status="completed",
                   sessionSettled=True)
        self.frame("session_settled")

    def write(self, path):
        with path.open("w", encoding="utf-8") as output:
            for entry in self.entries:
                print(json.dumps(entry, ensure_ascii=False, separators=(",", ":")), file=output)
        return path