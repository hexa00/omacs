# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Switch the session's model, then set the default role's thinking level."""

import json

from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait


FILE = "trailnotes/titles.py"
MODEL = {"provider": "openai-codex", "id": "gpt-5.4", "name": "GPT-5.4",
         "contextWindow": 500000, "maxTokens": 128000, "reasoning": True}
CLAUDE = {"provider": "anthropic", "id": "claude-opus-4-6", "name": "Claude Opus 4.6",
          "contextWindow": 200000, "maxTokens": 128000, "reasoning": True}
GPT_LEVELS = ["low", "medium", "high", "xhigh"]
CLAUDE_LEVELS = ["low", "medium", "high", "max"]


def setup(workspace):
    workspace.write(FILE, '''"""Title formatting for Trail Notes."""


def normalize_title(title: str) -> str:
    """Trim the title and collapse runs of whitespace."""
    return " ".join(title.split())
''')
    workspace.commit("Normalize whitespace in note titles")
    roles = workspace.home / "model-roles.json"
    roles.write_text(json.dumps({"default": "openai-codex/gpt-5.4:medium"}), encoding="utf-8")
    workspace.env["OMACS_FAKE_CONFIG"] = str(roles)

    script = Script(model=MODEL, thinking="medium", state={"thinkingLevels": GPT_LEVELS})
    script.reply("get_model_picker", "catalog", {"total": 2, "recent": 1, "rows": [
        MODEL | {"roles": [{"role": "default", "label": "default"}], "current": True,
                 "thinking": GPT_LEVELS, "thinkingLevel": "medium"},
        CLAUDE | {"thinking": CLAUDE_LEVELS, "thinkingLevel": "medium"},
    ]})
    script.request("set_model", "switch", provider="anthropic", modelId=CLAUDE["id"], thinkingLevel="high")
    script.reply("set_model", "switch", CLAUDE)
    script.frame("config_update", model=CLAUDE, thinkingLevel="high", thinkingLevels=CLAUDE_LEVELS)
    script.request("cycle_thinking_level", "cycle")
    script.reply("cycle_thinking_level", "cycle", {"level": "max"})
    script.frame("thinking_level_changed", thinkingLevel="max")
    return script


READY = """(and (eq major-mode 'omacs-composer-mode)
                (omacs-session-startup-ready omacs-buffer-session)
                (eq (omacs-session-activity omacs-buffer-session) 'idle))"""


def header(text):
    return f'''(seq-some (lambda (window)
                   (with-current-buffer (window-buffer window)
                     (and (eq major-mode 'omacs-transcript-mode)
                          (string-search {json.dumps(text)} (omacs-transcript--header)))))
                 (window-list))'''


SCENARIO = Scenario(
    project="trail-notes",
    entry=FILE,
    setup=setup,
    steps=(
        evaluate("(setq omacs-layout 'bottom)"),
        pause(1.3, "Start in Trail Notes"),
        keys("C-c j c", "Open the project conversation"),
        wait(READY),
        wait(header("gpt-5.4:medium")),
        pause(1.5),
        keys("C-c j m", "Browse models in omp's order"),
        wait('(and (minibufferp) (string-prefix-p "Model:" (minibuffer-prompt)))'),
        pause(3.5),
        type_text("claude-opus", "Narrow the list to Claude Opus", interval=0.12),
        pause(0.9),
        keys("C-; t", "Choose this model and set its thinking level", interval=0.25),
        wait('(and (minibufferp) (string-prefix-p "Thinking level:" (minibuffer-prompt)))'),
        pause(2.6),
        type_text("high", "Select high thinking", interval=0.13),
        keys("RET", "Apply the model and thinking level"),
        wait(header("claude-opus-4-6:high")),
        pause(3.1),
        keys("C-c j t", "Cycle to the next thinking level"),
        wait(header("claude-opus-4-6:max")),
        pause(2.7),
        keys("C-c j c", "Return to the project file"),
        wait(f'(and buffer-file-name (string-suffix-p "/{FILE}" buffer-file-name))'),
        keys("C-c j . A", "Open the models and roles list"),
        wait("""(and (eq major-mode 'omacs-models-mode)
                     (eq (tabulated-list-get-id) 'session))"""),
        pause(3.4),
        keys("n t", "Set the default role's thinking level"),
        wait('(and (minibufferp) (string-prefix-p "Thinking level:" (minibuffer-prompt)))'),
        pause(1.6),
        type_text("high", "Select high for the default role", interval=0.13),
        keys("RET", "Save the role without changing this session"),
        wait("""(and (eq major-mode 'omacs-models-mode)
                     (string-match-p "default +openai-codex/gpt-5.4 +high +configured" (buffer-string))
                     (string-match-p "session +anthropic/claude-opus-4-6 +max +this session only" (buffer-string)))"""),
        pause(4.5),
    ),
)
