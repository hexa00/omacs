# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Use the menu to change a session setting, compact context, and set a goal."""

import json

from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait


FILE = "trailnotes/export.py"
MODEL = {"provider": "openai-codex", "id": "gpt-5.4", "name": "GPT-5.4",
         "contextWindow": 500000, "maxTokens": 128000, "reasoning": True}
PROMPT = "How does the export show missing distances?"
REPLY = "It shows “Distance unknown”. Recorded distances keep their decimals in kilometres."
INSTRUCTIONS = "Keep the distance rules."
OBJECTIVE = "Cover missing trail distances"
BUDGET = 10000


def setup(workspace):
    workspace.write(FILE, '''"""Format measurements in a trail note."""


def distance_label(km: float | None) -> str:
    """Format a distance for export."""
    if km is None:
        return "Distance unknown"
    return f"{km:g} km"
''')
    workspace.commit("Format trail distances for note exports")
    script = Script(model=MODEL, thinking="medium",
                    state={"autoCompactionEnabled": False, "slowModeSupported": True})
    script.prompt(PROMPT)
    script.start_assistant(delay=0.35)
    script.text(REPLY, chars_per_second=94)
    script.finish()
    script.request("set_auto_compaction", "auto-compact", enabled=True)
    script.reply("set_auto_compaction", "auto-compact")
    script.request("compact", "compact-now", customInstructions=INSTRUCTIONS)
    script.frame("manual_compaction_start")
    script.frame("manual_compaction_end", delay=2.25, aborted=False)
    script.reply("compact", "compact-now")
    goal = {"status": "active", "objective": OBJECTIVE, "tokensUsed": 0, "tokenBudget": BUDGET}
    script.request("goal", "new-goal", op="create", objective=OBJECTIVE, token_budget=BUDGET)
    script.frame("goal_updated", state={"goal": goal})
    script.reply("goal", "new-goal", {"goal": goal, "state": {"goal": goal}})
    return script


def prompt(label):
    return f'(and (minibufferp) (string-search {json.dumps(label)} (minibuffer-prompt)))'


def menu_label(label, *, visible=False):
    check = "(pos-visible-in-window-p (match-beginning 0) window)" if visible else "t"
    return f'''(when-let* ((buffer (get-buffer " *transient*"))
                            (window (get-buffer-window buffer)))
                 (with-current-buffer buffer
                   (save-excursion
                     (goto-char (point-min))
                     (and (search-forward {json.dumps(label)} nil t) {check}))))'''


SCENARIO = Scenario(
    project="trail-notes",
    entry=FILE,
    setup=setup,
    steps=(
        evaluate("(setq omacs-layout 'here)"),
        pause(1.2, "Start in Trail Notes"),
        keys("C-c j c", "Open the project conversation"),
        wait("""(and (eq major-mode 'omacs-composer-mode)
                     (omacs-session-startup-ready omacs-buffer-session)
                     (eq (omacs-session-activity omacs-buffer-session) 'idle))"""),
        type_text(PROMPT, "Ask about missing trail distances", interval=0.068),
        keys("RET", "Send the question"),
        wait("""(and (eq (omacs-session-activity omacs-buffer-session) 'idle)
                     (seq-some (lambda (window)
                       (with-current-buffer (window-buffer window)
                         (and (eq major-mode 'omacs-transcript-mode)
                              (string-search \"keep their decimals\" (buffer-string)))))
                       (window-list)))"""),
        keys("C-c C-o M-<", "Focus the transcript"),
        wait("(eq major-mode 'omacs-transcript-mode)"),
        pause(1.8),
        keys("?", "Open the omacs menu"),
        wait(menu_label("Auto compact: off")),
        pause(2.8),
        keys("C-v", "Scroll to the session settings"),
        wait(menu_label("Auto compact: off", visible=True)),
        pause(2.5),
        keys("7", "Enable automatic compaction"),
        wait("(eq t (omacs-session-auto-compaction-enabled omacs-buffer-session))"),
        keys("C-c j .", "Reopen the menu and confirm the setting"),
        wait(menu_label("Auto compact: on")),
        keys("C-v", "Reveal the new compaction setting"),
        wait(menu_label("Auto compact: on", visible=True)),
        pause(2.8),
        keys("C-M-v", "Return to the top of the menu"),
        wait(menu_label("p Compact", visible=True)),
        keys("p", "Compact the conversation now"),
        wait(prompt("Compaction instructions (optional):")),
        type_text(INSTRUCTIONS, "Tell omp what to keep in the summary", interval=0.10),
        keys("RET", "Start compaction"),
        wait('(string-search "Compacting conversation" (buffer-string))'),
        wait('(string-search "Compaction finished" (buffer-string))'),
        pause(3.1),
        keys("? G", "Open the session goal controls"),
        wait(prompt("Goal:")),
        pause(2),
        type_text("Create", "Choose Create", interval=0.10),
        keys("RET", "Create a goal"),
        wait(prompt("Goal objective:")),
        type_text(OBJECTIVE, "Enter the objective", interval=0.09),
        keys("RET", "Set the objective"),
        wait(prompt("Goal token budget")),
        type_text(str(BUDGET), "Set a 10,000-token budget", interval=0.13),
        keys("RET", "Start tracking the goal"),
        wait('(string-search "Goal active 0/10000" (omacs-transcript--header))'),
        pause(4.4),
    ),
)
