# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Create a weekly release digest and watch a run started on demand."""

import json
import os

from scenarios.conversation import MODEL
from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait

TITLE = "Release digest"
SELECTOR = f"{MODEL['provider']}/{MODEL['id']}"
PROMPT = "Read CHANGES.md and summarize the changes for the next release."
CHANGES = """# Unreleased

- Add a water refill map to the trail index.
- Correct the mile markers on Lakeside Loop.
"""
REPORT = (
    "* Release digest\n",
    "- Added a water refill map to the trail index.\n",
    "- Corrected the mile markers on Lakeside Loop.\n",
)
CONFIG = """(setq omacs-sched-directory "~/org/scheduled/"
      omacs-sched-state-directory "~/org/scheduler-state/"
      omacs-sched-host "local"
      omacs-sched-omp-program (expand-file-name "~/bin/omp"))"""


def setup(workspace):
    workspace.write("CHANGES.md", CHANGES)
    workspace.commit("Update the trail index and route distances")
    (workspace.home / "org/scheduled").mkdir(parents=True)
    (workspace.home / "org/scheduler-state").mkdir(mode=0o700)
    (workspace.home / "bin").mkdir()
    (workspace.root / "daemon-emacs").mkdir()

    catalog = {"models": [{"selector": SELECTOR, "name": MODEL["name"],
                           "thinking": ["low", "medium", "high"]}]}
    omp = workspace.home / "bin/omp"
    omp.write_text("#!/bin/sh\n"
                   'if [ "$1" = models ] && [ "$2" = --json ]; then\n'
                   f"    printf '%s\\n' '{json.dumps(catalog)}'\n"
                   "    exit 0\n"
                   "fi\n"
                   'exec "${OMACS_DEMO_TEST_DIR:?}/fake-omp" "$@"\n', encoding="utf-8")
    omp.chmod(0o700)

    (workspace.root / "scheduler.el").write_text(
        ";;; scheduler.el --- Headless demo scheduler  -*- lexical-binding: t; -*-\n"
        "(setq native-comp-jit-compilation nil)\n"
        f"(add-to-list 'load-path {json.dumps(str(workspace.root / 'checkout/packages/omacs'))})\n"
        f"{CONFIG}\n(require 'omacs-sched-daemon)\n(omacs-sched-daemon-main)\n", encoding="utf-8")

    fixture = workspace.root / "release-digest.replay"
    with fixture.open("w", encoding="utf-8") as output:
        def frame(delay, kind, **fields):
            print(f"{delay}\t{json.dumps({'type': kind, **fields})}", file=output)

        frame(0, "session", id="c521a2ea-36fb-4c7d-bd38-5aa55a1e72dd")
        frame(0.8, "tool_execution_start", toolName="read", args={"path": "CHANGES.md"})
        frame(0.8, "tool_execution_end", toolName="read", isError=False,
              result={"content": [{"type": "text", "text": CHANGES}]})
        for delay, text in zip((1.2, 2.0, 1.5), REPORT):
            frame(delay, "message_update", assistantMessageEvent={"type": "text_delta", "delta": text})
        frame(1.2, "message_end", message={"role": "assistant", "provider": MODEL["provider"],
                                          "model": MODEL["id"], "stopReason": "stop",
                                          "content": [{"type": "text", "text": "".join(REPORT)}],
                                          "usage": {"totalTokens": 1932, "input": 1860, "output": 72,
                                                    "cost": {"total": 0.012}}})
        frame(0, "agent_end", isTerminal=True)
    workspace.env.update(OMACS_FAKE_PRINT_FIXTURE=str(fixture), OMACS_FAKE_PRINT_SCALE="1", TZ="UTC")
    return Script(model=MODEL, thinking="low")


def helpers(workspace):
    yield ["env", "-u", "DISPLAY", "-u", "WAYLAND_DISPLAY", "emacs", "-Q",
           "--fg-daemon=omacs-sched-demo", "--init-directory", workspace.root / "daemon-emacs",
           "-l", workspace.root / "scheduler.el"]


def assert_bindings(bindings):
    """Check effective keys in the live buffer before recording the next action."""
    pairs = " ".join(f'({json.dumps(key)} . {name})' for key, name in bindings.items())
    return evaluate(f"""(dolist (entry '({pairs}))
      (let* ((key (car entry)) (expected (cdr entry)) (actual (key-binding (kbd key))))
        (unless (pcase expected
                  ('omacs-command-map
                   (and (or (eq actual expected) (and (keymapp actual) (memq expected (cdr actual))))
                        (eq (key-binding (kbd (concat key " s"))) 'omacs-sched)))
                  ('weekday (and (commandp actual) (string-prefix-p "transient:omacs-sched-edit--schedule-popup::"
                                                                   (symbol-name actual))))
                  (_ (eq actual expected)))
          (error "%s in %s: expected %s, got %S" key major-mode expected actual))))""")


LIST_KEYS = {
    "C-c l": "omacs-command-map", "C-c j s": "omacs-sched", "c": "omacs-sched-edit-new",
    "e": "omacs-sched--edit-at-point", "RET": "omacs-sched--view-at-point", "r": "omacs-sched-run-task",
    "k": "omacs-sched-abort-task", "t": "omacs-sched-toggle-task", "d": "omacs-sched-delete-task",
    "o": "omacs-sched-open-conversation", "g": "omacs-sched--refresh", "s": "tabulated-list-sort",
    "n": "next-line", "p": "previous-line", "?": "omacs-sched--help", "q": "quit-window",
}
EDIT_KEYS = {"C-c C-c": "omacs-sched-edit--save", "C-c C-k": "omacs-sched-edit--cancel",
             "C-c C-s": "omacs-sched-set-schedule", "C-c C-t": "omacs-sched-set-thinking"}
VIEW_KEYS = {
    "C-c l": "omacs-command-map", "n": "omacs-sched-view--next", "p": "omacs-sched-view--previous",
    "e": "omacs-sched-view--edit", "r": "omacs-sched-view--run-now", "k": "omacs-sched-view--abort",
    "d": "omacs-sched-view--delete", "o": "omacs-sched-view--conversation", "f": "omacs-sched-view--visit",
    "g": "omacs-sched-view--recompose", "q": "omacs-sched-view--quit",
    "C-c C-c": "omacs-sched-view--ctrl-c-ctrl-c", "TAB": "org-cycle", "S-TAB": "org-shifttab",
}


def contains(text):
    return f'(save-excursion (goto-char (point-min)) (search-forward {json.dumps(text)} nil t))'


def audit_remaining_schedule_kinds():
    """Check suffixes that are hidden in the recorded weekly preview."""
    if not os.environ.get("OMACS_DEMO_SCHED_KEY_AUDIT"):
        return ()
    return (
        keys("k", "Select monthly"),
        assert_bindings({"m": "omacs-sched-edit--read-month-day"}),
        keys("k", "Select interval"),
        assert_bindings({"n": "omacs-sched-edit--read-count", "u": "omacs-sched-edit--read-unit"}),
        keys("k", "Select cron"),
        assert_bindings({"f": "omacs-sched-edit--read-cron"}),
        keys("k k k k", "Return to weekly"),
    )


SCENARIO = Scenario(
    project="trail-notes",
    entry="CHANGES.md",
    setup=setup,
    helpers=helpers,
    steps=(
        evaluate(f"(progn (require 'omacs-sched) {CONFIG})"),
        wait('''(let ((heartbeat (omacs-sched-store-read-heartbeat)))
                   (and (eq (omacs-sched-store-heartbeat-status heartbeat) 'up)
                        (file-exists-p (plist-get heartbeat :socket))))'''),
        pause(1.1, "Start with the project changelog"),
        keys("C-c j s", "Open scheduled tasks"),
        wait("(eq major-mode 'omacs-sched-mode)"),
        assert_bindings(LIST_KEYS),
        keys("c", "Create a scheduled task"),
        type_text(TITLE, "Name the task", interval=0.055),
        keys("RET", "Confirm the task title"),
        wait('(and (active-minibuffer-window) (string-prefix-p "Model" (minibuffer-prompt)))'),
        type_text(SELECTOR, f"Choose {MODEL['name']}", interval=0.045),
        keys("RET", "Confirm the model"),
        wait('(and (active-minibuffer-window) (string-prefix-p "Thinking level" (minibuffer-prompt)))'),
        type_text("low", "Choose the thinking level", interval=0.10),
        keys("RET", "Confirm low thinking"),
        wait(f"(and omacs-sched-edit-mode {contains(SELECTOR + ':low')}"
             f" {contains(':ENABLED: no')} {contains(':SCHEDULE: manual')}"
             f" {contains(':DIRECTORY: ~/src/trail-notes')})"),
        assert_bindings(EDIT_KEYS),
        pause(1.4),
        type_text(PROMPT, "Write the task prompt", interval=0.05),
        keys("C-c C-s", "Open the schedule helper"),
        assert_bindings({"k": "omacs-sched-edit--cycle-kind", "RET": "omacs-sched-edit--apply-schedule",
                         "q": "transient-quit-one"}),
        keys("k", "Choose a schedule kind"),
        assert_bindings({"d": "omacs-sched-edit--read-date"}),
        keys("k", "Cycle through schedule kinds"),
        assert_bindings({"t": "omacs-sched-edit--read-clock"}),
        keys("k", "Select the weekly schedule"),
        assert_bindings(dict.fromkeys("1234567", "weekday")),
        *audit_remaining_schedule_kinds(),
        pause(2.0),
        keys("RET", "Apply weekday mornings at 09:00"),
        wait(contains(":SCHEDULE: cron 0 9 * * 1-5")),
        keys("C-c C-c", "Validate and save the task"),
        wait(f"(and (eq major-mode 'omacs-sched-mode) (tabulated-list-get-id)"
             f" {contains(TITLE)} {contains('disabled')})"),
        pause(1.1),
        keys("t", "Enable the schedule"),
        wait(f"(and (tabulated-list-get-id) {contains('new')})"),
        pause(1.4),
        keys("RET", "Open the task view"),
        wait(f"(and omacs-sched-view-mode buffer-read-only {contains('Next:')} {contains(PROMPT)})"),
        assert_bindings(VIEW_KEYS),
        pause(1.4),
        keys("r", "Run now without waiting for the next slot"),
        wait(contains(" · running")),
        keys("n", "Move to the live run"),
        wait('(looking-at-p "[*] Run ")'),
        wait(contains("Added a water refill map")),
        wait(contains(" · ok")),
        wait(contains("Corrected the mile markers")),
        pause(3.5, "Read the completed report"),
    ),
)
