# Recording omacs demos

The recorder plays a scripted `omp` session through the real omacs UI and this repository's Doom profile. Do not use a live session or captured private data. Scenario Python, Lisp, and helper commands are trusted source code; the disposable environment is not an OS security boundary.

## Run it

Use Linux with Python 3.10+, X11 Emacs and `emacsclient`, Xvfb with XTest, `libX11.so.6`, `libXtst.so.6`, Git, rsync, GNU `stdbuf`, and the Cousine font. FFmpeg needs x11grab, libx264, libwebp_anim, and libass; install `ffprobe` too. Put the sandbox executables in `/usr/local/bin`, `/usr/bin`, or `/bin`. `markdown-preview` also needs Pandoc and Emacs built with XWidgets/WebKit.

From the repository root:

```sh
packages/omacs/test/demo/record conversation
packages/omacs/test/demo/record conversation models
packages/omacs/test/demo/record --all
packages/omacs/test/demo/record --shots conversation
```

`record --all` records the top-level `scenarios/*.py` files whose names do not start with `_`, sorted by filename stem.

Video mode prints the duration and file sizes. It writes `docs/media/ID.mp4` (H.264, yuv420p, 24 fps, fast start, no audio) and `docs/media/ID.webp` (animated WebP sampled at 12 fps, looping). FFmpeg hides the pointer and puts captions in a 50 px band below the 1120×650 Emacs frame. The recorder rejects captures outside 15–60 seconds or outputs above 1,500,000 bytes without replacing the existing pair.

`--shots ID` skips video capture, encoding, and publication. It prints the directory where it saves an uncaptioned 1120×650 PNG after each step and a `steps.json` log. Use video mode to judge timing; taking screenshots adds time between steps. Both modes fail on unmet waits, Lisp evaluation errors, observed command or timer errors, or early helper exit. Normal minibuffer quits are not errors.

If the Straight cache is missing, run `make -C packages/omacs test-doom` to populate it. `sandbox.py` copies `${XDG_CACHE_HOME:-$HOME/.cache}/omacs/doom-test/repos` into a template under `${XDG_CACHE_HOME:-$HOME/.cache}/omacs/demo/` without modifying the source. Override the paths with `OMACS_DOOM_REPOS_CACHE` and `OMACS_DEMO_CACHE`, respectively. The first build for a template key runs `bin/setup` to fetch pinned Doom and any missing package data. The key includes the Doom files, `settings.el`, the omacs module filenames and autoload declarations, and the Emacs executable identity.

Each run copies the template, refreshes omacs from the working tree, and uses its own HOME, XDG directories, Xvfb display, and Emacs socket. The scratch directory defaults to `omacs-demo` under Python's system temporary directory (usually `/tmp/omacs-demo`); set `OMACS_DEMO_WORK` to override it. Keep this path short enough for the Unix socket. Sandbox shims replace `omp`, `glab`, and `systemctl`. `settings.el` is copied into the disposable Doom checkout as `local.el`; it sets 18 px Cousine and disables automatic session restore. The sandbox installs the Nerd Icons font. `startup.el` records command and timer errors and disables cursor blinking.

## Author a scenario

Create `scenarios/ID.py` and export a `Scenario` named `SCENARIO`. Use a short lowercase ID with hyphens between words. Put the scenario's helper modules and assets in `scenarios/ID/`. Use a small Git project with generic paths and identities under `~/src/PROJECT`. Do not import data from an author's home. Write captions that describe user actions.

```python
from scenario import Scenario, Script, evaluate, keys, pause, type_text, wait

PROMPT = "Where does the shipping quote get its rate?"


def setup(workspace):
    workspace.write("src/quote.py", "RATE_CENTS = 599\n")
    workspace.commit("Add a flat shipping rate")
    script = Script(thinking="medium")
    script.prompt(PROMPT)
    script.start_assistant(delay=0.25)
    script.text("I’ll check where the rate is defined.", thinking=True)
    script.tool("read", "read-quote", {"path": "src/quote.py"}, "RATE_CENTS = 599")
    script.start_assistant(delay=0.25)
    script.text("The flat rate is **$5.99**, defined in src/quote.py:1.")
    script.finish()
    return script


SCENARIO = Scenario(
    project="parcel",
    entry="src/quote.py",              # None starts without visiting a file
    setup=setup,
    steps=(
        evaluate("(setq omacs-layout 'left)"),
        pause(1, "Start in the project"),
        keys("C-c j c", "Open the conversation"),
        wait("(eq major-mode 'omacs-composer-mode)", timeout=12),
        type_text(PROMPT, "Ask about the shipping rate", interval=0.055),
        keys("RET", "Send the prompt"),
        pause(2),
    ),
)
```

Add semantic waits and enough dwell time to meet the clip duration. `Workspace` provides `root`, `home`, `project`, and a mutable `env`. `write(path, contents)` creates a project file from text or bytes and returns its path. `commit(message)` initializes Git if needed, sets a generic author on a new repository, and returns the commit ID. Call it repeatedly to seed history. `git(*args)` runs Git in the project with fixed author and committer dates and returns stripped stdout. `setup` returns a `Script` or a `Path` to a sanitized RPC JSONL fixture. Use `workspace.home` for journals and scheduler state; `Path.home()` in scenario Python returns the controller's real home.

Optional `helpers=helpers` takes a callable that receives the same workspace and yields argv sequences. The recorder starts each command in the project after Xvfb and before Emacs, with the sandbox environment. Helpers stay in the foreground; cleanup terminates their process groups. Prepare files and environment in `setup`, then wait for readiness before the first dependent action. Use explicit sandbox sockets with `emacsclient`; never bypass the shims to call a real service.

| Step | Semantics |
| --- | --- |
| `keys(sequence, label, interval=0.15)` | Send space-delimited Emacs-style key notation through XTest. Supports `C-`, `M-`, `S-`, `s-`, named keys such as `RET`, `TAB`, `SPC`, `<left>`, `<f6>`, plus shifted US keyboard punctuation. `interval` is the pause after each chord; increase it to show prefix help. Caption shows the sequence and label. |
| `type_text(text, label="Type a prompt", interval=0.054)` | Send successive US keyboard characters through the same command loop, never a buffer insertion. Newline and tab send RET and TAB, and can invoke commands. The caption shows the label, not the text. |
| `wait(predicate, timeout=12)` | Poll a Lisp expression in the selected window's buffer with emacsclient until non-nil. A timeout reports the predicate and fails the recording. Keep waits side-effect free; check the actual buffer, window, process, or data you expect. |
| `pause(seconds, label="")` | Hold long enough to read a panel or animation. If labeled, change the caption. |
| `evaluate(form)` | Evaluate a Lisp setup form in the selected window's buffer. Use this to configure a fixture or inspect state, never to invoke a command that the video purports to show a user running. |

An empty label keeps the preceding caption. Use a labeled `pause` for the opening shot. Inspect the finished clip at 900 px and check captions against the actions they describe. Emacs client calls allow up to 15 seconds; predicate polling also respects the remaining `wait` deadline.

## Script the agent

`Script(model=…, thinking="low", state=…)` supplies the RPC handshake and initial `get_state` reply; the default model is GPT-6.1 Sol. `prompt(text, request_id="prompt", **fields)` waits for a prompt RPC, then emits the user message with the given text. Use a distinct request ID for each prompt and pass it to `finish(request_id=…)`, which ends the turn and settles the session. `start_assistant(delay=…)`, `text(text, thinking=…, delay=…, chars_per_second=200)`, and `end_assistant(reason="stop")` build a delta-mode message. Call `text` repeatedly for multiple blocks. The recorder defaults `OMACS_FAKE_DELAY_SCALE` to `1`.

The demo's `omp` launcher line-buffers the replay with `stdbuf`, so each delta reaches Emacs as it is emitted rather than in batches when the pipe buffer fills.

`tool(name, call_id, args, result, details=…, effect=…, delay=0.60)` emits a successful tool call and result; it does not run the tool. It closes the assistant message, so call `start_assistant` before resuming text. Set `effect=(path, before, after)` to change a project file between tool start and result, or use `effect(path, before, after, delay=…)` directly. The path must stay inside the project and cannot traverse symlinks or `.git`. Replacement matches a literal, nonempty UTF-8 string once; `before=None` creates an absent file, and `after=None` deletes a file only if `before` matches its entire contents. For an edit preview, match the tool arguments and include result details such as `path`, `firstChangedLine`, `op`, and a numbered `diff`; see `conversation.py`.

Use `frame(kind, delay=…, **fields)`, `request(kind, request_id, gate=False, **fields)`, and `reply(command, request_id, data=…, success=True, **fields)` for other RPC types. `entry(direction, frame, delay=…, gate=…)` appends a raw entry; `write(path)` saves the fixture and returns its path. User RPCs normally gate by type; fixture IDs are remapped to live command IDs. Setup and inspection replies are templates unless you force a gate with `gate=True`. A gate generally does not validate payload fields: use a wire log and a wait when those fields matter. Replays handle inspection requests while parked on a gate or after the last frame, not in the middle of a paced burst.

- **Questions:** send `extension_ui_request` with `method="ask"` and `questions` (see [`ask.jsonl`](../doom/ask.jsonl)); then gate on `extension_ui_response` with the same widget ID before streaming again. `method="form"` and HTML are also supported (see [`host-ui-forms.jsonl`](../fixtures/host-ui-forms.jsonl)). Approvals use `method="select"` and the tool's contextual approval fields; use [`host-ui-approvals-rpc.jsonl`](../fixtures/host-ui-approvals-rpc.jsonl) for the wire shape.
- **Sub-agents:** use `subagent_lifecycle` and `subagent_progress` to associate a child with the parent `task` tool call. Use the same child ID in `subagent_event` and `get_subagent_messages`; the latter can return successive pages. See [`sub-agents.py`](scenarios/sub-agents.py) and [`recorded-subagent-events.jsonl`](../fixtures/recorded-subagent-events.jsonl).
- **Print mode:** set `workspace.env["OMACS_FAKE_PRINT_FIXTURE"]` to an absolute `.replay` path and `OMACS_FAKE_PRINT_SCALE` to `1` for pacing. Use the timed lines (`seconds<TAB>JSON`) and `@sleep` directives documented in [`fake-omp`](../fake-omp). Print mode does not use the RPC script or its file effects.

## Recorded scenarios

Each ID has an MP4 and an animated WebP in `docs/media/`. Use its Python source to change the clip.

| ID | What the clip shows | How the scenario works |
| --- | --- | --- |
| [`conversation`](scenarios/conversation.py) | Open the side-by-side conversation, send a prompt, inspect a read and an edit preview, follow a file reference, and hide the panes. | Streams thinking and Markdown. A literal edit effect changes `trailnotes/titles.py`; waits check the edited line in the code window and that the panes close. |
| [`steering`](scenarios/steering.py) | Steer a running turn, edit a queued follow-up, and interrupt through the menu to deliver both messages. | Keeps a scripted shell tool running behind gates. Publishes queue snapshots after each change and gates on `abort_and_deliver_queue` before starting the next turn. |
| [`context`](scenarios/context.py) | Accept a word suggestion, add a function and diagnostics, mention files, attach an image, and complete an `@` reference. | Installs a deterministic Flymake backend and supplies a `predict_word` reply. Copies `context/export-preview.png` into the project and includes the image in the RPC fixture. |
| [`commands`](scenarios/commands.py) | Send a quick prompt from selected code, run `/session info` and `!!git ls-files`, ask a side question, and open Magit with `/git`. | Scripts the command catalog and gates on the prompt, `bash`, and `btw` requests. The shell result is replayed; `/git` opens Magit locally. |
| [`requests`](scenarios/requests.py) | Answer a form with single and multiple choices, approve a preview command once, and deny a second command. | Emits `ask` and `select` UI requests and gates on `extension_ui_response`. Checks the answer and approval values in the wire log. |
| [`changed-files`](scenarios/changed-files.py) | Follow two edits, peek and visit from Changed Files, jump to the latest edit, and open the file in Magit. | Seeds a Git baseline. The two edit results include numbered diffs and effects that change the export code and README on disk. |
| [`review`](scenarios/review.py) | Compare the latest turn with the whole session, revert one hunk, and mark the remaining change reviewed. | Scripts two prompt gates and three edits against one Git baseline. Emacs reverts the actual README hunk; waits check the restored file and the review status. |
| [`sessions`](scenarios/sessions.py) | Start and rename a session, browse the picker, leave a draft, stop omp, and resume the saved conversation. | Seeds two journals in the sandbox and installs an `omp` shim that reports them unleased. The shim selects a separate replay with saved entries on `--resume`. |
| [`session-tree`](scenarios/session-tree.py) | Label a prompt, rewind with a summary, then branch, fork, and find the saved journals. | Seeds three journals and serves new entry and state snapshots after `navigate_tree`, `branch`, and `fork` gates. |
| [`models`](scenarios/models.py) | Pick Claude Opus, set and cycle thinking, and change the default role independently. | Supplies the picker catalog and model/thinking updates over RPC. `OMACS_FAKE_CONFIG` points to the editable role map in the sandbox. |
| [`menu`](scenarios/menu.py) | Enable automatic compaction, compact with instructions, and create a goal with a token budget. | Gates on the auto-compaction, manual compaction, and goal RPCs. Emits start/end compaction events and `goal_updated`. |
| [`sub-agents`](scenarios/sub-agents.py) | Open the roster, steer a scout, read its live transcript and task result, and visit a source link. | Links child lifecycle, progress, and report events to the parent task. Gates on steering and two `get_subagent_messages` page requests. |
| [`todos`](scenarios/todos.py) | Open the agent's plan, add and move a task, and watch an agent update preserve the revised order. | Returns phased todos from tool results, gates on two `set_todos` mutations, and supplies the final `get_state` template. |
| [`scheduled-tasks`](scenarios/scheduled-tasks.py) | Create and enable a weekday task, run it now, and watch its report arrive. | Starts a foreground scheduler daemon without systemd. The GUI waits for its heartbeat and socket; the daemon's omp shim serves the model catalog and a timed `omp -p --mode json` replay. |
| [`mr-review`](scenarios/mr-review.py) | Run a review round, visit the reported line in the worktree, draft an inline comment, and publish it. | Seeds a local bare origin and redirects Git SSH to it. `mr-review/gitlab.py` matches API calls under a lock; a structured task result supplies the review issue. |
| [`markdown-preview`](scenarios/markdown-preview.py) | Preview unsaved checklist edits, switch themes, then zoom and scroll the preview independently. | Uses the real Pandoc/WebKit pane. Evaluates DOM predicates through the xwidget callback to check rendered content, theme, and scroll position. |

## Limits

- X11, the US keyboard mapping, and standard Xvfb modifiers are assumed. Non-ASCII text can be staged in files or produced on the agent side; the driver does not switch layouts or insert through the clipboard. There is no mouse step.
- Each simultaneous recording needs disk space for a copy of the template. If two recordings publish the same ID, the last publication wins.
- A scripted tool response does not execute that tool. File effects and helper processes are explicit. The replay has strict gates rather than a general-purpose agent simulator, and scenarios must provide their own multi-session, scheduler, and merge-request data.
- FFmpeg builds without animated-WebP demuxing may show only container dimensions or report an image-data error with ffprobe. Use `webpmux -info` to inspect frame timings and loop count in that case.
