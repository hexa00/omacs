# omacs

[![tests](https://github.com/hexa00/omacs/actions/workflows/test.yml/badge.svg?branch=master)](https://github.com/hexa00/omacs/actions/workflows/test.yml)
[![lint](https://github.com/hexa00/omacs/actions/workflows/lint.yml/badge.svg?branch=master)](https://github.com/hexa00/omacs/actions/workflows/lint.yml)
[![window tests](https://github.com/hexa00/omacs/actions/workflows/windows.yml/badge.svg?branch=master)](https://github.com/hexa00/omacs/actions/workflows/windows.yml)
[![doom tests](https://github.com/hexa00/omacs/actions/workflows/doom.yml/badge.svg?branch=master)](https://github.com/hexa00/omacs/actions/workflows/doom.yml)

omacs is an Emacs frontend for the
[oh-my-pi](https://github.com/can1357/oh-my-pi) coding agent (`omp`). It
talks to `omp` over RPC and shows each project's conversation as a transcript
and a composer beside your code. The agent's edits, questions, sub-agents and
todos appear in ordinary Emacs buffers with keys of their own.

The repository holds the omacs package, a Doom Emacs module that wires it
into Doom, and the Doom configuration the package is developed in. The
package also runs in plain Emacs.

[Workflows](#workflows) ·
[Keybindings](#keybindings) ·
[Requirements](#requirements) ·
[Installation](#installation) ·
[Configuration](#configuration) ·
[Development](#development) ·
[License](#license)

## Workflows

Each section describes one workflow and shows it in a short clip; click a
clip for its MP4. The keys are those of the supplied Doom configuration,
where `C-c j` is the prefix of the omacs command map.

| Workflow | Starts with |
| --- | --- |
| [Talk to the agent beside your code](#talk-to-the-agent-beside-your-code) | `C-c j c` |
| [Steer a running turn](#steer-a-running-turn) | `RET` or `S-RET` in the composer, `C-g` |
| [Give the agent context](#give-the-agent-context) | `C-c j a`, `C-c j b`, `C-c j f`, `C-c j e`, `C-c j i` |
| [Quick prompts, slash commands, shell commands and side questions](#quick-prompts-slash-commands-shell-commands-and-side-questions) | `C-c j q`, `C-c j /`, `C-c j !`, `C-c j ?` |
| [Answer questions and approve tool calls](#answer-questions-and-approve-tool-calls) | `C-c j RET`, `C-c j y`, `C-c j N` |
| [Track what the agent changed](#track-what-the-agent-changed) | `C-c j l`, `C-c j j`, `C-c j F` |
| [Review changes](#review-changes) | `C-c j d` |
| [Start, resume and stop sessions](#start-resume-and-stop-sessions) | `C-c j n`, `C-c j r`, `C-c j x` |
| [Rewind, branch and fork in the session tree](#rewind-branch-and-fork-in-the-session-tree) | `C-c j h` |
| [Choose models and thinking levels](#choose-models-and-thinking-levels) | `C-c j m`, `C-c j t` |
| [The menu and session settings](#the-menu-and-session-settings) | `C-c j .` |
| [Watch sub-agents](#watch-sub-agents) | `C-c j g` |
| [Edit the todo list](#edit-the-todo-list) | `C-c j o` |
| [Run tasks on a schedule](#run-tasks-on-a-schedule) | `C-c j s` |
| [Review GitLab merge requests](#review-gitlab-merge-requests) | `C-c j v`, `C-c j V` |
| [Preview Markdown live](#preview-markdown-live) | `C-c l p` |

### Talk to the agent beside your code

Open a transcript and a composer beside your files. Send a prompt and watch
omp's reply and tool calls arrive in the transcript.

[![Open the composer next to a Python file, send a prompt, watch a read and an edit stream in, and jump to the changed line](docs/media/conversation.webp)](docs/media/conversation.mp4)

`C-c j c` opens the project's current conversation or selects its composer. From
either view it hides the pair; `q` also hides it from the transcript. omacs
finds the root with `project.el` or Doom's project lookup, falling back to the
buffer's working directory. It starts omp there on first use; see
[Start, resume and stop sessions](#start-resume-and-stop-sessions) for startup
options and switching.

Set `omacs-layout` to `left`, `right`, `bottom`, or `here`. `C-c j C` puts the
pair in the selected window; hiding it restores the code. In Lisp,
`omacs-show-conversation` displays the pair and keeps focus. With Doom popups,
`C-x o` cycles code windows or exits the pair. `C-x p` cycles popups, entering
the transcript first. `C-x 1` closes other code windows or maximizes the pair.
`` C-` `` (`M-x +popup/toggle`) toggles popups. `C-c j c` repairs the pair.

In the composer, `RET` sends the draft, `C-j` inserts a newline, and `C-c C-o`
switches views. omacs offers to save modified project files before sending.
Hiding the pair keeps your draft. Browse project prompt history with `M-p` and
`M-n`, or search it with `M-r`. Enable `omacs-composer-predict-word` for inline
suggestions as you pause. `M-<right>` inserts the visible suggestion.

The transcript marks prompts with a bar and streams replies with Markdown
styling, syntax highlighting for short fenced code blocks, and inline images
when Emacs can display them. The header shows activity and, as space allows,
the working directory, model, thinking level, and context use. The optional
mode-line segment counts working sessions and sessions with requests.
`C-c j T` folds or unfolds thinking blocks across transcripts.

Read, search, edit, shell, and other tool cards show what ran and its status.
`TAB` on a card heading folds or opens it; `S-TAB` folds or opens all cards.
Within an open body these keys move between buttons. A folded edit can show
a short diff. Use `RET` on the expansion button to show omitted output.

Use `n`/`p` to move by prompt, `M-n`/`M-p` by tool or request card, `w` to
copy source, and `g` to refresh from omp. Use **Load earlier turns** at the
top of a resumed transcript. `RET` follows links: `trailnotes/titles.py:6`
or `trailnotes/titles.py#L6` visits line 6; ranges open at their first line.
omacs prefers a code window already showing the file, then the most recently
used code window, and tries a split if needed. Use `o` to peek without moving
focus and `C-u RET` to visit a file in the selected window.

### Steer a running turn

Send a correction for the current response or queue a separate request to run
after it. The transcript shows what omp still has queued.

[![Steer a running turn, edit a queued follow-up, and deliver it from the menu](docs/media/steering.webp)](docs/media/steering.mp4)

While omp is working, `RET` in the composer queues a steering message for the
current run. `S-RET`, `C-RET`, or `M-RET` queues a follow-up for after the run.
When omp is idle, either send action starts a prompt. The composer header
shows what the send keys do in the current state.

The queue at the bottom of the transcript lists steering and follow-ups. Use
the row buttons to edit or remove a pending message, or **steer now** to move a
follow-up into the steering queue. In the composer, `C-c C-u` returns the newest
follow-up to the draft, or the newest pending steering message if there are no
follow-ups. Use `C-c j . z` to pick a queued message from the minibuffer.
Narrow transcript windows can shorten queue previews.

Use **deliver now** in the footer or `C-c j . Q` to interrupt the current run
and deliver the queue. Use `C-c j . u` to ask omp to continue, delivering
queued input if it has any. Empty `RET` leaves the queue alone.

Use `C-c j k`, or `C-c C-k` in either view, to interrupt. Interrupting a running
turn returns pending messages to the front of the draft. `C-g` in either view
also interrupts by default, unless a region or an earlier quit handler takes
the key; in code buffers it quits normally. Set `omacs-quit-interrupts` to `nil`
to keep ordinary quit in the conversation. To interrupt and start a turn with
the draft as the replacement prompt, use `C-c j . I`.

In the menu (`C-c j .`), `3` sets steering delivery and `4` sets follow-up
delivery. Each toggles between `one-at-a-time` and `all` (deliver one queued
message at each opportunity or send the batch together). `5` toggles interrupt
mode between `immediate` and `wait` (let a running tool finish).

### Give the agent context

Add code excerpts, file references, diagnostics and images to a draft before
sending it.

[![Add code, diagnostics and an export preview to a draft](docs/media/context.webp)](docs/media/context.mp4)

With a session open, use these commands from a project buffer to add context
at the end of its draft:

| Key | What it adds |
| --- | --- |
| `C-c j a` | The active region or the defun at point, in a fenced block labeled with the source and inclusive line range. |
| `C-c j b` | An `@path` mention of the current buffer's file. With the editor bridge enabled, you can choose a read-only link to a modified buffer's unsaved text. |
| `C-c j f` | An `@path` mention of a file you pick. |
| `C-c j e` | Flycheck or Flymake diagnostics at point as `path:line: message` lines. Use `C-u C-c j e` for the whole buffer. |

Type `@` and part of a path in the composer, then press `TAB` to complete a
project file name. Completion adds quotes for names with spaces, as in
`@"examples/weekend hikes.md"`. Paths are relative to the session's working
directory. When you send the prompt, omp resolves these mentions and includes
file contents from disk in the agent's context, subject to its size limits.

Use `C-c j i` to attach an image file or `C-u C-c j i` to attach an image from
the clipboard. In the composer, `M-x yank-media` also attaches clipboard
images, and `C-c C-a` opens a picker for files, images and removal of existing
images. Attachments appear by name in the composer header. On send, omacs
sends images up to `omacs-inline-image-max-bytes` inline (512 KiB by default).
For a larger image, it writes a temporary file and sends a mention of it.

`TAB` also completes slash commands and their listed subcommands. The composer
disables dictionary completion by default. With Doom's Corfu integration,
`RET` accepts a selected completion candidate; if none is selected, `RET`
sends the draft. Enable `omacs-composer-predict-word` for omp's optional inline
word suggestions and use `M-<right>` to accept a suggestion.

The read-only editor bridge also lets the agent query open project files,
diagnostics, and the selection or current line in the last-used project code
window. Set `omacs-host-enabled` to `nil` to disable these built-in tools.

### Quick prompts, slash commands, shell commands and side questions

Send a one-line prompt from the minibuffer, run an omp or shell command, or
ask a question in a separate window.

[![Send a quick prompt, run commands and get a side answer](docs/media/commands.webp)](docs/media/commands.mp4)

From a project buffer, `C-c j q` reads one line in the minibuffer and includes
any active region as a fenced excerpt. A quick prompt starts a session if
needed. Send a prose prompt without opening the conversation or using its
current draft. If the session has stopped, omacs appends the prompt and any
excerpt to the draft and offers to restart.

`C-c j /` opens the live session's slash-command catalog from omp. With an
empty draft, choose a command that takes arguments to insert it with a
trailing space. A command with no arguments runs without sending or replacing
the draft. Start a draft with `/` and press `TAB` to complete a command name
or its first subcommand. If `/git` is absent from omp's catalog, send it from
the composer to open Magit for the session's directory when Magit is installed.
Some terminal-only commands give an explanation in the echo area.

`C-c j !` reads a shell command for omp to run in the session. In the composer,
start the draft with `!` and send it to run a shell command. Expand its
transcript card with `TAB` to see the output. Use `!!` in either input to keep
output out of model context while still showing it in the transcript. This
form requires omp to advertise support; otherwise omacs leaves it unsent.

`C-c j ?` reads a side question for a live session. omp answers using the
session's model and context, and streams the answer into a separate window.
The question and answer stay out of the main conversation. Enter an empty
question to read earlier answers, or press `C-c j ?` again while a question
runs to return to it. Use `C-c C-k` in the side window to cancel the question
or `q` to close the window.

### Answer questions and approve tool calls

Answer the agent's questions and decide whether a tool can run. The transcript
shows each pending request on its own card or on the tool card it belongs to.

[![An ask form opens beside the code; the user fills it in, approves a preview command once, and denies a second command](docs/media/requests.webp)](docs/media/requests.mp4)

An `ask` form can group several questions. Each offers a single choice or
several checkboxes, and an Other field accepts your own answer. Use `TAB` and
`S-TAB` to move between controls, `RET` to select or toggle a choice, and
`C-c C-c` or the Submit button to send the answers together. `C-c C-k` or the
Cancel button asks for confirmation. Confirm to cancel without sending
answers. Cancelling an HTML `ask` form also aborts that run.

omp asks for permission before a tool runs when its approval policy requires
it. Set `omacs-approval-mode` to pass a mode such as `always-ask` when omacs
starts omp; `nil` keeps omp's setting. Use the card's buttons or press
`C-c j y` to let the first tool awaiting approval run once. Use `C-u C-c j y`
to choose from its offered labels, or `C-c j N` to deny it.

`C-c j RET` opens the oldest request in the current session. `C-c C-r` does
the same in the transcript or composer. Add `C-u` to pick a request. Press
`RET` on a card button to use it. Extensions can also open a choice or text
prompt in the minibuffer, offer Yes and No buttons, or open a text editor.
In that editor, `C-c C-c` sends the text and `C-c C-k` cancels the request.

A question form opens below the code, beside the conversation when it is
visible. It takes the cursor if you're in the transcript or composer that
asked. In a code window the cursor stays put, and the echo area tells you how
to answer. If you hide the form, it stays pending. While another question
form is visible or you're in another omacs popup, the new form waits on
its card.

The transcript header counts open requests. `M-x omacs-modeline-mode` toggles
the mode-line counts of working and waiting sessions. Use
`omacs-notify-function` to notify you of a request when the transcript is
hidden or its frame lacks focus. A timed request shows a countdown on its
card. When it expires, the card shows the reason and any open form or editor
becomes read-only. omacs sends no answer.

### Track what the agent changed

Open Changed Files to see which files the agent touched in the current session
and jump to its edits while you work.

[![Follow the agent's edits, then peek at a file from Changed Files and jump to the latest edit](docs/media/changed-files.webp)](docs/media/changed-files.mp4)

Press `C-c j l` to open the list. Each row has a change code (`A` added, `M`
modified, `D` deleted, `R` renamed, `?` no tool result), then File, Change,
Edits, Turn, Agent, and Status. Change shows known line counts or a binary
file's size. Turn and Agent describe the latest edit. Status can show
`reviewed`, `edited since`, or `conflict`.

Press `RET` on a row to visit its latest edit, `C-u RET` to open it in this
window, or `o` to peek without moving focus. For a deleted file, omacs opens a
read-only buffer with the last copy it knows about, if available. Use `=` for
the file's session diff, `D` for all files in the session, or `E` to compare
with the session baseline in Ediff. `M` marks the file reviewed, `g` refreshes
the list and clears unseen-edit counts, and `q` closes it. With Doom's
`:tools magit` enabled, `G` opens Magit status and jumps to the file's change
when it finds one. See [Review changes](#review-changes) for how `R` reverts a
file.

omacs tries to snapshot the file on disk when an edit tool first names its path.
`omacs-baseline-max-file-bytes` limits each snapshot (1 MiB by default), and
`omacs-baseline-max-total-bytes` limits their total per session (64 MiB). If
omacs cannot capture a snapshot in time or within those limits, it can use
original text from the tool result or try Git `HEAD`. It keeps reporting edits
when it cannot recover the original contents. In that case a file can appear
as added even if it already existed.

Press `C-c j j` for the latest recorded edit, or `C-u C-c j j` to open it in the
selected window. Press `C-c j F` to follow edits in the current session. While
its transcript is visible, omacs shows edited files in a code window without
moving focus. Set `omacs-follow` to `t` to enable follow for new sessions.

### Review changes

Review the agent's edits as a read-only diff. Keep the changes you want and
revert individual hunks or whole files on disk.

[![Compare the latest turn with the whole session, revert a hunk on disk, and mark a file reviewed](docs/media/review.webp)](docs/media/review.mp4)

Press `C-c j d` for the latest turn or `C-u C-c j d` for the whole session.
In the main transcript, press `=` on a turn to review that turn. On an `edit`
or `write` card, `=` reviews that tool call. If the card shows a proposed edit
awaiting approval, its review shows the proposal before it goes to disk.

A turn or session diff starts just before the first recorded edit to each file
in that scope. A session diff compares against the file on disk, as does a turn
diff when no later turn edited that file. An older turn uses the baseline of the
next turn that changed the file. A tool-call diff uses the result of that call
when available. The review warns when a Git baseline may include your own
uncommitted changes or the disk side includes changes since the agent's edit.
Binary entries show byte sizes and hashes when available.

Use `n` and `p` to move by hunk, `N` and `P` to move by file, and `RET` to visit
source. To keep an edit, leave it on disk. `M` records the file's current disk
contents as reviewed. To reject a hunk whose newer side is the current file on
disk, press `u` and confirm. Reopen the review to see the updated diff. From
Changed Files, `R` restores the whole file to its session baseline after
confirmation: it can restore a deleted file, move a safely recorded rename back,
or remove a file omacs saw being created. Reverts protect unsaved buffers and
require a usable baseline. Use Magit to choose changes to undo when a whole-file
revert has only a Git baseline. These actions are local and send no reply to the
agent. For pending approvals, see
[Answer questions and approve tool calls](#answer-questions-and-approve-tool-calls).

If the agent changes a file with unsaved edits in Emacs, omacs preserves your
buffer and flags a conflict. Open the omacs menu with `C-c j .` and press `R`
(**Resolve conflict**), or run `M-x omacs-resolve-conflict`. Ediff compares your
unsaved buffer with the current file on disk so you can reconcile them yourself.

### Start, resume and stop sessions

An omacs session pairs an omp process with a conversation journal. A project
can have several sessions; its code buffers use the one you showed last.

[![A new conversation runs beside the code, then its named journal reopens from the resume picker](docs/media/sessions.webp)](docs/media/sessions.mp4)

Use `C-c j n` for a new conversation and `C-u C-c j n` for a separate
process. Without the prefix, omacs reuses the current process when it can.
When a project has no current conversation, `omacs-start-behavior` lets
omacs start fresh (`new`), resume the latest journal (`continue`), or ask
(`ask`). Set `omacs-sessions-directory` to tell the picker where to look.

Use `C-c j r` to pick a live, stopped, or saved session for this project.
The picker shows names or prompt previews, age, size, and status when known.
`C-u C-c j r` includes other projects and adds their paths. With Doom's
Vertico module, use `C-;` on a candidate for Embark actions: show (`o`),
rename (`r`), stop (`s`), or copy its journal path (`w`).

`C-c j x` stops the process and leaves the journal on disk and your draft
in the stopped composer. Use `M-x omacs-restart-session` there to start omp
again without sending the draft. Picking the saved journal opens the same
history with a fresh composer; picking a stopped session still listed under
Stopped shows its existing views.

omacs names a conversation from its first prompt by default
(`omacs-auto-name-sessions`). Use `C-c j . S` to rename a live session. Use
`C-c j . X` to export HTML; leave the path blank for omp's default. The
transcript offers a link to open the exported file in a browser.

With Doom workspaces, each conversation joins its starting workspace and
any workspace where you show it. The supplied Doom configuration restores
saved workspaces, files, and conversation layouts on startup. It can reopen
the last conversation on its own via `omacs-reopen-last-session` if no
conversation has opened. On restore, omacs skips conversations recorded as
open by another Emacs or leased by another omp. The saved layout excludes
unsent drafts. Set `my/session-auto-resume` to `nil` in `local.el` to turn off
automatic restore; `C-c q l` reloads the Doom session by hand.

Set `omacs-idle-timeout` to stop hidden, idle sessions with no draft after a
delay in seconds. `M-x omacs-modeline-mode` shows counts of working sessions
and sessions waiting for you; the Doom modeline module enables it for you.
Set `omacs-notify-function` to handle requests or completed turns when the
conversation is hidden or its frame lacks focus.

### Rewind, branch and fork in the session tree

The session tree shows the conversation's paths so you can return to an
earlier point or carry part of its history into a new journal.

[![The tree labels a prompt, rewinds to revise it, and opens separate branch and fork journals](docs/media/session-tree.webp)](docs/media/session-tree.mp4)

Use `C-c j h` to open the tree. It shows indented prompt previews, labels in
brackets, and the `Current leaf` marker. Move to an entry to act on it. Use
`g` to refresh and `q` to close the window. Use `L` to label an entry; submit
an empty label to clear it.

Use `RET` to rewind within the same journal. On a prompt, this moves the
current path to before that prompt and puts its text at the front of the
composer. The old path remains in the tree. Answer yes to carry a summary
of the abandoned path into the rewound conversation.

Use `B` to branch before an entry into a new journal. Branching from a prompt
puts its text in the composer so you can revise it. Use `F` on an idle session
to fork through the selected entry, including that entry. Branch and fork
switch the running process to the new journal and keep the original on disk.
Rewind, branch, and fork leave project files unchanged.

The menu (`C-c j .`) also offers rewind (`W`), branch (`B`), fork (`K`),
and label (`J`). Use it on a prompt in the transcript to act on that prompt,
or elsewhere in the conversation to pick a prompt.

### Choose models and thinking levels

Switch models and thinking levels in a running conversation, or choose the
models omp uses for its named roles.

[![Switch models and edit a role's thinking level](docs/media/models.webp)](docs/media/models.mp4)

Press `C-c j m` to open the model picker. It keeps omp's order, with recent
models first and the rest grouped by provider in completion UIs that show
headings. Candidates use `provider/model`, with an `@role` prefix for role
shortcuts. Annotations show the model name, provider, role assignments
(including automatic ones), thinking levels, and flags for the current model
and models that are over the context limit. Long annotations can be clipped.

Press `RET` to select the candidate. Use `C-u C-c j m` to also choose a
thinking level when the candidate offers one. In Doom with Vertico and Embark,
use `C-; o` on a candidate to select it or `C-; t` to also ask for a level.

In the menu, `M` advances through omp's model cycle and `E` asks for a thinking
level supported by the current model. Press `C-c j t` or menu `t` to cycle
levels. The transcript header shows the model and level when space permits.
Menu `1` toggles fast mode; `2` toggles slow mode and appears only when omp
reports support for the current model.

Menu `A` opens the models list. A role is a named model assignment in omp.
Roles include `default`, `smol`, and assignments for sub-agents. The list
shows the session row and the roles omp reports or has configured, along
with their models, thinking levels where known, and sources. On a row, `RET`
selects a model and asks for a level if offered, `t` changes only the level,
and `k` clears a global role assignment. Changes to the session row stay in
that session. Role changes go to omp's global `config.yml`; running omp
processes that use that configuration reload it. A project override can take
precedence.

Set `omacs-default-model` and `omacs-default-thinking` to pass defaults when
omacs launches omp. Both default to `nil`, which leaves the choice to omp.

### The menu and session settings

Open the omacs menu to see conversation commands and settings in one place.
Menu commands use the buffer and session from which you open it.

[![Toggle auto-compaction, compact context, and set a goal](docs/media/menu.webp)](docs/media/menu.mp4)

Press `C-c j .` from code or `?` in the transcript. The menu groups commands
under Conversation, Context, Files, Model, Session, Agents, and Requests.
Press the key next to an action. The menu shows current toggle values; some
actions appear only when available, such as `K` for forking an idle session.
If the menu extends past its window, scroll with `C-v` and `C-M-v`.

Use `p` to ask omp to compact earlier context. Enter optional instructions or
press `RET` on an empty prompt. The transcript reports the outcome and shows
a foldable summary when omp supplies one. Use `6` to toggle automatic retry
and `7` to toggle automatic compaction. If the current setting is unknown, the
menu command asks whether to enable or disable it.

Use `G` to show, create, pause, resume, or drop the session's goal. When you
create a goal, enter an objective and an optional token budget. The transcript
header shows the goal status and tokens used against the budget when space
permits. To let omp continue toward a goal automatically over RPC, include
`rpc` in omp's `goal.continuationModes` setting.

Use `L` to choose a provider and start its browser login flow. Follow the
provider's instructions and any request in the transcript. Providers that
require secret input need the omp terminal UI. Use `O` to pick a provider and
remove one stored account. The account picker marks the active account; other
credentials can keep the provider authenticated after logout.

### Watch sub-agents

When omp's main agent delegates an assignment with its `task` tool, the
sub-agent has its own transcript. Watch its progress while the main conversation
stays in view.

[![Open the roster, steer a running scout, and visit the source line in its report](docs/media/sub-agents.webp)](docs/media/sub-agents.mp4)

Press `C-c j g` to open the session's roster (`omacs-agents-mode`). It lists
children omacs knows about, including finished ones. The columns show ID, agent
type, status, tool count, tokens, cost, model and latest activity. The model
and dollar cost appear when omp supplies them. Widen the roster window if
the columns on the right are clipped. On a running child's row, press `s`
to send it a message or `K` to cancel it after confirmation. Both commands
target that child. Press `q` to close the roster.

Press `RET` on a row to open its transcript in a code window. The transcript
(`omacs-agents-transcript-mode`) updates while the child runs and the window is
visible. Press `TAB` to expand a card, `g` to reread the transcript from the
beginning, or `q` to close it. Reading new transcript data requires a running
parent session.

In the main transcript, press `TAB` on the `task` card to see the children,
their progress and any reports. Press `RET` on a child's name to open its
transcript, or on a file link in a report to open the referenced source in a
code window. The `omacs-subagent-subscription` option controls the data omp
sends when a session starts. Keep the default, `events`, for child tool events
and reports from completed assistant messages; `progress` requests progress
without those events, and `off` turns off the subscription.

### Edit the todo list

The agent can use omp's `todo` tool to track tasks grouped into phases. You can
watch the list change and edit the same list from Emacs.

[![Open the todo popup, add and reorder a verification task, and watch the agent complete a task](docs/media/todos.webp)](docs/media/todos.mp4)

Press `C-c j o` to open the todo popup (`omacs-todos-mode`). It shows each
phase, its tasks and their states, with any details or notes. The popup updates
when omp reports a new list, even during a turn.

Press `A` to add a phase, or put point on a phase or one of its tasks and press
`a` to append a pending task to that phase. On a task, press `RET` to choose
Pending, In progress, Done or Abandoned. Press `M-p` or `M-n` to move a phase or
to reorder a task within its phase. Press `d` to remove a task or an entire
phase with its tasks, after confirmation. Press `q` to close the popup.

Edits require a running session. omacs sends each edit to omp as soon as you
finish its prompt, or when you press a move key. The popup shows the new list
after omp acknowledges the edit. If omp changes the list while you answer an
edit prompt, select the row again before retrying.

### Run tasks on a schedule

A headless Emacs runs one unattended `omp` per run, even when your Emacs
is closed. The store holds one Org file per task and one per run.

[![Set a weekday schedule and watch a run started on demand](docs/media/scheduled-tasks.webp)](docs/media/scheduled-tasks.mp4)

Install the systemd user service with `M-x omacs-sched-install-service` as
shown in [Installation](#installation). Open the task list with `C-c j s`.
Press `c` to name a task and pick a model and, when supported, a thinking
level. The editor starts at `* Prompt` in a disabled, manual definition.

Write the prompt under `* Prompt`; keep your own notes under `* Notes`. The
property drawer sets `SCHEDULE`, `ENABLED`, `MODEL`, the working `DIRECTORY`,
`APPROVAL`, `MAX_TIME` (such as `20m`) and `MAX_COST` in US dollars. Runs
have your user permissions and nobody to approve requests. The default
`yolo` approval mode permits all tool tiers, subject to your omp rules.

Use `C-c C-s` to preview upcoming times and `RET` to apply the rule, or edit
`SCHEDULE` directly. Use `manual`, `once 2027-01-04 09:00`,
`cron 0 9 * * 1-5` (weekdays at 09:00), or `every 2h from 2027-01-04 09:00`.
Times use the host's local zone unless you set `ZONE`. `C-c C-t` changes a
model's thinking level; `C-c C-c` validates and saves, and `C-c C-k` cancels.

In the list, `e` edits, `t` toggles scheduling, and `r` requests a run now
even if the task is disabled or suspended. `k` confirms an abort or takes
a task out of the queue. `d` confirms deletion and purges local run files,
keeping the omp sessions. `RET` opens the read-only view with live output.
On a run there, `f` visits its Org file and `o` resumes its finished local
conversation if the session file exists. The list's `o` picks the newest
finished run. The clip sets a weekday schedule and starts a run with `r`.

`new` means no recorded run, `invalid` a definition error, and `queued`
waiting for capacity. `ok` means omp answered; `denied` flags tool refusals
in an otherwise `ok` run. `timeout` and `budget` mark run limits; `aborted`
marks a user stop, `interrupted` a daemon stop or recovery, and `failed`
another failure. By default, $10 in recorded daily spend blocks scheduled
starts and three consecutive scheduled failures suspend the task. Missed
slots are skipped by default; `CATCH_UP: once` can run the latest one. The
view shows the latest dropped slot and reason.

Store buffers and views restore Org's confirmations for source blocks and
`elisp:` or `shell:` links. Treat the output as untrusted. Use
`M-x omacs-sched-doctor` for diagnostics or `M-x omacs-sched-restart-daemon` to
reload updated code.

### Review GitLab merge requests

Review a GitLab merge request (MR) in a read-only Org document beside its code.
The review agent records findings in rounds; you decide which to send to GitLab.

[![Open a merge request from the list, run a review round, follow a finding to the code, and preview and send an inline comment](docs/media/mr-review.webp)](docs/media/mr-review.mp4)

From a local clone or a linked worktree, press `C-c j v` to list the project's
open MRs. Move to a row with `n` or `p` and open it with `RET`. Use `t` to
toggle GitLab drafts and `m` to show MRs that name you as reviewer or assignee.
From anywhere, `C-c j V` accepts `GROUP/PROJECT!IID` or the MR URL. Use
`!IID` or `IID` for the current project.

With Doom workspaces enabled, each review opens in its own workspace with the
Org document, a code window, the transcript and the composer. `r` runs a round.
Use `n` and `p` to unfold findings and bring their lines into view. Read the
explanation and follow the walkthrough's code links. `=` opens the diff at the
issue's hunk; `D` opens the full diff. Use `s` to skip an issue or undo a skip.

Use `c` to request a comment for one issue (`C-u c` to add an instruction) or
`C` for every open issue. Use `e` to write or edit the Markdown. In the editor,
`C-c C-c` stores the draft and `C-c C-k` abandons the edit.

In the document, `v` previews one comment and `V` previews all drafts, or
those in the active region. Check the rendered body and where GitLab will
place it: on the diff or as a general comment. Press `C-c C-c` in the
preview, then confirm the destination and account to send.

After new commits arrive, use `U` to update the worktree and `r` to review
again. The reviewer checks prior findings against the new code, reads their
GitLab replies and adds new findings. `g` reloads the document and GitLab
threads and restores the layout. `q` leaves the session running; `Q` ends it
and offers worktree removal.

The review store keeps one `.mr.org` file per MR, in `reviews/` beside the
scheduled-task store by default. Keep the worktrees and machine-local state
(`~/.local/state/omacs-mr/` by default) outside synced folders. See
[Installation](#installation) for prerequisites; run `M-x omacs-mr-doctor`
to check your setup.

Review rounds and agent-written drafts use paid `omp` calls. In one small MR,
the first round with walkthroughs cost $1.00 and drafting one comment cost
$0.07. Costs vary, and idle prompt-cache refreshes can incur charges. Set
`omacs-mr-max-cost` to cap the session's spend. Review only code you trust: the
reviewer can run MR code without a sandbox or per-command approval.

### Preview Markdown live

Render a Markdown buffer beside its source while you edit it. The preview uses
Pandoc and follows your Emacs theme.

[![Edit a checklist beside its live preview](docs/media/markdown-preview.webp)](docs/media/markdown-preview.mp4)

In a Markdown buffer, press `C-c l p` to open the WebKit pane on the right.
Pandoc reads the whole buffer, including unsaved edits, and renders GitHub
Flavored Markdown such as tables and task lists. The pane first renders when
you open it, then redraws after about 0.3 seconds of idle time after an edit or
a theme change. The page takes its colors from Emacs faces for text, headings,
links and code.

Select the preview pane with `C-x o` in a two-window layout. Scroll with
Page Down (`<next>`) and Page Up (`<prior>`), and zoom with `C-+` and `C--`.
Press `q` in the pane or press `C-c l p` again in the source buffer to close
it. Opening a live preview from another Markdown buffer replaces the
current preview.

The live pane requires graphical Emacs with WebKit xwidgets and HTML loading
support, plus `pandoc` on `exec-path`. If any requirement is missing,
`C-c l p` runs `markdown-preview`, which opens a one-off preview in your
configured browser when a Markdown compiler is available.

## Keybindings

`C-c j` opens the omacs command map from any buffer: it is Doom's leader key
`C-c` followed by `j`. Inside omacs buffers `C-c l`, Doom's local leader,
opens the same map. With Doom's Evil bindings the leader is `SPC`, so the
prefix is `SPC j`. In plain Emacs the prefix is the key you bind
`omacs-command-map` to. The merge request list, the review document and the
review comment previews bind the map on `C-c j` and `C-c l` in their own
keymaps, so both prefixes work there in plain Emacs too.

Each table names its keymap or menu, then gives each key, the command it
runs and what the command does. `(anonymous)` in the Command column marks a
key bound to an unnamed function. To change a key, use `keymap-set` on the
named keymap after its library has loaded, or Doom's `map!`.

### Command map

Keymap `omacs-command-map`, on `C-c j`.

| Key | Command | Action |
| --- | --- | --- |
| `C-c j c` | `omacs-toggle` | Show the conversation, enter its composer, or hide the pair. |
| `C-c j C` | `omacs-here` | Show the conversation here and enter its composer. |
| `C-c j n` | `omacs-new-session` | Start a new project conversation. |
| `C-c j r` | `omacs-resume` | Pick a conversation to show or resume. |
| `C-c j x` | `omacs-kill-session` | Stop the session and keep its journal and draft. |
| `C-c j q` | `omacs-quick-prompt` | Send a prompt from the minibuffer. |
| `C-c j a` | `omacs-add-region` | Add the region or defun at point to the draft. |
| `C-c j b` | `omacs-add-buffer` | Add a mention of the current buffer's file. |
| `C-c j f` | `omacs-add-file` | Add a file mention to the draft. |
| `C-c j e` | `omacs-add-diagnostics` | Add diagnostics at point to the draft. |
| `C-c j i` | `omacs-attach-image` | Attach an image to the draft. |
| `C-c j l` | `omacs-changed-files` | Show the session's changed files. |
| `C-c j j` | `omacs-visit-last-edit` | Visit the latest edit. |
| `C-c j F` | `omacs-follow-mode` | Toggle following the agent's edits. |
| `C-c j d` | `omacs-review` | Review the last turn's changes. |
| `C-c j k` | `omacs-interrupt` | Interrupt the current agent operation. |
| `C-c j RET` | `omacs-respond` | Answer the oldest open request. |
| `C-c j y` | `omacs-approve` | Approve the oldest tool approval once. |
| `C-c j N` | `omacs-deny` | Deny the oldest tool approval. |
| `C-c j m` | `omacs-select-model` | Pick the session's model. |
| `C-c j t` | `omacs-cycle-thinking` | Cycle the session's thinking level. |
| `C-c j T` | `omacs-toggle-thinking` | Show or hide transcript thinking blocks. |
| `C-c j /` | `omacs-slash-command` | Choose an omp slash command. |
| `C-c j !` | `omacs-shell-command` | Run a shell command in the session. |
| `C-c j ?` | `omacs-btw` | Ask a question outside the main conversation. |
| `C-c j h` | `omacs-tree` | Open the session tree. |
| `C-c j g` | `omacs-agents` | List the session's sub-agents. |
| `C-c j o` | `omacs-todos` | Open the session's todo editor. |
| `C-c j s` | `omacs-sched` | Open scheduled tasks. |
| `C-c j v` | `omacs-mr` | List the repository's open GitLab merge requests. |
| `C-c j V` | `omacs-mr-open` | Open a GitLab merge request by reference. |
| `C-c j .` | `omacs-menu` | Open the omacs menu. |

### Menu

Transient menu `omacs-menu`, on `C-c j .`.

| Key | Command | Action |
| --- | --- | --- |
| **Conversation** | | |
| `c` | `omacs-toggle` | Show the conversation, enter its composer, or hide the pair. |
| `C` | `omacs-here` | Show the conversation here and enter its composer. |
| `q` | `omacs-quick-prompt` | Send a prompt from the minibuffer. |
| `k` | `omacs-interrupt` | Interrupt the current agent operation. |
| `I` | `omacs-interrupt-and-send` | Interrupt the turn and send the draft instead. |
| `u` | `omacs-continue` | Continue the conversation. |
| `Q` | `omacs-deliver-queue` | Interrupt the run and deliver queued input. |
| `z` | `omacs-queued-message` | Manage queued messages. |
| `/` | `omacs-slash-command` | Choose an omp slash command. |
| `!` | `omacs-shell-command` | Run a shell command in the session. |
| **Context** | | |
| `a` | `omacs-add-region` | Add the region or defun at point to the draft. |
| `b` | `omacs-add-buffer` | Add a mention of the current buffer's file. |
| `f` | `omacs-add-file` | Add a file mention to the draft. |
| `e` | `omacs-add-diagnostics` | Add diagnostics at point to the draft. |
| `i` | `omacs-attach-image` | Attach an image to the draft. |
| `p` | `omacs-compact` | Summarize earlier context. |
| **Files** | | |
| `l` | `omacs-changed-files` | Show the session's changed files. |
| `j` | `omacs-visit-last-edit` | Visit the latest edit. |
| `F` | `omacs-follow-mode` | Toggle following the agent's edits. |
| `d` | `omacs-review` | Review the last turn's changes. |
| `R` | `omacs-resolve-conflict` | Compare unsaved edits with the agent's file on disk. |
| **Model** | | |
| `m` | `omacs-select-model` | Pick the session's model. |
| `M` | `omacs-cycle-model` | Advance through omp's model cycle. |
| `A` | `omacs-models` | Open the session and role models list. |
| `E` | `omacs-set-thinking` | Choose the session's thinking level. |
| `t` | `omacs-cycle-thinking` | Cycle the session's thinking level. |
| `T` | `omacs-toggle-thinking` | Show or hide transcript thinking blocks. |
| `1` | `omacs-toggle-fast-mode` | Toggle fast mode. |
| `2` | `omacs-toggle-slow-mode` | Toggle slow mode when supported. |
| `L` | `omacs-login` | Start a provider's browser login flow. |
| `O` | `omacs-logout` | Remove a stored provider account. |
| **Session** | | |
| `n` | `omacs-new-session` | Start a new project conversation. |
| `r` | `omacs-resume` | Pick a conversation to show or resume. |
| `x` | `omacs-kill-session` | Stop the session and keep its journal and draft. |
| `h` | `omacs-tree` | Open the session tree. |
| `S` | `omacs-rename-session` | Rename the session. |
| `W` | `omacs-rewind` | Move the current conversation to an earlier entry. |
| `B` | `omacs-branch` | Branch into a new session before an entry. |
| `K` | `omacs-fork` | Fork an idle session through an entry. |
| `J` | `omacs-label` | Set or clear an entry's label. |
| `X` | `omacs-export` | Export the conversation to HTML. |
| `3` | `omacs-toggle-steering-mode` | Switch between delivering steers one at a time or together. |
| `4` | `omacs-toggle-follow-up-mode` | Switch between delivering follow-ups one at a time or together. |
| `5` | `omacs-toggle-interrupt-mode` | Switch between interrupting immediately or waiting for a tool. |
| `6` | `omacs-toggle-auto-retry` | Toggle automatic retry. |
| `7` | `omacs-toggle-auto-compaction` | Toggle automatic compaction. |
| **Agents** | | |
| `g` | `omacs-agents` | List the session's sub-agents. |
| `?` | `omacs-btw` | Ask a question outside the main conversation. |
| `o` | `omacs-todos` | Open the session's todo editor. |
| `s` | `omacs-sched` | Open scheduled tasks. |
| `v` | `omacs-mr` | List the repository's open GitLab merge requests. |
| `V` | `omacs-mr-open` | Open a GitLab merge request by reference. |
| `G` | `omacs-goal` | Show or manage the session's goal. |
| **Requests** | | |
| `RET` | `omacs-respond` | Answer the oldest open request. |
| `y` | `omacs-approve` | Confirm approval of a tool call. |
| `N` | `omacs-deny` | Confirm denial of a tool call. |

### Transcript

Keymap `omacs-transcript-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `q` | `omacs-transcript--hide` | Hide the conversation. |
| `?` | `omacs-menu` | Open the session menu. |
| `g` | `omacs-refresh` | Resynchronize the transcript from omp. |
| `C-c C-r` | `omacs-respond` | Answer the oldest open request. |
| `C-c C-k` | `omacs-interrupt` | Interrupt the current operation. |
| `C-c C-o`, `i` | `omacs-goto-composer` | Select the composer. |
| `w` | `omacs-copy` | Copy code, a file path, or element source. |
| `=` | `omacs-transcript-review` | Review the edit or turn at point. |
| `o` | `omacs-peek` | Show the referenced file without moving focus. |
| `RET` | `omacs-transcript-activate` | Activate the button or card. |
| `RET` | `omacs-transcript-activate` | Activate the button or card; with `C-u`, visit the file here. |
| `S-TAB` | `omacs-transcript-toggle-all-folds` | Toggle all folds or go to the previous body button. |
| `TAB` | `omacs-transcript-toggle-fold` | Toggle the card or go to the next body button. |
| `M-p` | `omacs-transcript-previous-card` | Go to the previous tool or request card. |
| `M-n` | `omacs-transcript-next-card` | Go to the next tool or request card. |
| `p` | `omacs-transcript-previous-turn` | Go to the previous user prompt. |
| `n` | `omacs-transcript-next-turn` | Go to the next user prompt. |
| `SPC` | `scroll-up-command` | Scroll down a screen. |
| `DEL`, `S-SPC` | `scroll-down-command` | Scroll up a screen. |
| `C-g` | `doom/escape` | Interrupt the running turn; quit as usual when nothing runs. In plain Emacs the key runs `omacs-composer--keyboard-quit`. |

### Transcript buttons

Keymap `omacs-transcript--button-map`, on the transcript's buttons.

| Key | Command | Action |
| --- | --- | --- |
| `<mouse-1>`, `<mouse-2>` | `omacs-transcript--mouse-button` | Activate the clicked button. |

### Markdown links

Keymap `omacs-markdown--button-map`, on links in rendered Markdown.

| Key | Command | Action |
| --- | --- | --- |
| `<mouse-1>`, `<mouse-2>` | `push-button` | Follow the clicked link. |
| `RET` | `push-button` | Follow the link at point. |

### Composer

Keymap `omacs-composer-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `<down>` | `omacs-composer-down` | Move down or recall the next prompt. |
| `<up>` | `omacs-composer-up` | Move up or recall the previous prompt. |
| `M-<right>` | `omacs-composer-accept-prediction` | Insert the word prediction while it is visible. |
| `TAB` | `completion-at-point` | Complete at point. |
| `C-c RET` | `omacs-menu` | Open the session menu. |
| `C-c C-t` | `omacs-cycle-thinking` | Cycle the session's thinking level. |
| `C-c C-o` | `omacs-goto-transcript` | Select the transcript. |
| `C-c C-r` | `omacs-respond` | Answer the oldest open request. |
| `C-c C-u` | `omacs-composer-edit-newest` | Return the newest pending follow-up or steering input to the draft. |
| `C-c C-a` | `omacs-composer-attach` | Add or remove an image attachment. |
| `C-c C-k` | `omacs-interrupt` | Interrupt the current operation. |
| `C-j` | `newline` | Insert a newline. |
| `M-RET`, `C-RET`, `S-RET` | `omacs-composer-send-follow-up` | Send the draft as a follow-up if working. |
| `M-r` | `omacs-composer-history-search` | Search project prompt history. |
| `M-n` | `omacs-composer-history-next` | Recall the next prompt or restore the draft. |
| `M-p` | `omacs-composer-history-previous` | Recall the previous prompt. |
| `RET` | `omacs-composer-send` | Send the draft, steering if working. |
| `C-g` | `doom/escape` | Interrupt the running turn; quit as usual when nothing runs. In plain Emacs the key runs `omacs-composer--keyboard-quit`. |

### Side question

Keymap `omacs-btw-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `q` | `quit-window` | Close the side question window. |
| `C-c C-k` | `omacs-btw--cancel` | Cancel the running side question. |
| `SPC` | `scroll-up-command` | Scroll toward later answers. |
| `DEL` | `scroll-down-command` | Scroll toward earlier answers. |
| `<` | `beginning-of-buffer` | Jump to the first question. |
| `>` | `end-of-buffer` | Jump to the latest answer. |

### Question forms

Keymap `omacs-form-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `C-c C-c` | `omacs-form-submit` | Submit the form and close it. |
| `C-c C-k` | `omacs-form-cancel` | Confirm cancellation and close the form. |
| `TAB` | `widget-forward` | Move to the next control. |
| `S-TAB` | `widget-backward` | Move to the previous control. |
| `RET` on a button | `widget-button-press` | Toggle a choice, open a picker, or press Submit or Cancel. |
| `RET` in a single-line field | `widget-field-activate` | Move to the next control. |
| `RET` in a multiline field | `widget-field-activate` | Insert a newline. |

### Editor requests

Keymap `omacs-edit-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `C-c C-c` | `omacs-dialog--edit-submit` | Send the text and close the editor. |
| `C-c C-k` | `omacs-dialog--edit-cancel` | Cancel the request and close the editor. |

### Changed files

Keymap `omacs-files-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `RET` | `omacs-files--row-visit` | Visit the file at its latest recorded edit. |
| `o` | `omacs-files--row-peek` | Show the file without moving focus. |
| `=` | `omacs-review-file` | Review the file's changes across the session. |
| `D` | `omacs-review-session` | Review all recorded files across the session. |
| `E` | `omacs-review-ediff` | Compare the session baseline and disk in Ediff. |
| `M` | `omacs-files--row-reviewed` | Mark the current disk contents reviewed. |
| `R` | `omacs-review-revert-file` | Confirm restoring the file to its session baseline. |
| `g` | `omacs-files--refresh-list` | Refresh the list and clear unseen-edit counts. |
| `q` | `quit-window` | Close the list window. |
| `n` | `next-line` | Move to the next row. |
| `p` | `previous-line` | Move to the previous row. |
| `S` | `tabulated-list-sort` | Sort by the column at point. |
| `G` | `+omacs-magit-file` | Jump to the file in Magit status (Doom with `:tools magit`). |

### Review

Keymap `omacs-review-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `n`, `TAB`, `M-n` | `diff-hunk-next` | Move to the next hunk. |
| `p`, `M-p`, `S-TAB` | `diff-hunk-prev` | Move to the previous hunk. |
| `N`, `M-N` | `diff-file-next` | Move to the next file's diff. |
| `P`, `M-P` | `diff-file-prev` | Move to the previous file's diff. |
| `w` | `diff-kill-ring-save` | Copy the hunk's new text or the result of the selected diff. |
| `q` | `quit-window` | Close the review window. |
| `RET`, `o`, `C-c C-c`, `<mouse-2>` | `omacs-review-visit` | Visit the source at point, or here with a prefix. |
| `u`, `@`, `C-c M-u` | `omacs-review-revert-hunk` | Confirm reversing the hunk on disk. |
| `M` | `omacs-review-mark-reviewed` | Mark the file's current disk contents reviewed. |

The review buffer is a read-only diff. diff-mode's commands that apply a
hunk or the whole diff, reverse its direction or call VC are disabled
there, and its command that reverts a hunk runs the omacs revert.

### Session tree

Keymap `omacs-tree-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `RET` | `omacs-rewind` | Rewind to the selected entry. |
| `B` | `omacs-branch` | Branch before the selected entry. |
| `F` | `omacs-fork` | Fork through the selected entry. |
| `L` | `omacs-label` | Set or clear the entry's label. |
| `g` | `omacs-sessions--tree-refresh-command` | Refresh the tree. |
| `q` | `quit-window` | Close the tree window. |

### Session picker actions

Keymap `+omacs-embark-session-map`, on a session candidate after `C-;`.

| Key | Command | Action |
| --- | --- | --- |
| `o` | `+omacs-embark-show-session` | Show or resume the candidate. |
| `r` | `+omacs-embark-rename-session` | Rename the live candidate. |
| `s` | `+omacs-embark-stop-session` | Stop the live candidate. |
| `w` | `+omacs-embark-copy-session-file` | Copy the candidate's journal path. |

### Models and roles

Keymap `omacs-models-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `RET` | `omacs-models-set` | Choose a model and its thinking level. |
| `t` | `omacs-models-set-thinking` | Set the row's thinking level. |
| `k` | `omacs-models-clear` | Clear the role's global assignment. |
| `q` | `quit-window` | Close the models list. |
| `g` | `revert-buffer` | Refresh the list from omp. |
| `n` | `next-line` | Move to the next row. |
| `p` | `previous-line` | Move to the previous row. |

### Model picker actions

Keymap `+omacs-embark-model-map`, on a model candidate after `C-;`.

| Key | Command | Action |
| --- | --- | --- |
| `o` | `+omacs-embark-select-model` | Select the candidate. |
| `t` | `+omacs-embark-select-model-with-thinking` | Select the candidate and choose its thinking level. |

### Sub-agent roster

Keymap `omacs-agents-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `RET` | `omacs-agents--visit` | Open the child's transcript. |
| `s` | `omacs-agents--steer` | Send a message to the running child. |
| `K` | `omacs-agents--cancel` | Cancel the running child after confirmation. |
| `q` | `quit-window` | Close the roster. |
| `n` | `next-line` | Move down a row. |
| `p` | `previous-line` | Move up a row. |
| `g` | `revert-buffer` | Redraw the current roster. |

### Sub-agent transcript

Keymap `omacs-agents-transcript-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `g` | `omacs-agents-refresh` | Reread this transcript from the beginning. |
| `q` | `quit-window` | Close this transcript. |
| `n` | `omacs-transcript-next-turn` | Go to the next turn. |
| `p` | `omacs-transcript-previous-turn` | Go to the previous turn. |
| `M-n` | `omacs-transcript-next-card` | Go to the next card. |
| `M-p` | `omacs-transcript-previous-card` | Go to the previous card. |
| `TAB` | `omacs-transcript-toggle-fold` | Toggle a card or go to its next button. |
| `S-TAB` | `omacs-transcript-toggle-all-folds` | Toggle all cards or go to the previous button. |
| `RET` | `omacs-transcript-activate` | Activate the link or card at point. |
| `C-u RET` | `omacs-transcript-activate` | Open the file at point in this window. |
| `o` | `omacs-peek` | Show the file at point without moving focus. |
| `=` | `omacs-transcript-review` | Review the edit at point. |
| `w` | `omacs-copy` | Copy the source at point. |
| `i`, `C-c C-o` | `omacs-goto-composer` | Go to the parent session's composer. |
| `C-c C-r` | `omacs-respond` | Answer the oldest open request in the session. |
| `C-c C-k` | `omacs-interrupt` | Interrupt the parent session's current operation. |
| `?` | `omacs-menu` | Open the parent session's menu. |

### Todos

Keymap `omacs-todos-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `RET` | (anonymous) | Set the task's state. |
| `a` | (anonymous) | Append a pending task to the current phase. |
| `A` | (anonymous) | Append a phase. |
| `d` | (anonymous) | Remove the task or phase after confirmation. |
| `M-p` | (anonymous) | Move the task or phase up in its list. |
| `M-n` | (anonymous) | Move the task or phase down in its list. |
| `g` | `revert-buffer` | Redraw the list from the current session state. |
| `q` | `quit-window` | Close the todo popup. |

### Scheduled task list

Keymap `omacs-sched-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `c` | `omacs-sched-edit-new` | Create a task. |
| `e` | `omacs-sched--edit-at-point` | Edit the task at point. |
| `RET` | `omacs-sched--view-at-point` | Open the task view. |
| `r` | `omacs-sched-run-task` | Request a run now. |
| `k` | `omacs-sched-abort-task` | Confirm an abort or remove the queued run. |
| `t` | `omacs-sched-toggle-task` | Enable or disable scheduling. |
| `d` | `omacs-sched-delete-task` | Confirm deletion of the task and its local runs. |
| `o` | `omacs-sched-open-conversation` | Resume the latest finished run's conversation. |
| `g` | `omacs-sched--refresh` | Refresh the list from the store and heartbeat. |
| `s` | `tabulated-list-sort` | Sort by the column at point. |
| `n` | `next-line` | Move down a row. |
| `p` | `previous-line` | Move up a row. |
| `?` | `omacs-sched--help` | Show the task list keys. |
| `q` | `quit-window` | Leave the list with the scheduler running. |

### Scheduled task editor

Keymap `omacs-sched-edit-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `C-c C-c` | `omacs-sched-edit--save` | Validate, save and return to the list. |
| `C-c C-k` | `omacs-sched-edit--cancel` | Discard the edit and return to the list. |
| `C-c C-s` | `omacs-sched-set-schedule` | Open the schedule helper. |
| `C-c C-t` | `omacs-sched-set-thinking` | Change the level for the model at point or `MODEL`. |

### Schedule helper

Transient menu `omacs-sched-edit--schedule-popup`, on `C-c C-s` in the editor.

| Key | Command | Action |
| --- | --- | --- |
| `k` | `omacs-sched-edit--cycle-kind` | Cycle the schedule kind. |
| `1` | (anonymous) | Toggle Monday for a weekly schedule. |
| `2` | (anonymous) | Toggle Tuesday for a weekly schedule. |
| `3` | (anonymous) | Toggle Wednesday for a weekly schedule. |
| `4` | (anonymous) | Toggle Thursday for a weekly schedule. |
| `5` | (anonymous) | Toggle Friday for a weekly schedule. |
| `6` | (anonymous) | Toggle Saturday for a weekly schedule. |
| `7` | (anonymous) | Toggle Sunday for a weekly schedule. |
| `t` | `omacs-sched-edit--read-clock` | Set a daily, weekly or monthly time. |
| `d` | `omacs-sched-edit--read-date` | Set the one-time slot or interval anchor. |
| `m` | `omacs-sched-edit--read-month-day` | Set the day of the month. |
| `n` | `omacs-sched-edit--read-count` | Set the interval count. |
| `u` | `omacs-sched-edit--read-unit` | Set the interval unit. |
| `f` | `omacs-sched-edit--read-cron` | Set the five cron fields. |
| `RET` | `omacs-sched-edit--apply-schedule` | Write the rule into the editor. |
| `q` | `transient-quit-one` | Close the helper without applying the rule. |

### Scheduled task view

Keymap `omacs-sched-view-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `n` | `omacs-sched-view--next` | Move to the next run heading. |
| `p` | `omacs-sched-view--previous` | Move to the previous run heading. |
| `e` | `omacs-sched-view--edit` | Edit the task definition. |
| `r` | `omacs-sched-view--run-now` | Request a run now. |
| `k` | `omacs-sched-view--abort` | Confirm an abort or remove the queued run. |
| `d` | `omacs-sched-view--delete` | Confirm deletion and return to the list. |
| `o` | `omacs-sched-view--conversation` | Resume the conversation for the run at point. |
| `f` | `omacs-sched-view--visit` | Visit the Org file for the run at point. |
| `g` | `omacs-sched-view--recompose` | Reread the definition and recompose the view. |
| `q` | `omacs-sched-view--quit` | Close the view and return to the list. |
| `C-c C-c` | `omacs-sched-view--ctrl-c-ctrl-c` | Ask before running a source block; refuse blocks with header arguments. |
| `TAB` | `org-cycle` | Cycle folding at point. |
| `S-TAB` | `org-shifttab` | Cycle global folding. |

### Merge request list

Keymap `omacs-mr-list-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `RET` | `omacs-mr--list-open` | Open the MR at point or show the full error. |
| `o` | `omacs-mr-open` | Open an MR by reference or URL. |
| `g` | `omacs-mr--list-refresh` | Refresh the list from GitLab. |
| `t` | `omacs-mr--list-toggle-drafts` | Show or hide GitLab drafts. |
| `m` | `omacs-mr--list-toggle-mine` | Toggle the reviewer or assignee filter. |
| `b` | `omacs-mr--list-browser` | Open the MR at point in the browser. |
| `s`, `S` | `tabulated-list-sort` | Sort by the column at point. |
| `n` | `next-line` | Move to the next row. |
| `p` | `previous-line` | Move to the previous row. |
| `?` | `omacs-mr--help` | Show the list's keys. |
| `q` | `quit-window` | Bury the list. |

### Review document

Keymap `omacs-mr-review-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `n` | `omacs-mr--next` | Unfold the next issue and show its code. |
| `p` | `omacs-mr--previous` | Unfold the previous issue and show its code. |
| `RET` | `omacs-mr--return` | Visit the issue's or thread's code, or follow the link. |
| `<mouse-1>`, `<mouse-2>` | `omacs-mr--follow-mouse` | Follow a review link. |
| `C-c C-c` | `ignore` | Disable Org's context action in the review. |
| `=` | `omacs-mr--diff-issue` | Show the diff at the issue's hunk. |
| `D` | `omacs-mr--diff-all` | Show the full MR diff. |
| `s` | `omacs-mr--skip` | Skip the issue or undo the skip. |
| `c` | `omacs-mr--comment` | Draft a comment for the issue; with a prefix, add an instruction. |
| `C` | `omacs-mr--comments` | Draft comments for all open issues. |
| `e` | `omacs-mr--edit` | Write or edit the issue's comment. |
| `k` | `omacs-mr--drop` | Drop the draft after confirmation. |
| `v` | `omacs-mr--preview-one` | Preview the issue's comment and placement. |
| `V` | `omacs-mr--preview-all` | Preview draft comments, within the active region if set. |
| `r` | `omacs-mr--round` | Run a review round. |
| `U` | `omacs-mr--update` | Update the worktree to the MR head. |
| `g` | `omacs-mr--refresh` | Reload the document and GitLab threads and restore the layout. |
| `a` | `omacs-mr--ask` | Insert the issue ID into the composer and focus it. |
| `b` | `omacs-mr--browse` | Open the MR or the sent thread in the browser. |
| `?` | `omacs-mr--help` | Show the review's keys. |
| `q` | `omacs-mr--leave` | Leave the review with its session running. |
| `Q` | `omacs-mr--end` | End the review and offer worktree removal. |
| `TAB` | `org-cycle` | Cycle folding at point. |
| `S-TAB` | `org-shifttab` | Cycle document-wide folding. |

Org's commands that open the link at point or under the mouse run the same
handlers, which follow only the links a review allows.

### Merge request diff

Keymap `omacs-mr--diff-keys`, in the diff buffers of a review.

| Key | Command | Action |
| --- | --- | --- |
| `RET`, `o` | `omacs-mr--diff-source` | Visit the worktree line at point. |
| `q` | `quit-window` | Bury the diff. |
| `M-n` | `diff-hunk-next` | Move to the next hunk. |
| `M-p` | `diff-hunk-prev` | Move to the previous hunk. |

The diff is read-only. diff-mode's keys that visit the source go to the
worktree line. Its commands that apply, revert, remove, split or refresh a
hunk, reverse the diff, write change log entries, call VC or toggle
read-only mode are refused.

### Review comment editor

Keymap `omacs-mr-comment-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `C-c C-c` | `omacs-mr--editor-store` | Store the Markdown as a draft. |
| `C-c C-k` | `omacs-mr--editor-abandon` | Abandon this edit. |
| `C-c l p` | `my/markdown-toggle-preview` | Toggle the Doom configuration's live Markdown preview. |

### Review comment previews

Keymap `omacs-mr-preview-mode-map`.

| Key | Command | Action |
| --- | --- | --- |
| `n` | `omacs-mr--preview-next` | Move to the next comment. |
| `p` | `omacs-mr--preview-prev` | Move to the previous comment. |
| `RET` | `omacs-mr--preview-return` | Go to the issue in the document. |
| `e` | `omacs-mr--preview-edit` | Edit the draft at point. |
| `s` | `omacs-mr--preview-skip` | Skip the issue and remove it from the send preview. |
| `g` | `omacs-mr--preview-refresh` | Redraw the preview and check the MR and pending GitLab drafts. |
| `C-c C-c` | `omacs-mr--send` | Confirm and send the eligible comments shown. |
| `C-c C-k` | `omacs-mr--cancel-send` | Stop an active send before publication starts. |
| `q` | `omacs-mr--preview-close` | Close the preview. |

### Markdown preview

Keymap `markdown-mode-map`, the key `config.el` adds in Markdown buffers.

| Key | Command | Action |
| --- | --- | --- |
| `C-c l p` | `my/markdown-toggle-preview` | Toggle the preview beside the source. |

### Markdown preview pane

Keymap `xwidget-webkit-mode-map`, in the preview pane.

| Key | Command | Action |
| --- | --- | --- |
| `C-+` | `xwidget-webkit-zoom-in` | Zoom in. |
| `C--` | `xwidget-webkit-zoom-out` | Zoom out. |
| `<next>`, `SPC` | `xwidget-webkit-scroll-up` | Scroll one page toward the end. |
| `<prior>`, `DEL` | `xwidget-webkit-scroll-down` | Scroll one page toward the start. |
| `q` | `quit-window` | Close the pane. |

### Window and zoom keys of this configuration

Keymap `global-map`, the keys `config.el` sets in every buffer.

| Key | Command | Action |
| --- | --- | --- |
| `C-c <left>` | `my/window-left` | Select the window to the left. |
| `C-c <right>` | `my/window-right` | Select the window to the right. |
| `C-c <up>` | `my/window-up` | Select the window above. |
| `C-c <down>` | `my/window-down` | Select the window below. |
| `C-c S-<left>` | `windmove-swap-states-left` | Trade buffers with the window to the left. |
| `C-c S-<right>` | `windmove-swap-states-right` | Trade buffers with the window to the right. |
| `C-c S-<up>` | `windmove-swap-states-up` | Trade buffers with the window above. |
| `C-c S-<down>` | `windmove-swap-states-down` | Trade buffers with the window below. |
| `C-+` | `text-scale-increase` | Enlarge the current buffer's text. |
| `C--` | `text-scale-decrease` | Shrink the current buffer's text. |

## Requirements

- GNU Emacs 30.1 or newer and Transient 0.7.2 or newer. Use an Emacs build
  with libxml2 to render interactive forms; without it, omacs shows their
  source. Inline images need a graphical frame and support for their image
  formats. When SVG support is available, omacs uses it to scale PNG and
  JPEG images that do not fit.
- [oh-my-pi](https://github.com/can1357/oh-my-pi) (`omp`) 19.1.0 or newer.
  Install it and configure a model with oh-my-pi before sending a prompt.
  Put `omp` on `PATH` or set `omacs-omp-program` to its absolute path. Doom's
  doctor checks `PATH`, not `omacs-omp-program`.
- `git` and `diff` for review diffs and reconciliation. The full Doom setup
  also needs a POSIX `sh` and Doom's usual prerequisites, including
  `ripgrep` 11.0 or newer.

The optional workflows have extra requirements:

- The supplied Doom configuration's live Markdown preview needs `pandoc`
  and graphical Emacs built with WebKit xwidgets (`--with-xwidgets`).
  Otherwise `C-c l p` calls `markdown-preview`, which uses Doom's configured
  Markdown converter.
- Scheduled tasks need a systemd user manager and Emacs built with
  `--with-libsystemd`. The service waits for Emacs's readiness notification.
- GitLab merge request review needs Git 2.42 or newer and `glab`. Use GitLab
  16.3 or newer for inline comments: older versions lack positioned draft
  notes. An access token with `read_api` suffices for reading; publishing
  comments needs `api`.

## Installation

### Use this repository as your Doom configuration

Move existing `~/.emacs.d`, `~/.emacs` and `~/.emacs.el` out of the way first.
They take precedence over Doom, and setup refuses to run if any exist. If
`~/.config/doom` already holds your own configuration, use the module-only
installation below instead.

```sh
git clone https://github.com/hexa00/omacs ~/src/omacs
mkdir -p ~/.config
ln -s ~/src/omacs ~/.config/doom
~/src/omacs/bin/setup
emacs
```

`bin/setup` clones the pinned Doom core into `~/.config/emacs`, runs Doom's
installer and ends with `doom doctor`. The paths above assume the default
XDG layout; use `$EMACSDIR` and `$DOOMDIR` instead if you set them. In an
interactive terminal Doom asks whether to record your shell environment for
desktop launches; `OMACS_SETUP_NO_ENV=1` skips that question. Record the
environment later with `~/.config/emacs/bin/doom sync --env`.

In Emacs, visit a file in your project, press `C-c j c`, type a prompt and
press `RET`. `doom doctor` reports missing `glab` as an error even if you
do not use GitLab review. Conversations work without it.

### Add the module to an existing Doom configuration

The module is tested with the Doom core revision pinned in
[`bin/setup`](bin/setup). Keep your own `$DOOMDIR`; do not run this
repository's `bin/setup`.

```sh
git clone https://github.com/hexa00/omacs ~/src/omacs
```

Put this before `doom!` in your `$DOOMDIR/init.el`:

```emacs-lisp
(add-to-list 'doom-module-load-path (expand-file-name "~/src/omacs/modules"))
```

Add `omacs` under `:tools` in your existing `doom!` form. Then synchronize
and check Doom (adjust the paths if you set `$EMACSDIR`):

```sh
~/.config/emacs/bin/doom sync
~/.config/emacs/bin/doom doctor
emacs
```

The module uses `C-c j` with Doom's Emacs bindings. Open a project file,
press `C-c j c`, type a prompt and press `RET`.

With Doom's stock Evil bindings, use `SPC j c` in normal state instead.
The composer starts in normal state: press `i` before typing and press
`RET` in insert state to send. The composer local leader is `SPC m` in
normal state. `doom doctor` warns that the module's keys are designed for
Doom without Evil.

### Use plain Emacs

```sh
git clone https://github.com/hexa00/omacs ~/src/omacs
```

Add the package directory to your load path and bind its command map in your
init file:

```emacs-lisp
(add-to-list 'load-path (expand-file-name "~/src/omacs/packages/omacs"))
(require 'omacs)
(keymap-global-set "C-c j" omacs-command-map)
```

Start Emacs, visit a project file and use `C-c j c` to open the conversation.
Type a prompt and press `RET`. The package uses Emacs's project root, or the
buffer's directory outside a project.

### Update

For the supplied Doom configuration:

```sh
cd ~/src/omacs
git pull && bin/setup
```

Setup syncs Doom to the pinned commit and rebuilds omacs when its source
changes. In an existing Doom configuration, pull in `~/src/omacs`, then
run `doom sync`. In plain Emacs, pull and restart Emacs. Ordinary edits to
linked omacs sources are picked up on restart; use `doom sync` for new Doom
package files and autoloads.

### Enable scheduled tasks

A separate headless Emacs service runs `omp` tasks even when your interactive
Emacs is closed. It stores task definitions and results as Org files.
`bin/setup` does not install this service.

Set `omacs-sched-directory` to a directory of your choosing before running
`M-x omacs-sched-install-service`; the default is `~/org/sched-tasks/`. With
the supplied Doom configuration, set it in `local.el`. Keep the store out of
`org-agenda-files`.

`M-x omacs-sched-install-service` makes the store and local state directory,
writes the daemon init file and `omacs-sched.service`, then enables and
starts the service. To run while logged out, enable lingering with
`loginctl enable-linger "$USER"`. Check the service with
`systemctl --user status omacs-sched` and read its log with
`journalctl --user -u omacs-sched`.

Re-run the installer after changing a daemon option. After updating omacs,
use `M-x omacs-sched-restart-daemon` to make the running service load the
new code. In plain Emacs, use `M-x load-library RET omacs-sched RET` before
using the service commands, or open the task list with `C-c j s` first.

### Enable GitLab merge request review

Run `glab auth login` for each GitLab host you use. Set `omacs-mr-hosts`
for hosts other than `gitlab.com`, and keep local clones under
`omacs-mr-repository-roots` so omacs can find them from a project name or
URL. Install an omp agent definition named `review-agent.md` (or change
`omacs-mr-agent`) in `~/.omp/agent/agents/`, or in the `agents/` directory
under `$PI_CODING_AGENT_DIR` if set. To check the setup, run `doom doctor`,
or open the review list or load `omacs-mr` before `M-x omacs-mr-doctor` in
plain Emacs.

The default store is `reviews/` beside `omacs-sched-directory`. Keep the
state directory on this machine. By default, each review worktree is a
sibling of its clone. If a clone is synchronized across machines, put the
worktrees outside the synchronized folder with `omacs-mr-worktree-directory`.

A review uses paid `omp` calls. `omacs-mr-max-cost` sets a cap for the whole
review session. Reviewers can run the merge request's code without a sandbox
or per-command approval, with access to your shell and its credentials.
Review only code you trust. omacs sends comments after you confirm a preview.

## Configuration

In the supplied Doom configuration, put personal settings in
`$DOOMDIR/local.el`. It is ignored by Git and loaded near the end of
`config.el`. In an existing Doom configuration, use its `config.el`. In
plain Emacs, use your init file.

Once omacs has loaded, use `M-x customize-group RET omacs RET` to browse
core options. The optional groups are available once their libraries load:
`omacs-sched` for scheduled tasks and `omacs-mr` for merge request review.

### Common settings

These settings are examples. Use a model and thinking
level that your omp setup accepts, or leave them `nil` to keep omp's choices.
Use `omacs-approval-mode` to override omp's approval policy. When there is
no live session, `omacs-start-behavior` can start a new one (`new`), continue
its latest saved session (`continue`), or ask first (`ask`).

```emacs-lisp
(setq omacs-omp-program (expand-file-name "~/bin/omp")
      omacs-default-model "openai-codex/gpt-6.2-sol"
      omacs-default-thinking "high"
      omacs-approval-mode 'write
      omacs-start-behavior 'ask)
```

Choose `left`, `right`, `bottom`, or `here` for `omacs-layout`. The width is
a fraction of the frame in `left` and `right`, and the composer height is in
lines. These settings apply when a new window pair opens.

```emacs-lisp
(setq omacs-layout 'right
      omacs-conversation-width 0.38
      omacs-composer-height 10)
```

By default the conversation can interrupt an active operation with `C-g`,
offers to save modified project files before sending, and expands thinking
blocks. To turn those behaviors off and follow edits in new sessions:

```emacs-lisp
(setq omacs-quit-interrupts nil
      omacs-save-before-send nil
      omacs-show-thinking nil
      omacs-follow t)
```

A notification function receives the session, event and event data when a
hidden or unfocused session needs attention. For example, report a request
or settled session in the echo area. `omacs-idle-timeout` stops a hidden,
settled session with no draft after this many seconds; `nil` leaves it open.

```emacs-lisp
(setq omacs-notify-function
      (lambda (_session event _data) (message "omacs: %s" event))
      omacs-idle-timeout 900)
```

Set `omacs-reopen-last-session` to `t` to reopen the last conversation you
showed. In plain Emacs, `require` the package in your init file, as above.
In the supplied Doom configuration, `my/session-auto-resume` controls both
Doom session reload and omacs's last-conversation fallback; set that flag to
`nil` instead if you want to start without either. `C-c q l` still reloads a
Doom session by hand.

In Doom, use `map!` to move the leader binding without changing the local
leader. In plain Emacs, change the key in the installation snippet.

```emacs-lisp
(map! :leader "j" nil
      :desc "omacs" "J" #'omacs-command-map)
```

The Doom module hides the composer's line numbers. Turn them on in the
current composer with `M-x display-line-numbers-mode`, or in every composer
with a hook that runs after the module's hook:

```emacs-lisp
(add-hook 'omacs-composer-mode-hook
          (lambda () (display-line-numbers-mode 1))
          90)
```

### Doom integrations

The `:tools omacs` module has no flags. It uses Doom's project root, or the
buffer's directory when outside a project. It extends these modules when
they are enabled:

| Doom module | Integration |
| --- | --- |
| `:completion vertico` | Marginalia can toggle session and model annotations with `M-A`. Embark (`C-;`) can show, rename, stop or copy a session's journal path, or select the highlighted model with or without asking for its thinking level. |
| `:completion corfu` | `RET` accepts a selected completion. When no candidate is selected, it sends the composer draft. |
| `:ui popup` | Places left, right and bottom conversations. Auxiliary views stack below the code. Review and sub-agent transcripts, scheduler buffers, and merge request lists, documents, diffs and send previews stay in ordinary windows even with `(popup +all)`. The `here` layout uses ordinary windows. |
| `:ui workspaces` | Attaches conversation views to workspaces and restores them from saved Doom sessions. Opens each merge request review in its own workspace. |
| `:ui modeline` | Enables `omacs-modeline-mode`, which shows counts of working sessions and sessions waiting for you. The mode is off by default in plain Emacs; enable it with `M-x omacs-modeline-mode`. |
| `:editor word-wrap` | Uses Doom's word wrapping in the transcript and composer. |
| `:tools magit` | Provides Magit for the package's `/git` command. `G` jumps from a changed file to its entry in Magit status. |

### Settings supplied by this Doom configuration

[`config.el`](config.el) sets these outside the `:tools omacs` module:

- `my/session-auto-resume` reloads the saved Doom session on startup unless
  Emacs is asked to open a file or directory. A daemon waits for its first
  client frame that is asked for nothing.
- `C-c <left>`, `C-c <right>`, `C-c <up>` and `C-c <down>` select a window
  by direction, including omacs windows. Add `S-` to swap buffers with the
  window in that direction, skipping popups.
- The tab bar shows clickable Doom workspaces. `C-+` and `C--` zoom the
  current buffer's text or the current WebKit page.
- Side-by-side windows have six-pixel dividers. The theme is `doom-one`.

### Package options

These are the package defaults, before any Doom or user overrides. A linked
value points to the full default string or list in the source. The Emacs
init directory and hostname are resolved at load time.

#### Core

| Option | Default | Meaning |
| --- | --- | --- |
| `omacs-approval-mode` | `nil` | Approval mode passed to omp; `nil` keeps its setting. |
| `omacs-auto-name-sessions` | `t` | Name a session from its first prompt. |
| `omacs-baseline-max-file-bytes` | `1048576` | Maximum bytes in one file snapshot. |
| `omacs-baseline-max-total-bytes` | `67108864` | Total snapshot bytes per session. |
| `omacs-composer-height` | `8` | Composer height in lines. |
| `omacs-composer-predict-word` | `nil` | Ask omp for inline word predictions while drafting. |
| `omacs-conversation-display-function` | `nil` | Override window placement for non-`here` layouts. |
| `omacs-conversation-width` | `0.42` | Fraction of frame width in side layouts. |
| `omacs-debug` | `nil` | Include eligible small RPC frame payloads in the log. |
| `omacs-default-model` | `nil` | Model passed to omp; `nil` keeps its setting. |
| `omacs-default-thinking` | `nil` | Thinking level passed to omp; `nil` keeps its setting. |
| `omacs-display-file-function` | `nil` | Override the choice of window for code. |
| `omacs-edit-preview-lines` | `8` | Diff lines on a folded edit card. |
| `omacs-file-split-direction` | `right` | Direction of the code window split in `here` layout. |
| `omacs-follow` | `nil` | Follow edits in new sessions. |
| `omacs-fontify-code-max-lines` | `400` | Largest code block to fontify, in lines. |
| `omacs-history-file` | `(locate-user-emacs-file "omacs-history")` | File holding prompt history. |
| `omacs-host-enabled` | `t` | Enable the built-in read-only editor bridge. |
| `omacs-idle-timeout` | `nil` | Seconds before stopping a hidden, settled session with no draft. |
| `omacs-initial-turns` | `20` | Turns drawn initially in a resumed session. |
| `omacs-inline-image-max-bytes` | `524288` | Maximum bytes for an inline attachment instead of a file mention. |
| `omacs-last-session-file` | `(locate-user-emacs-file "omacs-last-session")` | File naming the last conversation shown. |
| `omacs-layout` | `left` | Transcript and composer placement. |
| `omacs-notify-function` | `nil` | Notify about a hidden or unfocused session. |
| `omacs-omp-extra-args` | `nil` | Extra arguments passed to omp. |
| `omacs-omp-program` | `"omp"` | Executable for oh-my-pi. |
| `omacs-project-root-function` | `omacs--project-root` | Find the project root for a buffer. |
| `omacs-quit-interrupts` | `t` | Let `C-g` interrupt the agent from the conversation. |
| `omacs-reopen-last-session` | `nil` | Reopen the last conversation shown when Emacs starts. |
| `omacs-save-before-send` | `ask` | Offer to save modified project buffers before sending. |
| `omacs-sessions-directory` | `(expand-file-name "~/.omp/agent/sessions")` | Directory of saved sessions. |
| `omacs-show-thinking` | `t` | Initially show thinking blocks unfolded. |
| `omacs-start-behavior` | `new` | What to do when a project has no live session. |
| `omacs-stream-flush-interval` | `0.04` | Seconds between transcript render flushes. |
| `omacs-subagent-subscription` | `events` | Level of sub-agent data sent by omp. |
| `omacs-tool-body-max-lines` | `400` | Largest untruncated tool card body, in lines. |

#### Scheduled tasks

| Option | Default | Meaning |
| --- | --- | --- |
| `omacs-sched-daily-budget` | `10.0` | Recorded daily spend in US dollars that blocks new scheduled runs on this host; `nil` disables it. |
| `omacs-sched-default-approval` | `"yolo"` | Approval mode in a new task. |
| `omacs-sched-default-max-cost` | `"1.00"` | Cost limit in a new task. |
| `omacs-sched-default-max-time` | `"30m"` | Time limit in a new task. |
| `omacs-sched-default-model` | `nil` | Model offered for a new task; `nil` offers the last one used. |
| `omacs-sched-default-thinking` | `nil` | Thinking level offered for a new task; `nil` offers the last one the model accepts. |
| `omacs-sched-directory` | `"~/org/sched-tasks/"` | Store for tasks, presets and runs. |
| `omacs-sched-flush-interval` | `0.25` | Seconds between appends to a live run file. |
| `omacs-sched-host` | `(car (split-string (system-name) "\\."))` | Host name in task and run files. |
| `omacs-sched-instructions` | [Default instruction](packages/omacs/omacs-sched-store.el) | Text appended to the system prompt of every run. |
| `omacs-sched-keep-runs` | `30` | Target number of finished runs per task and host. |
| `omacs-sched-late-limit` | `300` | Seconds before an unhandled slot counts as missed. |
| `omacs-sched-max-parallel` | `4` | Maximum simultaneous runs. |
| `omacs-sched-omp-extra-args` | `nil` | Extra arguments from the scheduler's allowlist. |
| `omacs-sched-omp-program` | `nil` | Executable; `nil` uses `omacs-omp-program` at service install. |
| `omacs-sched-state-directory` | `"~/.local/state/omacs-sched/"` | Host-local sessions, heartbeat and generated files. |
| `omacs-sched-suspend-after` | `3` | Consecutive scheduled failures before suspension; `nil` disables it. |

#### Merge request review

| Option | Default | Meaning |
| --- | --- | --- |
| `omacs-mr-agent` | `"review-agent"` | Agent that runs the review. |
| `omacs-mr-approval-mode` | `nil` | Approval policy for the main agent, not the reviewer's commands; `nil` uses `omacs-approval-mode`. |
| `omacs-mr-ask-for-forks` | `t` | Confirm checking out each new head of a fork MR. |
| `omacs-mr-config-patterns` | [Default pathspecs](packages/omacs/omacs-mr-git.el) | omp configuration paths that trigger confirmation if changed. |
| `omacs-mr-context-lines` | `3` | Code lines before a comment's position in the preview. |
| `omacs-mr-context-max-bytes` | `200000` | Maximum UTF-8 bytes in a round's context file. |
| `omacs-mr-diff-refs-timeout` | `30` | Seconds to wait for GitLab to compute an MR's diff refs. |
| `omacs-mr-directory` | `nil` | Store; `nil` uses `reviews/` beside `omacs-sched-directory`. |
| `omacs-mr-display-function` | `nil` | Review window lifecycle; Doom workspaces override it. |
| `omacs-mr-glab-program` | `"glab"` | GitLab CLI executable. |
| `omacs-mr-hosts` | `("gitlab.com")` | GitLab hosts and SSH aliases to include. |
| `omacs-mr-instructions` | [Default instructions](packages/omacs/omacs-mr-agent.el) | Standing system prompt text for a review. |
| `omacs-mr-max-cost` | `nil` | Whole-session cost cap in US dollars; `nil` is uncapped. |
| `omacs-mr-max-parallel` | `4` | Maximum concurrent Git processes and doctor host checks. |
| `omacs-mr-model` | `nil` | Main agent model; `nil` falls back to `omacs-default-model`. |
| `omacs-mr-refresh-interval` | `300` | Seconds between refreshes while the list is visible; `nil` is manual. |
| `omacs-mr-repository-roots` | `("~/src/")` | Directories to scan for clone lookup and the doctor. |
| `omacs-mr-request-timeout` | `30` | Seconds allowed for one glab call. |
| `omacs-mr-reviewer-rules` | [Default rules](packages/omacs/omacs-mr-agent.el) | Rules at the top of each round's context file. |
| `omacs-mr-scan-depth` | `4` | Maximum clone scan depth below each root. |
| `omacs-mr-side-by-side-width` | `160` | Columns of code area needed for side-by-side document and code. |
| `omacs-mr-state-directory` | `"~/.local/state/omacs-mr/"` | Machine-local review state. |
| `omacs-mr-thinking` | `"low"` | Initial thinking level; `nil` uses `omacs-default-thinking`. |
| `omacs-mr-user-instructions` | `t` | Prepend the user's `APPEND_SYSTEM.md` to the review instructions. |
| `omacs-mr-worktree-directory` | `nil` | Worktree parent; `nil` puts each worktree beside its clone. |

## Development

| Path | What |
| --- | --- |
| `packages/omacs/` | The omacs package and its tests |
| `modules/tools/omacs/` | The Doom module `:tools omacs`, which installs and wires the package |
| `init.el`, `config.el`, `packages.el` | The Doom configuration (`$DOOMDIR`) |
| `markdown-preview.el` | The live Markdown preview |
| `bin/setup` | Installs or syncs the pinned Doom version |
| `docs/media/` | The demo clips |
| `.github/workflows/` | The CI workflows behind the badges |

Run the suites from `packages/omacs/`:

| Command | What it runs |
| --- | --- |
| `make test` | The ERT unit tests in batch Emacs, against a stand-in for `omp`. `SELECTOR=REGEXP` limits them to matching test names. |
| `make compile` | Byte-compilation with warnings as errors. |
| `make lint` | checkdoc and package-lint. |
| `make test-windows` | The graphical window tests under `xvfb-run`. |
| `make test-doom` | The module in a disposable Doom install under `xvfb-run`; `test/doom/run mr` runs the merge request review part alone. |
| `make matrix` | `test` and `compile` on the host and in the Emacs 30.1 and 30.2 Docker images. |

GitHub Actions runs `test` and `compile` on Emacs 30.1, 30.2 and 31.1, and
`lint`, `test-windows` and `test-doom` on Emacs 31.1; the badges at the top
show their state. `make test-live`, `make test-live-sched` and
`make test-live-mr` drive the installed Doom, the real stores and paid `omp`;
no other target calls them.

The clips in `docs/media/` are recorded from scripted sessions against the
`omp` stand-in by `packages/omacs/test/demo/record`. Its
[README](packages/omacs/test/demo/README.md) describes how to record a clip
again after the interface changes.

Some comments and commit messages cite design documents, such as
`docs/scheduled-design.md`, a section of one, or a numbered decision or fact
such as `SD20` or `RF56`. Those documents are kept in a private repository.

## License

omacs, the Doom module and this configuration are free software under the
GNU General Public License, version 3 or, at your option, any later version.
See [LICENSE](LICENSE). `init.el`, `config.el` and `packages.el` derive from
templates of Doom Emacs, which is under the MIT license. The notice is in
`init.el`, and [THIRD-PARTY.md](THIRD-PARTY.md) names the upstream files.
