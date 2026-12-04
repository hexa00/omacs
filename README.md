# omacs

A Doom Emacs configuration built around **omacs**, an Emacs frontend for the
[oh-my-pi](https://github.com/can1357/oh-my-pi) coding agent (`omp`). omacs
talks to `omp` over RPC and shows each project's conversation as a transcript
and a composer beside your code.

The repository contains:

| Path | What |
|---|---|
| `packages/omacs/` | The omacs Emacs package and its tests |
| `modules/tools/omacs/` | Doom module `:tools omacs` that installs and wires it |
| `init.el`, `config.el`, `packages.el` | The Doom configuration (`$DOOMDIR`) |
| `markdown-preview.el` | Live Pandoc preview for Markdown (`C-c l p`) |
| `bin/setup` | Installs or syncs the pinned Doom version |
| `docs/` | Design documents |

## Requirements

- GNU Emacs 30.1 or newer, built with libxml2. A graphical build is needed for
  inline images; images are scaled through SVG when librsvg is available.
- [`omp`](https://github.com/can1357/oh-my-pi) 19.1.0 or newer on `PATH`
  (or set `omacs-omp-program` to its absolute path in `local.el`).
- `git` and `diff`.
- POSIX `sh`, used by `bin/setup`.
- Optional: `pandoc` and an Emacs built `--with-xwidgets` for the live Markdown
  preview; without them `C-c l p` falls back to `markdown-preview`.
- Optional: a systemd user manager, for scheduled tasks.

## Installation

1. Move away any existing `~/.emacs.d`, `~/.emacs` or `~/.emacs.el`; they take
   precedence over Doom and setup refuses to run while they exist.
2. Clone this repository and link it as your Doom directory:

   ```sh
   git clone <this-repo> ~/src/omacs
   ln -s ~/src/omacs ~/.config/doom
   ```

3. Run setup. It clones Doom core into `~/.config/emacs` (or `$EMACSDIR`),
   checks out the pinned commit and runs `doom install` / `doom sync`:

   ```sh
   ~/src/omacs/bin/setup
   ```

   In an interactive terminal Doom asks whether to record your shell
   environment for desktop launches; `OMACS_SETUP_NO_ENV=1` skips that. Record
   it later with `~/.config/emacs/bin/doom sync --env`.
4. Check the install with `~/.config/emacs/bin/doom doctor`. The omacs module
   verifies the Emacs version and runs `omp --version`.
5. Start Emacs.

Machine-specific settings go in `local.el` (ignored by Git), loaded at the end
of `config.el`.

### Updating

```sh
git pull && bin/setup
```

This syncs Doom to the pinned commit and rebuilds omacs when its source
changed. Ordinary edits to the omacs source are picked up at the next Emacs
start.

### Scheduled tasks

Optional. A separate headless Emacs runs `omp` tasks on a schedule from a
systemd user service, also while your own Emacs is closed. `bin/setup` does
not install the service.

1. Run `M-x omacs-sched-install-service`. It creates the store and the state
   directory, writes the unit `omacs-sched.service` and the daemon's init
   file, and enables and starts the service.
2. For tasks that run while you are logged out, enable lingering with
   `loginctl enable-linger "$USER"`.
3. Check with `~/.config/emacs/bin/doom doctor` or
   `systemctl --user status omacs-sched`.

An install made before the scheduler existed needs the update above and a
restart of Emacs first.

Tasks and their results are Org files in the store, a directory the install
command creates. With this configuration it is `~/src/org/sched-tasks/`,
set in `config.el`; for another directory, set `omacs-sched-directory` in
`local.el` before you install the service.

Run `M-x omacs-sched-install-service` again after changing one of the
daemon's options, and `M-x omacs-sched-restart-daemon` after updating the
sources: the daemon keeps the options and the code it started with. The
options are listed in
[`modules/tools/omacs/README.org`](modules/tools/omacs/README.org).

### GitLab merge request review

Optional. Needs Git 2.42 or newer. Install `glab`, run `glab auth login`
for GitLab 16.3 or newer,
and use a token with `read_api` to list and read MRs or `api` to send
comments. Keep local clones under `omacs-mr-repository-roots` so Emacs
can find them when opening by project or URL. Install the `review-agent`
definition (or the configured agent) under `~/.omp/agent/agents/`.
Run `doom sync` once for the new package files,
restart Emacs, and check with `doom doctor` or `M-x omacs-mr-doctor`.

`C-c j v` lists open MRs for the current repository (also from a linked
worktree); it does not scan the roots. Use `C-c j V` to open an MR by
reference or URL, including from outside a repository. Each
review gets a Doom workspace. Documents live in `~/src/org/reviews/`
in this configuration; machine-local state lives in `~/.local/state/omacs-mr/`.
If your clones are in a Syncthing folder, set `omacs-mr-worktree-directory`
outside that folder to keep worktrees local.

Review rounds use paid `omp` calls and can run the MR's code without a
sandbox. On a small test MR, a first round with walkthroughs cost $1.00
and a comment cost $0.07; real costs vary and idle cache refreshes can
also cost money. Set `omacs-mr-max-cost` to cap the session's spend.
See the [module README](modules/tools/omacs/README.org#gitlab-merge-request-review)
for the list, document, editor and preview keys and all review options.

## Usage

`C-c j c` opens the project's conversation (or hides it when pressed inside
it). `C-c j .` opens the menu; `C-c l` reaches the same command map inside
omacs buffers. `C-c j s` opens the scheduled task list for unattended `omp`
runs; `M-x omacs-sched-install-service` installs the service that runs them.
See [`modules/tools/omacs/README.org`](modules/tools/omacs/README.org)
for all keys, session resume and layout options.

## Development

From `packages/omacs/`:

```sh
make test          # unit tests
make compile       # byte-compile with warnings as errors
make lint          # package-lint and checkdoc
make test-windows  # graphical tests under xvfb-run
make test-doom     # the module inside a sandboxed Doom
test/doom/run mr   # just the sandboxed GitLab review tests
```

`test-windows` and `test-doom` need `xvfb-run`. `make test-live` and
`make test-live-sched` run against this machine's Doom and real, paid `omp`;
`make test` never calls them.

## License

The omacs package is GPL-3.0-or-later (see the header of
`packages/omacs/omacs.el`).
