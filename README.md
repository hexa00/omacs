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
```

`test-windows` and `test-doom` need `xvfb-run`. `make test-live` and
`make test-live-sched` run against this machine's Doom and real, paid `omp`;
`make test` never calls them.

## License

The omacs package is GPL-3.0-or-later (see the header of
`packages/omacs/omacs.el`).
