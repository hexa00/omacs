# Copyright (C) 2026  Antoine Tremblay
# SPDX-License-Identifier: GPL-3.0-or-later
"""Disposable Doom profiles. The template is never opened by a recording."""

import fcntl
import hashlib
import os
from pathlib import Path
import pwd
import shutil
import stat
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
REPO = HERE.parents[3]
HOST_HOME = Path.home()
HOST_CACHE = Path(os.environ.get("XDG_CACHE_HOME", HOST_HOME / ".cache"))
SCRATCH = Path(os.environ.get("OMACS_DEMO_WORK", Path(tempfile.gettempdir()) / "omacs-demo"))
DEMO_CACHE = Path(os.environ.get("OMACS_DEMO_CACHE", HOST_CACHE / "omacs/demo")).resolve()
STRAIGHT_CACHE = Path(os.environ.get("OMACS_DOOM_REPOS_CACHE", HOST_CACHE / "omacs/doom-test/repos")).resolve()
# Do not inherit paths for personal shims, wrappers, or developer tools.
SYSTEM_PATH = "/usr/local/bin:/usr/bin:/bin"
CONFIG = ("bin/setup", "init.el", "config.el", "packages.el", "markdown-preview.el")
# config.el loads $DOOMDIR/local.el last, so the recording's settings go there.
# Their source has another name: test/doom/run rejects a tracked local.el.
SETTINGS = HERE / "settings.el"


def environment(root):
    home = root / "home"
    # Emacs searches ~USER (not HOME) if USER names a different account.
    account = pwd.getpwuid(os.getuid()).pw_name
    return {
        "HOME": str(home),
        "USER": account,
        "LOGNAME": account,
        "LANG": "C.UTF-8",
        "TERM": "dumb",
        "PATH": f"{root / 'bin'}:{SYSTEM_PATH}",
        "XDG_CONFIG_HOME": str(home / ".config"),
        "XDG_DATA_HOME": str(home / ".local/share"),
        "XDG_CACHE_HOME": str(root / "cache"),
        "XDG_STATE_HOME": str(root / "state"),
        "XDG_RUNTIME_DIR": str(root / "runtime"),
        "TMPDIR": str(root / "tmp"),
        "EMACSDIR": str(home / ".config/emacs"),
        "DOOMDIR": str(home / ".config/doom"),
        "DOOMLOCALDIR": str(root / "local"),
        "NO_AT_BRIDGE": "1",
        "GSETTINGS_BACKEND": "memory",
        "GIT_CONFIG_NOSYSTEM": "1",
        "GIT_TERMINAL_PROMPT": "0",
    }


def prepare(root):
    for name in ("home", "runtime", "tmp", "bin"):
        (root / name).mkdir(mode=0o700, exist_ok=True)
    for name in ("omp", "glab", "systemctl"):
        target = root / "bin" / name
        shutil.copyfile(HERE / "bin" / name, target)
        target.chmod(0o755)


def config_files():
    yield from (REPO / name for name in CONFIG)
    yield from sorted((REPO / "modules/tools/omacs").glob("*.el"))
    yield SETTINGS


def copy_config(root):
    destination = root / "checkout"
    for source in config_files():
        relative = Path("local.el") if source == SETTINGS else source.relative_to(REPO)
        target = destination / relative
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(source, target)


def copy_sources(root):
    checkout = root / "checkout" / "packages/omacs"
    checkout.mkdir(parents=True, exist_ok=True)
    for source in sorted((REPO / "packages/omacs").glob("omacs*.el")):
        shutil.copyfile(source, checkout / source.name)


def template_key():
    digest = hashlib.sha256()
    for source in config_files():
        digest.update(str(source.relative_to(REPO)).encode() + b"\0")
        digest.update(source.read_bytes() + b"\0")
    for source in sorted((REPO / "packages/omacs").glob("omacs*.el")):
        # Changing the set of autoloaded names requires regenerating Doom's
        # loaddefs. Ordinary implementation changes only need fresh sources.
        digest.update(source.name.encode() + b"\0")
        lines = iter(source.read_bytes().splitlines())
        for line in lines:
            if line.startswith(b";;;###autoload"):
                digest.update(line + b"\n" + next(lines, b"") + b"\0")
    emacs = shutil.which("emacs", path=SYSTEM_PATH)
    if not emacs:
        raise RuntimeError("emacs is not on the system PATH")
    identity = Path(emacs).stat()
    digest.update(f"{Path(emacs).resolve()}:{identity.st_size}:{identity.st_mtime_ns}".encode())
    return digest.hexdigest()[:20]


def build_template(root):
    if not STRAIGHT_CACHE.is_dir():
        raise RuntimeError(f"Doom package repository cache does not exist: {STRAIGHT_CACHE}")
    prepare(root)
    copy_config(root)
    copy_sources(root)
    env = environment(root)
    repos = root / "local/straight/repos"
    repos.mkdir(parents=True)
    subprocess.run(["rsync", "-a", "--safe-links", "--exclude=/omacs", f"{STRAIGHT_CACHE}/", repos],
                   env=env, check=True)
    font = repos / "nerd-icons.el/fonts/NFM.ttf"
    fonts = Path(env["XDG_DATA_HOME"]) / "fonts"
    fonts.mkdir(parents=True)
    shutil.copyfile(font, fonts / font.name)
    setup = root / "checkout/bin/setup"
    with (root / "build.log").open("w+") as log:
        try:
            subprocess.run(["sh", setup], cwd=root / "home", env=env, stdin=subprocess.DEVNULL,
                           stdout=log, stderr=subprocess.STDOUT, check=True, timeout=900)
        except (subprocess.CalledProcessError, subprocess.TimeoutExpired) as error:
            log.seek(0)
            raise RuntimeError(f"Doom template setup failed:\n{''.join(log.readlines()[-75:])}") from error


def template():
    DEMO_CACHE.mkdir(parents=True, exist_ok=True, mode=0o700)
    root = DEMO_CACHE / template_key()
    with (DEMO_CACHE / "build.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        if not (root / "ready").exists():
            if root.exists():
                shutil.rmtree(root)
            root.mkdir(mode=0o700)
            # Build at the eventual path: Doom embeds it in loaddefs and links.
            print(f"Building Doom demo profile: {root}", flush=True)
            build_template(root)
            (root / "ready").touch()
    return root


def relocate(root, source):
    old, new = os.fsencode(source), os.fsencode(root)
    for directory, subdirectories, files in os.walk(root):
        for name in subdirectories + files:
            path = Path(directory, name)
            mode = path.lstat().st_mode
            if stat.S_ISLNK(mode):
                target = os.readlink(os.fsencode(path))
                if target.startswith(old + b"/"):
                    path.unlink()
                    path.symlink_to(os.fsdecode(new + target[len(old):]))
            elif stat.S_ISREG(mode) and path.suffix in (".el", ".eld"):
                if path.is_relative_to(root / "local/etc"):
                    text = path.read_bytes()
                    if old + b"/" in text:
                        path.write_bytes(text.replace(old + b"/", new + b"/"))


def new_recording():
    source = template()
    SCRATCH.mkdir(parents=True, exist_ok=True, mode=0o700)
    recording = tempfile.TemporaryDirectory(prefix="clip-", dir=SCRATCH)
    root = Path(recording.name)
    try:
        subprocess.run(["rsync", "-a", "--exclude=/build.log", "--exclude=/ready", f"{source}/", root],
                       env=environment(root), check=True)
        relocate(root, source)
        # Refresh both the package links and their targets from the working tree.
        shutil.rmtree(root / "checkout/packages/omacs")
        copy_sources(root)
        for build in (root / "local/straight").glob("build-*/omacs"):
            for file in build.glob("omacs*.el"):
                if file.is_symlink():
                    file.unlink()
            for file in (root / "checkout/packages/omacs").glob("omacs*.el"):
                (build / file.name).symlink_to(file)
        prepare(root)
    except BaseException:
        recording.cleanup()
        raise
    return recording
