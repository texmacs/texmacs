"""Launching TeXmacs with an isolated user profile (all platforms)."""

import os
import shutil
import subprocess
import sys
import time

HERE = os.path.dirname(os.path.abspath(__file__))
KBD_DIR = os.path.dirname(HERE)                       # tests/keyboard
SRC_DIR = os.path.dirname(os.path.dirname(KBD_DIR))   # texmacs source tree
TEXMACS_DIR = os.path.join(SRC_DIR, "TeXmacs")        # TEXMACS_PATH


def platform_name():
    if sys.platform == "darwin":
        return "macos"
    if sys.platform.startswith("win") or sys.platform == "cygwin":
        return "windows"
    return "linux"


def find_texmacs(explicit=None):
    """Return the TeXmacs executable to test.

    Order: explicit argument, $TMKBD_TEXMACS, the build in this source tree,
    then ``texmacs`` from the PATH."""
    cands = []
    if explicit:
        cands.append(explicit)
    if os.environ.get("TMKBD_TEXMACS"):
        cands.append(os.environ["TMKBD_TEXMACS"])
    bindir = os.path.join(TEXMACS_DIR, "bin")
    if platform_name() == "windows":
        cands += [os.path.join(bindir, "texmacs.exe"),
                  os.path.join(bindir, "texmacs.bin"),
                  os.path.join(SRC_DIR, "build", "texmacs.exe")]
    else:
        cands += [os.path.join(bindir, "texmacs.bin"),
                  os.path.join(bindir, "texmacs")]
    for c in cands:
        if c and os.path.isfile(c):
            return os.path.abspath(c)
    exe = shutil.which("texmacs") or shutil.which("texmacs.exe")
    if exe:
        return exe
    raise SystemExit("cannot find the TeXmacs executable; use --texmacs PATH")


def scheme_string(s):
    """Quote a Python string as a Scheme string literal."""
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def write_preferences(home, prefs):
    """Create a fresh TEXMACS_HOME_PATH with the given preferences.

    Note: TeXmacs ignores a preferences file with a single entry, so we
    always write at least two."""
    sysdir = os.path.join(home, "system")
    os.makedirs(sysdir, exist_ok=True)
    items = dict(prefs)
    items.setdefault("tmkbd:test profile", "on")
    body = " ".join("(%s %s)" % (scheme_string(k), scheme_string(v))
                    for k, v in items.items())
    with open(os.path.join(sysdir, "preferences.scm"), "w", encoding="latin-1") as f:
        f.write("(" + body + ")\n")


def texmacs_env(home, extra=None):
    env = dict(os.environ)
    env["TEXMACS_HOME_PATH"] = home
    if os.path.isdir(TEXMACS_DIR) and "TEXMACS_PATH" not in env:
        env["TEXMACS_PATH"] = TEXMACS_DIR
    if extra:
        env.update(extra)
    return env


def launch(exe, home, scheme_file, env_extra=None, log_path=None,
           extra_args=()):
    """Start TeXmacs, loading ``scheme_file`` once the editor is ready."""
    load = "(load %s)" % scheme_string(scheme_file.replace("\\", "/"))
    args = [exe] + list(extra_args) + ["-x", load]
    log = open(log_path, "wb") if log_path else subprocess.DEVNULL
    proc = subprocess.Popen(args, env=texmacs_env(home, env_extra),
                            stdout=log, stderr=subprocess.STDOUT,
                            cwd=os.path.dirname(exe))
    return proc


def wait(proc, timeout):
    """Wait for ``proc``; kill it (and report False) on timeout."""
    end = time.time() + timeout
    while time.time() < end:
        if proc.poll() is not None:
            return True
        time.sleep(0.2)
    proc.kill()
    try:
        proc.wait(5)
    except subprocess.TimeoutExpired:
        pass
    return False
