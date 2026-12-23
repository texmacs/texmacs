"""macOS injector: builds kbd_inject.dylib and injects it into TeXmacs.

The library synthesizes native NSEvents inside the TeXmacs process, so no
Accessibility permission is required.  DYLD_INSERT_LIBRARIES only works for
binaries without the hardened runtime (development builds are fine; for a
signed TeXmacs.app use a development build or an ad-hoc re-signed copy).
"""

import os
import subprocess

from . import InProcessInjector

HERE = os.path.dirname(os.path.abspath(__file__))
SOURCE = os.path.join(HERE, "macos", "kbd_inject.m")


def binary_archs(exe):
    try:
        out = subprocess.run(["lipo", "-archs", exe], capture_output=True,
                             text=True, check=True).stdout.split()
        return out or None
    except (OSError, subprocess.CalledProcessError):
        return None


def build_dylib(workdir, exe):
    """Compile the injector for the architectures of ``exe``."""
    out = os.path.join(workdir, "kbd_inject.dylib")
    if (os.path.exists(out)
            and os.path.getmtime(out) >= os.path.getmtime(SOURCE)):
        return out
    cmd = ["clang", "-dynamiclib", "-fobjc-arc", "-O1", "-Wall",
           "-framework", "Cocoa", "-framework", "Carbon",
           "-o", out, SOURCE]
    for a in binary_archs(exe) or []:
        cmd[1:1] = ["-arch", a]
    res = subprocess.run(cmd, capture_output=True, text=True)
    if res.returncode != 0:
        raise SystemExit("failed to build the macOS injector:\n" + res.stderr)
    return out


class MacInjector(InProcessInjector):
    name = "macos-nsevent"

    def __init__(self, comm_dir, get_pid, workdir, exe):
        super().__init__(comm_dir, get_pid)
        self.dylib = build_dylib(workdir, exe)

    def env(self):
        return {"DYLD_INSERT_LIBRARIES": self.dylib}
