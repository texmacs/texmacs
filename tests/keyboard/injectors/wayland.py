"""Linux Wayland injector: a virtual keyboard (wayland/kbd_wl_inject.c).

Needs a compositor with the zwp_virtual_keyboard_v1 protocol (the compositors
based on wlroots, such as sway, provide it; GNOME and KDE do not), a C
compiler, wayland-scanner and the development files of libwayland-client and
libxkbcommon.  TeXmacs is started with QT_QPA_PLATFORM=wayland on the display
of $WAYLAND_DISPLAY (linux/session.sh starts a headless sway for the tests).

The keymap of the virtual keyboard is compiled from $TMKBD_XKB_LAYOUT,
$TMKBD_XKB_VARIANT and $TMKBD_XKB_OPTIONS (default: us), so that any layout
can be tested whatever the configuration of the compositor.  Keys are typed
like with the X11 injector (same key names, levels and dead keys).
"""

import os
import subprocess
import time

from . import FileProtocolInjector
from .x11 import NAMED, DEAD_KEYSYMS

HERE = os.path.dirname(os.path.abspath(__file__))
SOURCE = os.path.join(HERE, "wayland", "kbd_wl_inject.c")
PROTOCOL = os.path.join(HERE, "wayland", "virtual-keyboard-unstable-v1.xml")


def build_helper(workdir):
    out = os.path.join(workdir, "kbd_wl_inject")
    header = os.path.join(workdir,
                          "virtual-keyboard-unstable-v1-client-protocol.h")
    code = os.path.join(workdir, "virtual-keyboard-unstable-v1-protocol.c")
    cmds = [["wayland-scanner", "client-header", PROTOCOL, header],
            ["wayland-scanner", "private-code", PROTOCOL, code],
            [os.environ.get("CC", "cc"), "-O1", "-Wall", "-I", workdir,
             "-o", out, SOURCE, code, "-lwayland-client", "-lxkbcommon"]]
    for cmd in cmds:
        try:
            subprocess.check_call(cmd)
        except (OSError, subprocess.CalledProcessError) as e:
            raise SystemExit("cannot build the Wayland injector (%s): it "
                             "needs a C compiler, wayland-scanner and the "
                             "development files of libwayland-client and "
                             "libxkbcommon" % e)
    return out


def keysym_of_char(c):
    o = ord(c)
    if 0x20 <= o <= 0x7E or 0xA0 <= o <= 0xFF:
        return o
    return 0x01000000 | o


class WaylandInjector(FileProtocolInjector):
    name = "wayland-virtual-keyboard"

    def __init__(self, comm_dir, get_pid, workdir):
        FileProtocolInjector.__init__(self, comm_dir, get_pid)
        self.helper = build_helper(workdir)
        self.proc = None
        self.keymap = None

    def env(self):
        return {"QT_QPA_PLATFORM": "wayland"}

    def setup(self):
        if not os.environ.get("WAYLAND_DISPLAY"):
            raise SystemExit("WAYLAND_DISPLAY is not set "
                             "(see tests/keyboard/linux/session.sh)")
        self.proc = subprocess.Popen([self.helper], stdin=subprocess.PIPE,
                                     stdout=subprocess.PIPE,
                                     universal_newlines=True, bufsize=1)
        line = self.proc.stdout.readline().strip()
        if not line.startswith("ready"):
            raise SystemExit("Wayland injector: %s" % (line or "no answer"))
        self.keymap = line[len("ready "):]

    def _command(self, line):
        self.proc.stdin.write(line + "\n")
        self.proc.stdin.flush()
        answer = self.proc.stdout.readline().strip()
        if answer == "ok" or answer.startswith("ok "):
            return answer[3:]
        if answer.startswith("error "):
            raise RuntimeError(answer[6:])
        raise RuntimeError("Wayland injector: %r" % answer)

    def reset(self):
        return self._command("reset")

    def stroke(self, mods, key):
        if "H" in mods:
            raise RuntimeError("hyper modifier not available")
        if key in NAMED:
            keysym = NAMED[key]
        elif len(key) == 1:
            keysym = "0x%x" % keysym_of_char(key)
        else:
            raise RuntimeError("cannot type %r" % key)
        dead = DEAD_KEYSYMS.get(key, "-")
        info = self._command("stroke %s %s %s" % (mods or "-", keysym, dead))
        # like the other injectors, do not type faster than a human: the
        # events which Qt gives to the input method are handled at once,
        # before the key events which it has queued
        time.sleep(0.01)
        return info

    def stop(self):
        FileProtocolInjector.stop(self)
        if self.proc is not None and self.proc.poll() is None:
            try:
                self.proc.stdin.write("quit\n")
                self.proc.stdin.flush()
                self.proc.wait(2)
            except (OSError, subprocess.TimeoutExpired):
                self.proc.kill()
