"""Linux injector: types the strokes with the XTest extension (ctypes).

Works on X11 and on Wayland through XWayland (kbd_test.py starts TeXmacs with
QT_QPA_PLATFORM=xcb on Linux).  Needs libX11 and libXtst.  Characters are
mapped to key codes with the current keyboard mapping (levels: none, Shift,
AltGr, Shift+AltGr), like a user would type them.

The TeXmacs window must keep the keyboard focus during the test.
"""

import ctypes
import ctypes.util
import time

from . import FileProtocolInjector

NAMED = {
    "space": "space", "tab": "Tab", "return": "Return", "enter": "KP_Enter",
    "escape": "Escape", "backspace": "BackSpace", "delete": "Delete",
    "insert": "Insert", "home": "Home", "end": "End", "pageup": "Prior",
    "pagedown": "Next", "left": "Left", "right": "Right", "up": "Up",
    "down": "Down",
}
NAMED.update({"F%d" % i: "F%d" % i for i in range(1, 25)})

MOD_KEYSYMS = {"C": "Control_L", "A": "Alt_L", "S": "Shift_L", "M": "Super_L"}

# characters which some layouts only provide as dead keys ("dead key, space")
DEAD_KEYSYMS = {
    "^": "dead_circumflex", "~": "dead_tilde", "`": "dead_grave",
    "'": "dead_acute", '"': "dead_diaeresis", "\u00a8": "dead_diaeresis",
    "\u00b4": "dead_acute", "\u00b8": "dead_cedilla",
}


def _load(name):
    path = ctypes.util.find_library(name)
    if not path:
        raise SystemExit("lib%s not found (needed by the X11 injector)" % name)
    return ctypes.CDLL(path)


class X11Injector(FileProtocolInjector):
    name = "x11-xtest"

    def setup(self):
        self.x = _load("X11")
        self.xt = _load("Xtst")
        x = self.x
        x.XOpenDisplay.restype = ctypes.c_void_p
        x.XOpenDisplay.argtypes = [ctypes.c_char_p]
        x.XStringToKeysym.restype = ctypes.c_ulong
        x.XStringToKeysym.argtypes = [ctypes.c_char_p]
        x.XKeysymToKeycode.restype = ctypes.c_ubyte
        x.XKeysymToKeycode.argtypes = [ctypes.c_void_p, ctypes.c_ulong]
        x.XkbKeycodeToKeysym.restype = ctypes.c_ulong
        x.XkbKeycodeToKeysym.argtypes = [ctypes.c_void_p, ctypes.c_ubyte,
                                         ctypes.c_int, ctypes.c_int]
        x.XDisplayKeycodes.argtypes = [ctypes.c_void_p,
                                       ctypes.POINTER(ctypes.c_int),
                                       ctypes.POINTER(ctypes.c_int)]
        x.XFlush.argtypes = [ctypes.c_void_p]
        x.XSync.argtypes = [ctypes.c_void_p, ctypes.c_int]
        self.xt.XTestFakeKeyEvent.argtypes = [ctypes.c_void_p, ctypes.c_uint,
                                              ctypes.c_int, ctypes.c_ulong]
        self.dpy = x.XOpenDisplay(None)
        if not self.dpy:
            raise SystemExit("cannot open the X display (is DISPLAY set?)")
        lo, hi = ctypes.c_int(), ctypes.c_int()
        x.XDisplayKeycodes(self.dpy, ctypes.byref(lo), ctypes.byref(hi))
        self.kc_range = (lo.value, hi.value)
        self.level3 = x.XKeysymToKeycode(self.dpy,
                                         x.XStringToKeysym(b"ISO_Level3_Shift"))

    def _keysym_of_char(self, c):
        o = ord(c)
        if 0x20 <= o <= 0x7E or 0xA0 <= o <= 0xFF:
            return o
        return 0x01000000 | o

    def _find(self, keysym):
        """Return (keycode, level) producing keysym, or None."""
        lo, hi = self.kc_range
        for level in range(4):
            for kc in range(lo, hi + 1):
                if self.x.XkbKeycodeToKeysym(self.dpy, kc, 0, level) == keysym:
                    return kc, level
        return None

    def _key(self, kc, press):
        self.xt.XTestFakeKeyEvent(self.dpy, kc, 1 if press else 0, 0)

    def _modcode(self, name):
        return self.x.XKeysymToKeycode(self.dpy,
                                       self.x.XStringToKeysym(name.encode()))

    def reset(self):
        return "reset"

    def stroke(self, mods, key):
        if "H" in mods:
            raise RuntimeError("hyper modifier not available")
        if key in NAMED:
            ks = self.x.XStringToKeysym(NAMED[key].encode())
        elif len(key) == 1:
            ks = self._keysym_of_char(key)
        else:
            raise RuntimeError("cannot type %r" % key)
        loc = self._find(ks)
        dead = False
        if loc is None and key in DEAD_KEYSYMS and not (set(mods) & set("CAM")):
            loc = self._find(self.x.XStringToKeysym(DEAD_KEYSYMS[key].encode()))
            dead = loc is not None
        if loc is None:
            raise RuntimeError("keysym 0x%x (%r) not on the keyboard mapping"
                               % (ks, key))
        kc, level = loc
        codes = [self._modcode(MOD_KEYSYMS[m]) for m in "CASM" if m in mods]
        if level in (1, 3) and "S" not in mods:
            codes.append(self._modcode("Shift_L"))
        if level in (2, 3):
            if not self.level3:
                raise RuntimeError("AltGr (ISO_Level3_Shift) not available")
            codes.append(self.level3)
        for c in codes:
            self._key(c, True)
        self._key(kc, True)
        self._key(kc, False)
        for c in reversed(codes):
            self._key(c, False)
        if dead:
            space = self._modcode("space")
            self._key(space, True)
            self._key(space, False)
        self.x.XSync(self.dpy, 0)
        time.sleep(0.01)
        return "keycode=%d level=%d mods=%s%s" % (
            kc, level, codes, " (dead key) + space" if dead else "")
