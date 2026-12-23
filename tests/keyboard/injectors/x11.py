"""Linux injector: types the strokes with the XTest extension (ctypes).

Works on X11 and on Wayland through XWayland (kbd_test.py starts TeXmacs with
QT_QPA_PLATFORM=xcb on Linux).  Needs libX11 and libXtst.  Characters are
mapped to key codes with the current keyboard mapping (levels: none, Shift,
AltGr, Shift+AltGr), like a user would type them; the characters which the
layout only provides as dead keys are typed as "dead key, space".  With
TMKBD_DEAD_KEYS=prefer, the characters which need AltGr are rather typed with
a dead key of the layout (without AltGr) when there is one, like most users
type ^ on a French keyboard: "dead key, space" without Control, Alt or Super,
and the modifiers with the dead key alone otherwise (C-^ is Control and the
^ dead key).  See also injectors/wayland/kbd_wl_inject.c.

The TeXmacs window must keep the keyboard focus during the test.  Without
window manager (Xvfb, see linux/session.sh), the injector gives the focus to
the TeXmacs window before each test, like a window manager would do.
"""

import ctypes
import ctypes.util
import os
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


PREFER_DEAD_KEYS = os.environ.get("TMKBD_DEAD_KEYS") == "prefer"

XErrorHandler = ctypes.CFUNCTYPE(ctypes.c_int, ctypes.c_void_p,
                                 ctypes.c_void_p)


class XWindowAttributes(ctypes.Structure):
    _fields_ = [("x", ctypes.c_int), ("y", ctypes.c_int),
                ("width", ctypes.c_int), ("height", ctypes.c_int),
                ("border_width", ctypes.c_int), ("depth", ctypes.c_int),
                ("visual", ctypes.c_void_p), ("root", ctypes.c_ulong),
                ("c_class", ctypes.c_int), ("bit_gravity", ctypes.c_int),
                ("win_gravity", ctypes.c_int), ("backing_store", ctypes.c_int),
                ("backing_planes", ctypes.c_ulong),
                ("backing_pixel", ctypes.c_ulong),
                ("save_under", ctypes.c_int), ("colormap", ctypes.c_ulong),
                ("map_installed", ctypes.c_int), ("map_state", ctypes.c_int),
                ("all_event_masks", ctypes.c_long),
                ("your_event_mask", ctypes.c_long),
                ("do_not_propagate_mask", ctypes.c_long),
                ("override_redirect", ctypes.c_int),
                ("screen", ctypes.c_void_p)]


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
        ulong_p = ctypes.POINTER(ctypes.c_ulong)
        x.XDefaultRootWindow.restype = ctypes.c_ulong
        x.XDefaultRootWindow.argtypes = [ctypes.c_void_p]
        x.XInternAtom.restype = ctypes.c_ulong
        x.XInternAtom.argtypes = [ctypes.c_void_p, ctypes.c_char_p,
                                  ctypes.c_int]
        x.XQueryTree.argtypes = [ctypes.c_void_p, ctypes.c_ulong, ulong_p,
                                 ulong_p, ctypes.POINTER(ulong_p),
                                 ctypes.POINTER(ctypes.c_uint)]
        x.XGetWindowProperty.argtypes = [
            ctypes.c_void_p, ctypes.c_ulong, ctypes.c_ulong, ctypes.c_long,
            ctypes.c_long, ctypes.c_int, ctypes.c_ulong, ulong_p,
            ctypes.POINTER(ctypes.c_int), ulong_p, ulong_p,
            ctypes.POINTER(ctypes.POINTER(ctypes.c_ubyte))]
        x.XGetWindowAttributes.argtypes = [ctypes.c_void_p, ctypes.c_ulong,
                                           ctypes.POINTER(XWindowAttributes)]
        x.XFree.argtypes = [ctypes.c_void_p]
        x.XRaiseWindow.argtypes = [ctypes.c_void_p, ctypes.c_ulong]
        x.XSetInputFocus.argtypes = [ctypes.c_void_p, ctypes.c_ulong,
                                     ctypes.c_int, ctypes.c_ulong]
        x.XSetErrorHandler.restype = ctypes.c_void_p
        x.XSetErrorHandler.argtypes = [XErrorHandler]
        # ignore the X errors: a window may disappear while _focus_texmacs
        # looks at it, and the default handler of Xlib would exit
        self._error_handler = XErrorHandler(lambda dpy, event: 0)
        x.XSetErrorHandler(self._error_handler)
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

    def _property(self, win, name):
        """First 32-bit item of the property ``name`` of ``win``, or None."""
        x = self.x
        atom = x.XInternAtom(self.dpy, name, 1)
        if not atom:
            return None
        rtype, rformat = ctypes.c_ulong(), ctypes.c_int()
        nitems, after = ctypes.c_ulong(), ctypes.c_ulong()
        data = ctypes.POINTER(ctypes.c_ubyte)()
        if x.XGetWindowProperty(self.dpy, win, atom, 0, 1, 0, 0,
                                ctypes.byref(rtype), ctypes.byref(rformat),
                                ctypes.byref(nitems), ctypes.byref(after),
                                ctypes.byref(data)) != 0:
            return None
        value = None
        if data and nitems.value > 0 and rformat.value == 32:
            value = ctypes.cast(data, ctypes.POINTER(ctypes.c_ulong))[0]
        if data:
            x.XFree(data)
        return value

    def _focus_texmacs(self):
        """Give the focus to the largest window of TeXmacs (no window
        manager); return a description."""
        x = self.x
        root = x.XDefaultRootWindow(self.dpy)
        if self._property(root, b"_NET_SUPPORTING_WM_CHECK") is not None:
            return "window manager"
        pid = self.get_pid()
        r, p = ctypes.c_ulong(), ctypes.c_ulong()
        children = ctypes.POINTER(ctypes.c_ulong)()
        n = ctypes.c_uint()
        if not x.XQueryTree(self.dpy, root, ctypes.byref(r), ctypes.byref(p),
                            ctypes.byref(children), ctypes.byref(n)):
            return "no window"
        best, area = None, 0
        for i in range(n.value):
            w = children[i]
            if self._property(w, b"_NET_WM_PID") != pid:
                continue
            attrs = XWindowAttributes()
            if not x.XGetWindowAttributes(self.dpy, w, ctypes.byref(attrs)):
                continue
            if attrs.map_state == 2 and attrs.width * attrs.height > area:
                best, area = w, attrs.width * attrs.height
        if children:
            x.XFree(children)
        if best is None:
            return "no TeXmacs window"
        x.XRaiseWindow(self.dpy, best)
        x.XSetInputFocus(self.dpy, best, 2, 0)  # RevertToParent, CurrentTime
        x.XSync(self.dpy, 0)
        return "focus 0x%x" % best

    def reset(self):
        return "reset (%s)" % self._focus_texmacs()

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
        cam = bool(set(mods) & set("CAM"))
        dead_loc = None
        if key in DEAD_KEYSYMS:
            dead_loc = self._find(
                self.x.XStringToKeysym(DEAD_KEYSYMS[key].encode()))
        dead = None  # "space": dead key then space, "alone": dead key alone
        if (PREFER_DEAD_KEYS and dead_loc is not None and dead_loc[1] <= 1
                and (loc is None or loc[1] >= 2)):
            loc, dead = dead_loc, "alone" if cam else "space"
        elif loc is None and dead_loc is not None and not cam:
            loc, dead = dead_loc, "space"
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
        if dead == "space":
            space = self._modcode("space")
            self._key(space, True)
            self._key(space, False)
        self.x.XSync(self.dpy, 0)
        time.sleep(0.01)
        return "keycode=%d level=%d mods=%s%s" % (
            kc, level, codes, " (dead key) + space" if dead == "space" else
            " (dead key)" if dead == "alone" else "")
