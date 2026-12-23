"""Key combinations reserved by the operating systems.

``RESERVED[platform][stroke] = (reason, os_reserved, typed)``:

* ``os_reserved``: by default, the system (or the standard application
  menu) takes these keys before TeXmacs receives them, so that a documented
  shortcut using them cannot work on this platform, whatever TeXmacs does;
* ``typed``: whether kbd_test.py may type the keys.  On macOS the injector
  works inside the TeXmacs process, so that most system shortcuts are not
  triggered and the test still shows whether TeXmacs would handle the keys;
  the Windows and Linux injectors go through the system, which would act.
  Keys which quit, hide or minimize the application, lock the session, ...
  are never typed (unless ``kbd_test.py --unsafe`` is used).

The Windows and Linux lists only contain the most common system shortcuts:
they depend on the version and the configuration of the desktop.

``INPUT_METHODS[name][stroke] = reason``: keys taken by the input methods
of Linux in their default configuration.  Most of them start a mode (emoji,
quick phrase, ...) which also takes the next keys, so that they are never
typed, even with ``--unsafe``.
"""

import os

from . import keys as K

RESERVED = {
    "macos": {
        "M-tab": ("application switcher", True, True),
        "M-S-tab": ("application switcher", True, True),
        "M-A-tab": ("application switcher", True, True),
        "M-A-S-tab": ("application switcher", True, True),
        "M-space": ("Spotlight", True, True),
        "M-A-space": ("Finder search", True, True),
        "C-space": ("previous input source", True, True),
        "C-A-space": ("next input source", True, True),
        "M-`": ("next window of the application", True, True),
        "M-C-space": ("Character Viewer", True, False),
        "M-h": ("Hide (application menu)", True, False),
        "M-A-h": ("Hide Others (application menu)", True, False),
        "M-q": ("Quit (application menu)", True, False),
        "M-Q": ("Log Out", True, False),
        "M-C-q": ("Lock Screen", True, False),
        "M-m": ("minimizes the window", False, False),
        "M-C-f": ("full screen", False, False),
    },
    "windows": {
        "M-tab": ("task view", True, False),
        "A-tab": ("window switcher", True, False),
        "A-S-tab": ("window switcher", True, False),
        "A-F4": ("closes the window", True, False),
        "M-d": ("shows the desktop", True, False),
        "M-e": ("File Explorer", True, False),
        "M-l": ("locks the session", True, False),
        "M-r": ("Run dialog", True, False),
        "M-space": ("input language", True, False),
        "M-S-space": ("input language", True, False),
        "M-C-space": ("input language", True, False),
        "M-a": ("Quick Settings / Action Center", True, False),
        "M-b": ("focuses the notification area", True, False),
        "M-f": ("Feedback Hub", True, False),
        "M-i": ("Settings", True, False),
        "M-q": ("Search", True, False),
        "M-t": ("cycles taskbar apps", True, False),
        "M-x": ("Quick Link menu", True, False),
        "M-.": ("Emoji picker", True, False),
        "M-;": ("Emoji picker", True, False),
        "M-/": ("IME reconversion", True, False),
        "M-:": ("IME reconversion (Win+VK_OEM_2 on AZERTY)", True, False),
        "M-+": ("Magnifier zoom in", True, False),
        "M--": ("Magnifier zoom out / taskbar app", True, False),
        "M-!": ("taskbar app (Win+Shift+1)", True, False),
        "M-$": ("taskbar app (Win+Shift+4)", True, False),
        "M-^": ("taskbar app (Win+Shift+6)", True, False),
        "M-\"": ("taskbar app (Win+3 on AZERTY)", True, False),
        "M-'": ("taskbar app (Win+4 on AZERTY)", True, False),
        "M-C": ("system hotkey (Win+Shift+C)", True, False),
        "M-R": ("system hotkey (Win+Shift+R)", True, False),
        "M-V": ("cycles notifications", True, False),
        "M-left": ("snaps window left", True, False),
        "M-right": ("snaps window right", True, False),
        "M-up": ("maximizes window", True, False),
        "M-down": ("minimizes window", True, False),
        "M-home": ("minimizes other windows", True, False),
        "M-C-left": ("previous virtual desktop", True, False),
        "M-C-right": ("next virtual desktop", True, False),
        "M-C-backspace": ("system hotkey", True, False),
        "M-C-[": ("system hotkey", True, False),
        "M-C-]": ("system hotkey", True, False),
        "M-A-left": ("system hotkey", True, False),
        "M-A-right": ("system hotkey", True, False),
        "M-A-up": ("system hotkey", True, False),
        "M-A-down": ("system hotkey", True, False),
        "C-A-delete": ("security screen", True, False),
        "C-S-escape": ("Task Manager", True, False),
    },
    "linux": {
        "A-tab": ("window switcher", True, False),
        "A-S-tab": ("window switcher", True, False),
        "M-tab": ("application switcher", True, False),
        "A-F4": ("closes the window", True, False),
        "A-F2": ("run command", True, False),
        "M-space": ("input source", True, False),
        "M-l": ("locks the session", True, False),
        "C-A-delete": ("log out", True, False),
        "C-A-t": ("terminal (Ubuntu)", True, False),
    },
}


INPUT_METHODS = {
    "ibus": {
        "M-.": "IBus emoji",
        "M-;": "IBus emoji",
        "C-U": "IBus Unicode input",
    },
    "fcitx": {
        "M-`": "Fcitx quick phrase",
        "M-;": "Fcitx quick phrase",
        "C-;": "Fcitx clipboard",
    },
}


def input_method():
    """The input method of the session under Linux ("ibus", "fcitx" or
    None), from $TMKBD_IM (linux/session.sh) or $QT_IM_MODULE."""
    im = os.environ.get("TMKBD_IM") or os.environ.get("QT_IM_MODULE") or ""
    for name in INPUT_METHODS:
        if im.startswith(name):
            return name
    return None


def _matches(seq, plat, index, value):
    table = RESERVED.get(plat, {})
    out = []
    for s in K.split_sequence(seq):
        if s in table and table[s][index] == value:
            out.append((s, table[s][0]))
    return out


def os_reserved(seq, plat):
    """Strokes of the sequence which the system takes, with the reasons."""
    return _matches(seq, plat, 1, True)


def not_typed(seq, plat):
    """Strokes of the sequence which the test must not type."""
    return _matches(seq, plat, 2, False)


def im_reserved(seq, plat):
    """Strokes of the sequence which the input method takes (Linux)."""
    if plat != "linux":
        return []
    table = INPUT_METHODS.get(input_method(), {})
    return [(s, table[s]) for s in K.split_sequence(seq) if s in table]
