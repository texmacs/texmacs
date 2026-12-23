"""TeXmacs key strings: parsing and human readable rendering.

A TeXmacs key *sequence* is a space separated list of key *strokes*, e.g.
``"M-C-t N b"``.  Each stroke is a list of modifier prefixes followed by a
base key: ``S-`` (shift), ``C-`` (control), ``A-`` (alt / option),
``M-`` (meta / command / windows) and ``H-`` (hyper), e.g. ``"C-S-tab"``.

Base keys are either a single character (case sensitive: ``"A"`` means
shift+a) or a named key such as ``"return"``, ``"F5"`` or ``"pageup"``.
"""

import re

MODIFIERS = ("S-", "C-", "A-", "M-", "H-")

NAMED_KEYS = {
    "space", "tab", "return", "enter", "escape", "backspace", "delete",
    "insert", "home", "end", "pageup", "pagedown", "left", "right", "up",
    "down", "capslock", "menu", "print", "pause", "scrolllock", "sysreq",
    "help", "section", "select", "execute", "stop", "clear",
} | {"F%d" % i for i in range(1, 36)}

# Characters that TeXmacs writes with a symbolic name inside key strings
SYMBOLIC_CHARS = {"<less>": "<", "<gtr>": ">"}


def split_sequence(seq):
    """Split a key sequence into strokes (TeXmacs uses single spaces)."""
    return [s for s in seq.split(" ") if s != ""]


def parse_stroke(stroke):
    """Return (modifiers, base) for a stroke, e.g. ("C-S-", "tab")."""
    mods = []
    rest = stroke
    while len(rest) > 2 and rest[:2] in MODIFIERS:
        mods.append(rest[:2])
        rest = rest[2:]
    return mods, rest


_MODS_ONLY = re.compile(r"^(?:[SCAMH]-)+$")


def is_modifier_only(seq):
    """True for notations such as ``"C-"`` or ``"S-"`` that name a prefix."""
    strokes = split_sequence(seq)
    if not strokes:
        return True
    return bool(_MODS_ONLY.match(strokes[-1]))


def base_char(base):
    """Return the character typed for a base key, or None for named keys."""
    if base in SYMBOLIC_CHARS:
        return SYMBOLIC_CHARS[base]
    if base in NAMED_KEYS:
        return None
    if len(base) == 1:
        return base
    return None


def is_typeable_stroke(stroke):
    mods, base = parse_stroke(stroke)
    if base in NAMED_KEYS or base in SYMBOLIC_CHARS:
        return True
    return len(base) == 1


def is_typeable_sequence(seq):
    strokes = split_sequence(seq)
    return bool(strokes) and all(is_typeable_stroke(s) for s in strokes)


# ---------------------------------------------------------------------------
# Rendering
# ---------------------------------------------------------------------------

_MAC_MODS = {"C-": "⌃", "A-": "⌥", "S-": "⇧", "M-": "⌘", "H-": "Hyper-"}
_MAC_ORDER = ("C-", "A-", "S-", "M-", "H-")
_MAC_KEYS = {
    "return": "↩", "enter": "⌤", "tab": "⇥", "space": "Space",
    "escape": "⎋", "backspace": "⌫", "delete": "⌦", "left": "←",
    "right": "→", "up": "↑", "down": "↓", "home": "↖", "end": "↘",
    "pageup": "⇞", "pagedown": "⇟", "capslock": "⇪", "clear": "⌧",
}

_PC_MODS = {"C-": "Ctrl", "A-": "Alt", "S-": "Shift", "H-": "Hyper"}
_PC_ORDER = ("C-", "A-", "S-", "M-", "H-")
_PC_KEYS = {
    "return": "Return", "enter": "Enter", "tab": "Tab", "space": "Space",
    "escape": "Esc", "backspace": "Backspace", "delete": "Delete",
    "left": "Left", "right": "Right", "up": "Up", "down": "Down",
    "home": "Home", "end": "End", "pageup": "PageUp",
    "pagedown": "PageDown", "insert": "Insert", "capslock": "CapsLock",
}


def _render_base(base, keys_table, shift_symbol):
    if base in keys_table:
        return keys_table[base], False
    if base in SYMBOLIC_CHARS:
        return SYMBOLIC_CHARS[base], False
    if len(base) == 1 and base.isalpha() and base.isascii():
        if base.islower():
            return base.upper(), False
        return base, True  # upper case letter = shift + letter
    return base, False


def render_stroke(stroke, platform):
    """Render one stroke for ``platform`` in ("macos", "windows", "linux")."""
    mods, base = parse_stroke(stroke)
    if platform == "macos":
        txt, add_shift = _render_base(base, _MAC_KEYS, "⇧")
        mset = set(mods)
        if add_shift:
            mset.add("S-")
        return "".join(_MAC_MODS[m] for m in _MAC_ORDER if m in mset) + txt
    meta = "Win" if platform == "windows" else "Super"
    txt, add_shift = _render_base(base, _PC_KEYS, "Shift")
    mset = set(mods)
    if add_shift:
        mset.add("S-")
    names = [(_PC_MODS.get(m) or meta) for m in _PC_ORDER if m in mset]
    return "+".join(names + [txt])


def render_sequence(seq, platform):
    if seq is None:
        return ""
    strokes = split_sequence(seq)
    if not strokes:
        return ""
    if is_modifier_only(seq):
        # a bare modifier such as "C-" or "M-A-" (possibly after a prefix)
        head = " ".join(render_stroke(s, platform) for s in strokes[:-1])
        mods, _ = parse_stroke(strokes[-1] + "x")
        if platform == "macos":
            tail = "".join(_MAC_MODS[m] for m in _MAC_ORDER if m in mods) + "…"
        else:
            meta = "Win" if platform == "windows" else "Super"
            tail = "+".join([(_PC_MODS.get(m) or meta)
                             for m in _PC_ORDER if m in mods]) + "+…"
        return (head + " " + tail).strip()
    return " ".join(render_stroke(s, platform) for s in strokes)
