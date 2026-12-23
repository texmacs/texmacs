"""Minimal reader for the TeXmacs ``.tm`` file format.

This is a direct port of ``tm_reader`` (src/Data/Convert/Texmacs/fromtm.cpp),
restricted to what is needed to analyse the documentation.  Trees are
represented as follows:

  * a string leaf is a Python ``str`` (still in TeXmacs' internal encoding,
    i.e. Cork bytes decoded as latin-1, with symbols written as ``<name>``);
  * a compound node is a Python ``list`` ``[label, child1, child2, ...]``.

Use :func:`tm_to_unicode` to convert string leaves to readable Unicode.
"""

import os
import re

# ---------------------------------------------------------------------------
# Reader
# ---------------------------------------------------------------------------


class TmReader:
    def __init__(self, buf):
        self.buf = buf
        self.pos = 0
        self.last = ""

    # -- low level ----------------------------------------------------------

    def skip_blank(self):
        n = 0
        buf = self.buf
        while self.pos < len(buf):
            c = buf[self.pos]
            if c in " \t\r":
                self.pos += 1
                continue
            if c == "\n":
                n += 1
                self.pos += 1
                continue
            break
        return n

    def skip_spaces(self):
        while self.pos < len(self.buf) and self.buf[self.pos] in " \t":
            self.pos += 1

    def read_char(self):
        buf = self.buf
        while self.pos + 1 < len(buf) and buf[self.pos] == "\\" and buf[self.pos + 1] == "\n":
            self.pos += 2
            self.skip_spaces()
        if self.pos >= len(buf):
            return ""
        self.pos += 1
        return buf[self.pos - 1]

    def read_next(self):
        old_pos = self.pos
        c = self.read_char()
        if c == "":
            return c
        if c in "\t\n\r ":
            self.pos -= 1
            return " " if self.skip_blank() <= 1 else "\n"
        if c == "<":
            old_pos = self.pos
            c = self.read_char()
            if c == "":
                return ""
            if c == "#":
                return "<#"
            if c in "\\|/":
                return "<" + c
            self.pos = old_pos
            return "<"
        if c in "|>":
            return c
        r = []
        self.pos = old_pos
        while True:
            old_pos = self.pos
            c = self.read_char()
            if c == "":
                return "".join(r)
            if c == "\\":
                if self.pos < len(self.buf) and self.buf[self.pos] == "\\":
                    r.append("\\\\")
                    self.pos += 1
                else:
                    r.append(c + self.read_char())
            elif c in "\t\r\n <|>":
                break
            else:
                r.append(c)
        self.pos = old_pos
        return "".join(r)

    @staticmethod
    def decode(s):
        r = []
        i = 0
        n = len(s)
        while i < n:
            if i + 1 < n and s[i] == "\\":
                i += 1
                c = s[i]
                if c == ";":
                    pass
                elif c == "0":
                    r.append("\0")
                elif c == "t":
                    r.append("\t")
                elif c == "r":
                    r.append("\r")
                elif c == "n":
                    r.append("\n")
                elif c == "\\":
                    r.append("\\")
                elif "@" <= c < "`":
                    r.append(chr(ord(c) - ord("@")))
                else:
                    r.append(c)
            else:
                r.append(s[i])
            i += 1
        return "".join(r)

    def read_function_name(self):
        name = self.decode(self.read_next())
        while True:
            self.last = self.read_next()
            if self.last in ("", "|", ">"):
                break
        return name

    # -- trees --------------------------------------------------------------

    def read_apply(self, name, skip_flag):
        t = [name]
        closed = not skip_flag
        while self.pos < len(self.buf):
            sub_flag = skip_flag and (self.last == "" or self.last[-1] != "|")
            if sub_flag:
                self.skip_blank()
            t.append(self.read(sub_flag))
            if self.last in ("/>", "/|"):
                closed = True
            if closed and self.last in (">", "/>"):
                break
        return t

    def read(self, skip_flag):
        D = ["document"]
        C = ["concat"]
        state = {"S": "", "spc": False, "ret": False}

        def flush():
            if state["spc"]:
                state["S"] += " "
            if state["S"] != "":
                if len(C) == 1 or not isinstance(C[-1], str):
                    C.append(state["S"])
                else:
                    C[-1] += state["S"]
                state["S"] = ""
                state["spc"] = False
            if state["ret"]:
                if len(C) == 1:
                    D.append("")
                elif len(C) == 2:
                    D.append(C[1])
                else:
                    D.append(list(C))
                del C[1:]
                state["ret"] = False

        while True:
            self.last = self.read_next()
            last = self.last
            if last in ("", "|", ">"):
                break
            if last[0] == "<":
                if last[-1] == "\\":
                    flush()
                    name = self.read_function_name()
                    self.last = "\\>" if self.last == ">" else "\\|"
                    C.append(self.read_apply(name, True))
                elif last[-1] == "|":
                    self.read_function_name()
                    self.last = "|>" if self.last == ">" else "||"
                    break
                elif last[-1] == "/":
                    self.read_function_name()
                    self.last = "/>" if self.last == ">" else "/|"
                    break
                elif last[-1] == "#":
                    r = []
                    buf = self.buf
                    while self.pos + 2 < len(buf) and buf[self.pos] != ">":
                        r.append(chr(int(buf[self.pos:self.pos + 2], 16)))
                        self.pos += 2
                    if self.pos < len(buf) and buf[self.pos] == ">":
                        self.pos += 1
                    flush()
                    C.append(["raw-data", "".join(r)])
                    self.last = self.read_next()
                    break
                else:
                    flush()
                    name = self.decode(self.read_next())
                    sep = ">"
                    if name == ">":
                        name = ""
                    else:
                        sep = self.read_next()
                    if sep == "|":
                        self.last = "|"
                        C.append(self.read_apply(name, False))
                    else:
                        C.append([name])
            elif last == " ":
                state["spc"] = True
            elif last == "\n":
                state["ret"] = True
            else:
                flush()
                state["S"] += self.decode(last)
                if state["S"] == "" and len(C) == 1:
                    C.append("")

        if skip_flag:
            state["spc"] = state["ret"] = False
        flush()
        if len(C) == 2:
            D.append(C[1])
        elif len(C) > 2:
            D.append(list(C))
        if len(D) == 1:
            return ""
        if len(D) == 2 and not skip_flag:
            return D[1]
        return D


def parse_tm(text):
    """Parse the contents of a .tm file (as a latin-1 decoded string)."""
    return TmReader(text).read(True)


def read_tm_file(path):
    with open(path, "rb") as f:
        data = f.read()
    return parse_tm(data.decode("latin-1"))


def find_body(tree):
    """Return the ``body`` of a parsed document (or the tree itself)."""
    if isinstance(tree, list):
        if tree[0] == "body" and len(tree) > 1:
            return tree[1]
        for child in tree[1:]:
            r = find_body(child)
            if r is not None:
                return r
    return None


# ---------------------------------------------------------------------------
# Encodings: Cork and TeXmacs symbols -> Unicode
# ---------------------------------------------------------------------------

_CORK = None
_SYMBOLS = None


def _load_pairs(path):
    pairs = []
    if not os.path.exists(path):
        return pairs
    with open(path, "rb") as f:
        for raw in f:
            line = raw.decode("latin-1").strip()
            if not line.startswith("("):
                continue
            m = re.match(r'\("((?:[^"\\]|\\.)*)"\s+"((?:[^"\\]|\\.)*)"\)', line)
            if m:
                pairs.append((m.group(1), m.group(2)))
    return pairs


def _hexes_to_str(s):
    # "#E9" or "#0041#0301" -> characters
    out = []
    for h in s.split("#"):
        if h:
            try:
                out.append(chr(int(h, 16)))
            except ValueError:
                return None
    return "".join(out)


def load_encodings(texmacs_dir):
    """Load the conversion tables shipped in TeXmacs/langs/encoding."""
    global _CORK, _SYMBOLS
    enc = os.path.join(texmacs_dir, "langs", "encoding")
    _CORK = {}
    for a, b in _load_pairs(os.path.join(enc, "corktounicode.scm")):
        if a.startswith("#") and len(a) == 3:
            u = _hexes_to_str(b)
            if u is not None:
                _CORK[int(a[1:], 16)] = u
    _SYMBOLS = {}
    for name in ("tmuniversaltounicode.scm", "symbol-unicode-oneway.scm",
                 "symbol-unicode-math.scm"):
        for a, b in _load_pairs(os.path.join(enc, name)):
            if a.startswith("<") and a.endswith(">"):
                u = _hexes_to_str(b)
                if u is not None and a not in _SYMBOLS:
                    _SYMBOLS[a] = u


_SYMBOL_FALLBACK = {
    "<less>": "<", "<gtr>": ">", "<nobracket>": "", "<nosymbol>": "",
    "<noplus>": "", "<nocomma>": "", "<nospace>": "", "<backslash>": "\\",
}


def tm_to_unicode(s):
    """Convert a TeXmacs string (Cork + <symbols>) to Unicode."""
    if _CORK is None:
        raise RuntimeError("load_encodings() must be called first")
    out = []
    i = 0
    n = len(s)
    while i < n:
        c = s[i]
        if c == "<":
            j = s.find(">", i + 1)
            if j > i:
                sym = s[i:j + 1]
                if sym.startswith("<#"):
                    try:
                        out.append(chr(int(sym[2:-1], 16)))
                        i = j + 1
                        continue
                    except ValueError:
                        pass
                if sym in _SYMBOL_FALLBACK:
                    out.append(_SYMBOL_FALLBACK[sym])
                    i = j + 1
                    continue
                if sym in _SYMBOLS:
                    out.append(_SYMBOLS[sym])
                    i = j + 1
                    continue
                if re.match(r"^<[A-Za-z0-9\-_.]+>$", sym):
                    out.append(sym)
                    i = j + 1
                    continue
            out.append("<")
            i += 1
            continue
        code = ord(c)
        if code >= 128 or code < 32:
            out.append(_CORK.get(code, c))
        else:
            out.append(c)
        i += 1
    return "".join(out)


# ---------------------------------------------------------------------------
# Plain text rendering of documentation trees
# ---------------------------------------------------------------------------

KEY_TAGS = ("key", "key*", "shortcut", "prefix")

_SKIP_TAGS = {
    "cwith", "twith", "tmdoc-copyright", "tmdoc-license", "label",
    "image", "specific", "hidden", "flag", "assign", "style", "initial",
    "references", "auxiliary", "collection", "associate", "raw-data",
    "small-figure", "big-figure",
}

_INLINE_SPACE_TAGS = {"cell", "row"}


def tree_text(t, key_renderer=None):
    """Return a readable plain-text version of a documentation tree."""
    if isinstance(t, str):
        return tm_to_unicode(t)
    if not t:
        return ""
    label = t[0]
    args = t[1:]
    if label in KEY_TAGS and args:
        if key_renderer:
            return key_renderer(t)
        return "`" + tm_to_unicode(squash_spaces(tree_text_raw(args[0]))) + "`"
    if label in _SKIP_TAGS:
        return ""
    if label == "menu":
        return "**" + " → ".join(tree_text(a, key_renderer) for a in args) + "**"
    if label in ("submenu", "subsubmenu"):
        return " → ".join(tree_text(a, key_renderer) for a in args)
    if label in ("markup", "tag"):
        return "`<" + "".join(tree_text(a, key_renderer) for a in args) + ">`"
    if label in ("verbatim", "scm", "cpp", "shell", "code", "samp",
                 "tt", "kbd", "src-var", "src-arg"):
        txt = "".join(tree_text(a, key_renderer) for a in args)
        return "`" + txt + "`" if txt else ""
    if label in ("hlink", "hyper-link", "hlink*", "branch"):
        return tree_text(args[0], key_renderer) if args else ""
    if label in ("big-table", "small-table", "big-figure"):
        return tree_text(args[-1], key_renderer) if args else ""
    if label in ("document",):
        return "\n".join(tree_text(a, key_renderer) for a in args)
    if label in ("concat",):
        return "".join(tree_text(a, key_renderer) for a in args)
    if label in ("math", "with"):
        return tree_text(args[-1], key_renderer) if args else ""
    if label in ("nbsp",):
        return " "
    if label in ("nbhyph",):
        return "-"
    if label in ("render-key",):
        return "`" + "".join(tree_text(a, key_renderer) for a in args) + "`"
    if not args:
        if label in _ZERO_ARITY_TEXT:
            return _ZERO_ARITY_TEXT[label]
        if re.match(r"^[A-Z][A-Za-z]*TeX[A-Za-z]*$", label):
            return label
        return ""
    sep = " " if label in _INLINE_SPACE_TAGS else ""
    return sep.join(tree_text(a, key_renderer) for a in args)


_ZERO_ARITY_TEXT = {
    "TeXmacs": "TeXmacs", "LaTeX": "LaTeX", "TeX": "TeX", "BibTeX": "BibTeX",
    "scheme": "Scheme", "python": "Python", "c++": "C++", "pari": "Pari",
    "maxima": "Maxima", "mathemagix": "Mathemagix", "tmhtml": "Html",
    "next-line": " ", "new-line": " ", "nbsp": " ", "nbhyph": "-",
    "item": "• ", "emdash": "—", "endash": "–",
}


def tree_text_raw(t):
    """Concatenate the raw (still TeXmacs encoded) strings of a tree."""
    if isinstance(t, str):
        return t
    if not t:
        return ""
    if t[0] in ("document",):
        return " ".join(tree_text_raw(a) for a in t[1:])
    return "".join(tree_text_raw(a) for a in t[1:])


def squash_spaces(s):
    return re.sub(r"\s+", " ", s).strip()
