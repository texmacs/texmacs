#!/usr/bin/env python3
"""Extract all keyboard shortcuts from the TeXmacs documentation.

The English documentation (TeXmacs/doc/**/*.en.tm) mentions shortcuts with
the markup ``<key|...>``, ``<key*|...>``, ``<prefix|...>`` and
``<shortcut|(command)>``.  This script collects them together with their
documentation context, asks TeXmacs itself (one run per look and feel) to
resolve them into concrete key sequences, and writes

  * shortcuts.json            machine readable list (used by kbd_test.py)
  * KEYBOARD_SHORTCUTS.md     human readable reference

Usage:
  python3 extract_shortcuts.py [--texmacs PATH] [--no-resolve]

The resolution step launches TeXmacs with a temporary profile; it needs a
graphical session (on macOS development builds, first source the
set-devel-paths script of the build directory).
"""

import argparse
import datetime
import json
import os
import re
import sys
import tempfile

# do not leave __pycache__ directories in the source tree
sys.dont_write_bytecode = True
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

from kbdlib import keys as K                                     # noqa: E402
from kbdlib import reserved as R                                 # noqa: E402
from kbdlib import texmacs as TM                                 # noqa: E402
from kbdlib.tmformat import (KEY_TAGS, find_body, load_encodings,  # noqa: E402
                             read_tm_file, squash_spaces, tm_to_unicode,
                             tree_text, tree_text_raw)

DOC_DIR = os.path.join(TM.TEXMACS_DIR, "doc")
OUT_JSON = os.path.join(TM.KBD_DIR, "shortcuts.json")
OUT_MD = os.path.join(TM.KBD_DIR, "KEYBOARD_SHORTCUTS.md")
RESOLVE_SCM = os.path.join(TM.KBD_DIR, "scheme", "kbd-resolve.scm")

# Look and feels for which shortcuts are resolved (column name, preference)
LOOK_AND_FEELS = [("macos", "macos"), ("windows", "windows"), ("linux", "gnome")]

SECTION_TAGS = {
    "section", "section*", "subsection", "subsection*", "subsubsection",
    "subsubsection*", "paragraph", "paragraph*", "subparagraph",
    "subparagraph*", "chapter", "chapter*",
}

# ---------------------------------------------------------------------------
# Documentation walker
# ---------------------------------------------------------------------------


def category_of(rel):
    if rel.startswith("main/") or rel.startswith("about/welcome/"):
        return "manual"
    if rel.startswith("about/changes/"):
        return "changes"
    return "developer"


def command_label(cmd):
    """Short readable label for a ``<shortcut|(command)>``."""
    c = squash_spaces(cmd)
    m = re.match(r"^\(kbd-select-if-active (.*)\)$", c)
    if m:
        c = "(" + m.group(1) + ")"
    return c


def key_source(node):
    return squash_spaces(tree_text_raw(node[1])) if len(node) > 1 else ""


def render_key_in_text(node):
    label = node[0]
    src = key_source(node)
    if label == "shortcut":
        return "`" + tm_to_unicode(command_label(src)) + "`"
    return "`" + tm_to_unicode(src) + "`"


MARK = "⁣KEYMARK⁣"


def sentence_around(paragraph, target):
    """Sentence of ``paragraph`` that mentions the key node ``target``."""
    def renderer(node):
        if node is target:
            return MARK
        return render_key_in_text(node)
    text = squash_spaces(tree_text(paragraph, renderer))
    if MARK not in text:
        return ""
    parts = re.split(r"(?<=[.!?;])\s+(?=[A-Z`(*“\"])", text)
    for p in parts:
        if MARK in p:
            s = p.replace(MARK, render_key_in_text(target))
            if len(s) > 320:
                pos = s.find(render_key_in_text(target))
                start = max(0, pos - 150)
                s = ("…" if start > 0 else "") + s[start:start + 300] + "…"
            return s
    return ""


def contains_key(t):
    if isinstance(t, str):
        return False
    if t and t[0] in KEY_TAGS:
        return True
    return any(contains_key(c) for c in t[1:])


def cell_text(cell):
    return squash_spaces(tree_text(cell, render_key_in_text))


def row_description(cells, index):
    """Description of the key in cell ``index`` of a table row."""
    def ok(i):
        return 0 <= i < len(cells) and not contains_key(cells[i]) and cell_text(cells[i])
    if ok(index + 1):
        return cell_text(cells[index + 1])
    if ok(index - 1):
        return cell_text(cells[index - 1])
    others = [cell_text(c) for i, c in enumerate(cells)
              if i != index and not contains_key(c) and cell_text(c)]
    return " — ".join(others)


class Walker:
    def __init__(self, rel):
        self.rel = rel
        self.title = ""
        self.section = ""
        self.entries = []

    def add(self, node, ctx):
        kind = node[0]
        src = key_source(node)
        if not src:
            return
        desc = ""
        if ctx.get("explain") is not None:
            desc = squash_spaces(tree_text(ctx["explain"], render_key_in_text))
        elif ctx.get("row") is not None:
            desc = row_description(ctx["row"], ctx["cell"])
        if not desc and ctx.get("paragraph") is not None:
            desc = sentence_around(ctx["paragraph"], node)
        if len(desc) > 320:
            desc = desc[:317] + "…"
        self.entries.append({
            "doc": self.rel,
            "category": category_of(self.rel),
            "title": self.title,
            "section": self.section,
            "kind": kind,
            "source": src,
            "description": desc,
            "caption": ctx.get("caption", ""),
        })

    def walk(self, t, ctx):
        if isinstance(t, str) or not t:
            return
        label = t[0]
        args = t[1:]
        if label in KEY_TAGS:
            self.add(t, ctx)
            return
        if label == "tmdoc-title" and args:
            self.title = squash_spaces(tree_text(args[0], render_key_in_text))
            self.section = ""
            return
        if label in SECTION_TAGS and args:
            self.section = squash_spaces(tree_text(args[0], render_key_in_text))
            for a in args:
                self.walk(a, dict(ctx, paragraph=t))
            return
        if label == "document":
            for child in args:
                if isinstance(child, list) and child and child[0] in SECTION_TAGS:
                    self.walk(child, ctx)
                else:
                    self.walk(child, dict(ctx, paragraph=child))
            return
        if label == "row":
            for i, cell in enumerate(args):
                self.walk(cell, dict(ctx, row=args, cell=i, explain=None))
            return
        if label in ("big-table", "small-table") and len(args) >= 2:
            cap = squash_spaces(tree_text(args[-1], render_key_in_text))
            for a in args[:-1]:
                self.walk(a, dict(ctx, caption=cap))
            self.walk(args[-1], ctx)
            return
        if label in ("explain", "explain*") and len(args) >= 2:
            self.walk(args[0], dict(ctx, explain=args[1]))
            self.walk(args[1], dict(ctx, explain=None))
            return
        for a in args:
            self.walk(a, ctx)


def collect(doc_dir):
    entries = []
    files = []
    for root, _dirs, names in os.walk(doc_dir):
        for n in names:
            if n.endswith(".en.tm"):
                files.append(os.path.join(root, n))
    files.sort()
    for path in files:
        with open(path, "rb") as f:
            raw = f.read()
        if not re.search(rb"<(key|key\*|shortcut|prefix)\|", raw):
            continue
        rel = os.path.relpath(path, doc_dir).replace(os.sep, "/")
        tree = read_tm_file(path)
        body = find_body(tree)
        w = Walker(rel)
        w.walk(body if body is not None else tree, {})
        entries.extend(w.entries)
    return entries


def merge_duplicates(entries):
    """Keep one entry per (page, kind, source); prefer the best description."""
    merged = {}
    order = []
    for e in entries:
        key = (e["doc"], e["kind"], e["source"])
        if key not in merged:
            merged[key] = dict(e, mentions=1)
            order.append(key)
        else:
            m = merged[key]
            m["mentions"] += 1
            if not m["description"] and e["description"]:
                m["description"] = e["description"]
                m["section"] = e["section"] or m["section"]
    out = [merged[k] for k in order]
    for i, e in enumerate(out):
        e["id"] = "k%04d" % (i + 1)
    return out


# ---------------------------------------------------------------------------
# Resolution through TeXmacs
# ---------------------------------------------------------------------------


def resolve(entries, exe, look_and_feel, workdir, timeout):
    """Run TeXmacs once for ``look_and_feel`` and resolve all shortcuts."""
    data_in = os.path.join(workdir, "resolve-in-%s.scm" % look_and_feel)
    data_out = os.path.join(workdir, "resolve-out-%s.tsv" % look_and_feel)
    items = " ".join("(%s %s %s)" % (TM.scheme_string(e["id"]),
                                     TM.scheme_string(e["kind"]),
                                     TM.scheme_string(e["source"]))
                     for e in entries)
    with open(data_in, "w", encoding="latin-1") as f:
        f.write("(" + items + ")\n")
    if os.path.exists(data_out):
        os.remove(data_out)
    home = os.path.join(workdir, "home-" + look_and_feel)
    TM.write_preferences(home, {
        "look and feel": look_and_feel,
        "use experimental keyboard patches": "on",
    })
    log = os.path.join(workdir, "resolve-%s.log" % look_and_feel)
    proc = TM.launch(exe, home, RESOLVE_SCM,
                     env_extra={"TMKBD_RESOLVE_IN": data_in,
                                "TMKBD_RESOLVE_OUT": data_out},
                     log_path=log)
    finished = TM.wait(proc, timeout)
    if not os.path.exists(data_out):
        raise SystemExit("TeXmacs did not produce %s (finished=%s, log: %s)"
                         % (data_out, finished, log))
    result = {}
    with open(data_out, "rb") as f:
        for line in f.read().decode("latin-1").split("\n"):
            if not line:
                continue
            parts = line.split("\t")
            while len(parts) < 3:
                parts.append("")
            result[parts[0]] = {"keys": parts[1],
                                "contexts": [c for c in parts[2].split(",") if c]}
    return result


# ---------------------------------------------------------------------------
# Output
# ---------------------------------------------------------------------------

PLATFORM_TITLES = {"macos": "macOS", "windows": "Windows",
                   "linux": "Linux (GNOME/KDE)"}

CATEGORY_TITLES = [
    ("manual", "User manual"),
    ("changes", "Release notes"),
    ("developer", "Developer documentation (examples)"),
]


def md_escape(s):
    return s.replace("|", "\\|").replace("<", "&lt;").replace(">", "&gt;")


def md_code(s):
    if s == "":
        return ""
    s = s.replace("|", "\\|")
    if "`" in s:
        return "`` " + s + " ``"
    return "`" + s + "`"


def notation_of(e):
    if e["kind"] == "shortcut":
        return md_code(tm_to_unicode(command_label(e["source"])))
    return md_code(tm_to_unicode(e["source"]))


def platform_cell(e, plat):
    r = e.get("resolved", {}).get(plat)
    if not r:
        return ""
    keys = tm_to_unicode(r["keys"])
    if not keys:
        return "—"
    txt = md_code(K.render_sequence(keys, plat))
    if (not r["contexts"] and e["kind"] != "prefix"
            and not K.is_modifier_only(keys)):
        txt += " ⚠"
    if R.os_reserved(keys, plat):
        txt += " 🚫"
    return txt


def contexts_cell(e):
    ctxs = []
    for plat in ("macos", "windows", "linux"):
        r = e.get("resolved", {}).get(plat)
        if r:
            for c in r["contexts"]:
                if c not in ctxs:
                    ctxs.append(c)
    return ", ".join(ctxs)


def anchor(s):
    a = re.sub(r"[^\w\- ]", "", s.lower()).strip().replace(" ", "-")
    return a


def write_markdown(entries, path, resolved_platforms):
    now = datetime.date.today().isoformat()
    L = []
    L.append("# TeXmacs keyboard shortcuts")
    L.append("")
    L.append("This file lists every keyboard shortcut mentioned in the English "
             "documentation of TeXmacs (`TeXmacs/doc/**/*.en.tm`). It is "
             "generated by `tests/keyboard/extract_shortcuts.py` (last run: %s); "
             "do not edit it by hand." % now)
    L.append("")
    L.append("The concrete keys are computed by TeXmacs itself for each look and "
             "feel (`Edit → Preferences → General → Look and feel`), exactly as "
             "the documentation renders them. The same list is stored in "
             "`shortcuts.json` and is used by `kbd_test.py`, which checks that "
             "the shortcuts really reach the editor when the preference "
             "`use experimental keyboard patches` is on.")
    L.append("")
    L.append("## Conventions")
    L.append("")
    L.append("| TeXmacs notation | macOS | Windows | Linux |")
    L.append("|---|---|---|---|")
    L.append("| `S-` | ⇧ Shift | Shift | Shift |")
    L.append("| `C-` | ⌃ Control | Ctrl | Ctrl |")
    L.append("| `A-` | ⌥ Option | Alt | Alt |")
    L.append("| `M-` | ⌘ Command | Win (Windows key) | Super/Meta |")
    L.append("")
    L.append("* A key sequence such as `M-C-t N b` means: press the first chord, "
             "release, then press the following keys one after the other.")
    L.append("* Upper case letters mean Shift + letter (`N` = Shift+n).")
    L.append("* `var` is the variant key (Tab), `S-var` cycles backwards.")
    L.append("* Abstract prefixes used by the documentation (`cmd`, `altcmd`, "
             "`std`, `special`, `extra`, `accent:…`, `structured:…`, `math:…`, "
             "`text:…`, `table`, `symbol`, …) depend on the look and feel; they "
             "are defined in `TeXmacs/progs/texmacs/keyboard/prefix-kbd.scm`.")
    L.append("* On macOS the Escape key can replace Option: `escape x` = `A-x`, "
             "`escape escape x` = `C-x`, `escape escape escape x` = `M-x` "
             "(see `man-conventions`).")
    L.append("* ⚠ means that TeXmacs has no binding for this sequence in the "
             "tested contexts (plain text, math, table, code). This is normal for "
             "prefixes, examples and context specific shortcuts (graphics, "
             "sessions, …), but may also reveal outdated documentation.")
    L.append("* — means that no key is bound to the documented command for "
             "this look and feel.")
    L.append("* 🚫 means that the operating system reserves the key "
             "combination by default, so that TeXmacs does not receive it "
             "(see [Conflicts with the operating systems]"
             "(#conflicts-with-the-operating-systems)).")
    L.append("* **Contexts**: editing contexts in which the sequence is bound "
             "(any look and feel).")
    if not resolved_platforms:
        L.append("* The concrete keys have not been resolved (script run with "
                 "`--no-resolve`).")
    L.append("")

    # statistics
    n = len(entries)
    L.append("**%d shortcuts** documented in **%d pages**." %
             (n, len({e["doc"] for e in entries})))
    L.append("")

    # table of contents
    L.append("## Contents")
    L.append("")
    L.append("* [Conflicts with the operating systems]"
             "(#conflicts-with-the-operating-systems)")
    for cat, cat_title in CATEGORY_TITLES:
        pages = []
        for e in entries:
            if e["category"] == cat and e["doc"] not in [p[0] for p in pages]:
                pages.append((e["doc"], e["title"] or e["doc"]))
        if not pages:
            continue
        L.append("* **%s**" % cat_title)
        for doc, title in pages:
            L.append("  * [%s](#%s)" % (md_escape(title), anchor(title + " " + doc)))
    L.append("")

    # shortcuts that the operating systems take
    L.append("## Conflicts with the operating systems")
    L.append("")
    L.append("The following documented shortcuts use key combinations that "
             "the operating system (or its desktop) reserves by default "
             "(list in `tests/keyboard/kbdlib/reserved.py`). They cannot work "
             "unless the system shortcut is disabled or TeXmacs binds other "
             "keys.")
    L.append("")
    L.append("| Platform | Keys | Reserved for | Notation | Page |")
    L.append("|---|---|---|---|---|")
    nconf = 0
    for plat, _ in LOOK_AND_FEELS:
        for e in entries:
            keys = tm_to_unicode(e.get("resolved", {}).get(plat, {})
                                 .get("keys", ""))
            conflicts = R.os_reserved(keys, plat) if keys else []
            if not conflicts:
                continue
            nconf += 1
            L.append("| %s | %s | %s | %s | `%s` |" % (
                PLATFORM_TITLES[plat],
                md_code(K.render_sequence(keys, plat)),
                md_escape(", ".join(sorted({c[1] for c in conflicts}))),
                notation_of(e), e["doc"]))
    if nconf == 0:
        L.append("| | | (none) | | |")
    L.append("")

    header = ["Notation"] + [PLATFORM_TITLES[p] for p, _ in LOOK_AND_FEELS] + \
             ["Description", "Contexts"]
    for cat, cat_title in CATEGORY_TITLES:
        cat_entries = [e for e in entries if e["category"] == cat]
        if not cat_entries:
            continue
        L.append("# %s" % cat_title)
        L.append("")
        docs = []
        for e in cat_entries:
            if e["doc"] not in docs:
                docs.append(e["doc"])
        for doc in docs:
            page = [e for e in cat_entries if e["doc"] == doc]
            title = page[0]["title"] or doc
            L.append('<a id="%s"></a>' % anchor(title + " " + doc))
            L.append("")
            L.append("## %s" % md_escape(title))
            L.append("")
            L.append("Source: `TeXmacs/doc/%s`" % doc)
            L.append("")
            sections = []
            for e in page:
                if e["section"] not in sections:
                    sections.append(e["section"])
            for sec in sections:
                if sec:
                    L.append("### %s" % md_escape(sec))
                    L.append("")
                L.append("| " + " | ".join(header) + " |")
                L.append("|" + "---|" * len(header))
                for e in page:
                    if e["section"] != sec:
                        continue
                    desc = md_escape(e["description"]) if e["description"] else ""
                    if e["kind"] == "prefix":
                        desc = ("*(prefix)* " + desc).strip()
                    row = [notation_of(e)]
                    row += [platform_cell(e, p) for p, _ in LOOK_AND_FEELS]
                    row += [desc, contexts_cell(e)]
                    L.append("| " + " | ".join(row) + " |")
                L.append("")
    with open(path, "w", encoding="utf-8") as f:
        f.write("\n".join(L))


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--texmacs", help="TeXmacs executable to use")
    ap.add_argument("--no-resolve", action="store_true",
                    help="do not run TeXmacs to resolve the concrete keys")
    ap.add_argument("--timeout", type=float, default=240,
                    help="timeout for each TeXmacs run (seconds)")
    ap.add_argument("--workdir", help="directory for temporary files")
    ap.add_argument("--json", default=OUT_JSON, help="output JSON file")
    ap.add_argument("--markdown", default=OUT_MD, help="output Markdown file")
    ap.add_argument("--from-json", action="store_true",
                    help="only regenerate the Markdown file from the JSON file")
    args = ap.parse_args()

    load_encodings(TM.TEXMACS_DIR)
    if args.from_json:
        with open(args.json, encoding="utf-8") as f:
            data = json.load(f)
        entries = data["entries"]
        resolved = sorted({p for e in entries for p in e.get("resolved", {})})
        write_markdown(entries, args.markdown, resolved)
        print("wrote %s" % args.markdown)
        return

    entries = merge_duplicates(collect(DOC_DIR))
    print("found %d shortcuts in the documentation" % len(entries))

    resolved = []
    if not args.no_resolve:
        exe = TM.find_texmacs(args.texmacs)
        workdir = args.workdir or tempfile.mkdtemp(prefix="tmkbd-resolve-")
        os.makedirs(workdir, exist_ok=True)
        for plat, laf in LOOK_AND_FEELS:
            print("resolving shortcuts for look and feel '%s'..." % laf)
            res = resolve(entries, exe, laf, workdir, args.timeout)
            for e in entries:
                if e["id"] in res:
                    e.setdefault("resolved", {})[plat] = res[e["id"]]
            resolved.append(plat)

    data = {
        "generated": datetime.datetime.now().isoformat(timespec="seconds"),
        "source": "TeXmacs/doc/**/*.en.tm",
        "look_and_feels": dict(LOOK_AND_FEELS),
        "entries": [dict(e, source_unicode=tm_to_unicode(e["source"]),
                         description=e["description"])
                    for e in entries],
    }
    with open(args.json, "w", encoding="utf-8") as f:
        json.dump(data, f, ensure_ascii=False, indent=1)
    write_markdown(entries, args.markdown, resolved)
    print("wrote %s and %s" % (args.json, args.markdown))


if __name__ == "__main__":
    main()
