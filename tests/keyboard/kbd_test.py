#!/usr/bin/env python3
"""Test that the documented keyboard shortcuts reach the TeXmacs editor.

The program launches TeXmacs with a temporary profile (look and feel chosen
on the command line), types every shortcut of shortcuts.json with *native*
key events of the platform, and checks that the editor receives exactly the
expected TeXmacs key strings (for instance "M-C-t" for Control+Command+T on
macOS).  Keystrokes are captured before they are executed, so the test never
runs any command.

Platforms (see injectors/):
  macOS    in-process NSEvent injector (no Accessibility permission needed)
  Windows  SendInput        (TeXmacs must stay in the foreground)
  Linux    XTest on X11 (TeXmacs must keep the keyboard focus), or a virtual
           keyboard under Wayland (see linux/ to run the test in Docker)

Examples:
  python3 kbd_test.py                       # all shortcuts
  python3 kbd_test.py --only 'M-|accent'    # subset (regular expression)
  python3 kbd_test.py --keys 'M-C-t N b' 'C-x C-s'   # ad hoc sequences

On macOS development builds, source the set-devel-paths script of the build
directory first (TEXMACS_PATH, GUILE_LOAD_PATH, ...).
"""

import argparse
import json
import os
import re
import shutil
import sys
import tempfile
import time

# do not leave __pycache__ directories in the source tree
sys.dont_write_bytecode = True
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

from kbdlib import keys as K                    # noqa: E402
from kbdlib import texmacs as TM                # noqa: E402
from kbdlib import reserved as R                # noqa: E402

TEST_SCM = os.path.join(TM.KBD_DIR, "scheme", "kbd-test.scm")
SHORTCUTS_JSON = os.path.join(TM.KBD_DIR, "shortcuts.json")
DEFAULT_LAF = {"macos": "macos", "windows": "windows", "linux": "gnome"}
SEP = "\x1f"

def make_injector(plat, comm_dir, get_pid, workdir, exe, forced=None):
    kind = forced or plat
    if kind == "macos":
        from injectors.macos import MacInjector
        return MacInjector(comm_dir, get_pid, workdir, exe)
    if kind == "windows":
        from injectors.windows import WindowsInjector
        return WindowsInjector(comm_dir, get_pid)
    if kind in ("linux", "x11"):
        from injectors.x11 import X11Injector
        return X11Injector(comm_dir, get_pid)
    if kind == "wayland":
        from injectors.wayland import WaylandInjector
        return WaylandInjector(comm_dir, get_pid, workdir)
    raise SystemExit("unknown injector %r" % kind)


def load_plan(args, plat):
    items = []
    if args.keys:
        for i, k in enumerate(args.keys):
            items.append({"id": "cli%03d" % (i + 1), "kind": "key*",
                          "source": k, "doc": "(command line)",
                          "category": "cli", "description": ""})
        return items
    with open(args.shortcuts, encoding="utf-8") as f:
        data = json.load(f)
    cats = set(args.category.split(","))
    rx = re.compile(args.only) if args.only else None
    for e in data["entries"]:
        if e["category"] not in cats:
            continue
        if rx:
            hay = " ".join([e["id"], e["doc"], e["source"],
                            e.get("resolved", {}).get(plat, {}).get("keys", "")])
            if not rx.search(hay):
                continue
        items.append(e)
    return items


def write_plan(items, path):
    body = " ".join("(%s %s %s)" % (TM.scheme_string(e["id"]),
                                    TM.scheme_string(e["kind"]),
                                    TM.scheme_string(e["source"]))
                    for e in items)
    with open(path, "w", encoding="latin-1", errors="replace") as f:
        f.write("(" + body + ")\n")


def read_results(path):
    res = {}
    if not os.path.exists(path):
        return res
    with open(path, "rb") as f:
        text = f.read().decode("latin-1")
    for line in text.split("\n"):
        if not line:
            continue
        p = line.split("\t")
        while len(p) < 6:
            p.append("")
        # key strings are 8 bit TeXmacs strings, the injector answers in UTF-8
        info = p[5].encode("latin-1").decode("utf-8", "replace")
        res[p[0]] = {"status": p[1], "keys": p[2],
                     "expected": p[3].split(" ") if p[3] else [],
                     "received": p[4].split(SEP) if p[4] else [],
                     "info": info}
    return res


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--texmacs", help="TeXmacs executable to test")
    ap.add_argument("--look-and-feel", help="look and feel (default: the "
                    "platform default: macos, windows or gnome)")
    ap.add_argument("--native-menubar", choices=("on", "off"),
                    help='value of "use native menubar" (default: the '
                    'TeXmacs default); with "on", the menus of macOS also '
                    'receive the keys (key equivalents)')
    ap.add_argument("--shortcuts", default=SHORTCUTS_JSON,
                    help="shortcut list produced by extract_shortcuts.py")
    ap.add_argument("--category", default="manual,changes,developer",
                    help="comma separated categories to test")
    ap.add_argument("--only", help="regular expression on id/doc/source/keys")
    ap.add_argument("--keys", nargs="+",
                    help="test these TeXmacs key sequences instead")
    ap.add_argument("--injector", help="force an injector (macos, windows, "
                    "x11, wayland)")
    ap.add_argument("--no-populate-menus", action="store_true",
                    help="(macOS) do not open the menus before testing")
    ap.add_argument("--unsafe", action="store_true",
                    help="also type the key combinations reserved by the "
                    "system which quit/hide the application, lock the "
                    "session, ... (see kbdlib/reserved.py)")
    ap.add_argument("--settle", type=int, default=150,
                    help="milliseconds to wait for late keys after each test")
    ap.add_argument("--debug", action="store_true",
                    help="enable the keyboard traces of TeXmacs (in the log)")
    ap.add_argument("--timeout", type=float, default=1800,
                    help="global timeout in seconds")
    ap.add_argument("--workdir", help="directory for temporary files")
    ap.add_argument("--keep", action="store_true", help="keep the work directory")
    ap.add_argument("--report", help="write a JSON report to this file")
    ap.add_argument("--verbose", "-v", action="store_true",
                    help="also list passing shortcuts")
    args = ap.parse_args()

    plat = TM.platform_name()
    laf = args.look_and_feel or DEFAULT_LAF[plat]
    exe = TM.find_texmacs(args.texmacs)
    workdir = args.workdir or tempfile.mkdtemp(prefix="tmkbd-test-")
    os.makedirs(workdir, exist_ok=True)
    comm = os.path.join(workdir, "comm")
    shutil.rmtree(comm, ignore_errors=True)
    os.makedirs(comm)

    items = load_plan(args, plat)
    # never type the system shortcuts which would quit or hide the
    # application, lock the session, ..., nor those of the input method
    # (kbdlib/reserved.py)
    skipped = []
    plan = []
    for e in items:
        k = e.get("resolved", {}).get(plat, {}).get("keys", e["source"])
        im = R.im_reserved(k, plat)
        e["os_reserved"] = R.os_reserved(k, plat) + im
        if im or (R.not_typed(k, plat) and not args.unsafe):
            skipped.append(e)
        else:
            plan.append(e)
    plan_path = os.path.join(workdir, "plan.scm")
    results_path = os.path.join(workdir, "results.tsv")
    write_plan(plan, plan_path)
    if os.path.exists(results_path):
        os.remove(results_path)

    home = os.path.join(workdir, "home")
    shutil.rmtree(home, ignore_errors=True)
    prefs = {
        "look and feel": laf,
    }
    if args.native_menubar:
        prefs["use native menubar"] = args.native_menubar
    TM.write_preferences(home, prefs)

    state = {"proc": None}
    injector = make_injector(plat, comm, lambda: state["proc"].pid, workdir,
                             exe, args.injector)
    env = {"TMKBD_DIR": comm, "TMKBD_PLAN": plan_path,
           "TMKBD_RESULTS": results_path,
           "TMKBD_DEBUG": "1" if args.debug else "0",
           "TMKBD_SETTLE": str(args.settle),
           "TMKBD_POPULATE_MENUS": "0" if args.no_populate_menus else "1"}
    if plat == "linux":
        env["QT_QPA_PLATFORM"] = "xcb"
    env.update(injector.env())

    log = os.path.join(workdir, "texmacs.log")
    print("TeXmacs:        %s" % exe)
    print("look and feel:  %s%s" % (
        laf, ", native menubar: %s" % args.native_menubar
        if args.native_menubar else ""))
    print("injector:       %s" % injector.name)
    print("shortcuts:      %d to test (%d reserved by the system or the "
          "input method, not typed)" % (len(plan), len(skipped)))
    print("work directory: %s" % workdir)
    sys.stdout.flush()

    t0 = time.time()
    state["proc"] = TM.launch(exe, home, TEST_SCM, env_extra=env, log_path=log)
    injector.start()
    try:
        finished = TM.wait(state["proc"], args.timeout)
    finally:
        injector.stop()
    res = read_results(results_path)
    dt = time.time() - t0
    if not res:
        print("\nno results (TeXmacs finished=%s); see %s" % (finished, log))
        return 2
    if "menus" in res:
        info = res.pop("menus")["info"]
        print("menus:          %s" % (info if args.verbose else info[:160]))

    # report; a key combination reserved by the system is not a failure of
    # TeXmacs (the result of the test is kept as information)
    counts = {}
    failures = []
    reserved = []
    menus = []
    for e in plan:
        r = res.get(e["id"])
        if r is None:
            r = {"status": "missing", "keys": "", "expected": [],
                 "received": [], "info": ""}
        if e["os_reserved"] and r["status"] in ("fail", "pass"):
            r["status"] = "reserved-" + r["status"]
            reserved.append(e)
        e["result"] = r
        counts[r["status"]] = counts.get(r["status"], 0) + 1
        if r["status"] in ("fail", "error", "missing"):
            failures.append(e)
        elif r["status"] == "menu":
            menus.append(e)
    print("\nresults after %.0f s: %s" % (dt, ", ".join(
        "%s=%d" % kv for kv in sorted(counts.items()))))

    def show(e):
        r = e["result"]
        src = e["source"] if e["kind"] != "shortcut" else e["source"]
        print("  [%s] %-28s %s" % (r["status"].upper(), r["keys"][:28],
                                   "(%s: %s)" % (e["doc"], src[:40])))
        if e.get("os_reserved"):
            print("      reserved by the system: %s" % "; ".join(
                "%s = %s" % x for x in e["os_reserved"]))
        if r["status"] not in ("pass", "reserved-pass"):
            print("      expected: %s" % " ".join(r["expected"]))
            print("      received: %s" % "  ".join(repr(x) for x in r["received"]))
        if r["info"] and r["status"] not in ("pass", "reserved-pass"):
            print("      injected: %s" % r["info"][:400])

    if failures:
        print("\nFAILURES (%d):" % len(failures))
        seen = set()
        for e in failures:
            key = (e["result"]["keys"], tuple(e["result"]["received"]))
            if key in seen:
                continue
            seen.add(key)
            show(e)
    if menus:
        print("\nTAKEN BY NATIVE MENU ITEMS (%d, which run their commands "
              "instead of the editor; not counted as failures):" % len(menus))
        for e in menus:
            show(e)
    if reserved:
        print("\nRESERVED BY THE SYSTEM (%d, not counted as failures):"
              % len(reserved))
        for e in reserved:
            show(e)
    if skipped:
        print("\nNOT TYPED (%d, reserved by the system or the input method):"
              % len(skipped))
        for e in skipped:
            k = e.get("resolved", {}).get(plat, {}).get("keys", e["source"])
            print("  %-28s (%s: %s) %s" % (k[:28], e["doc"], e["source"][:40],
                  "; ".join("%s = %s" % x for x in
                            R.not_typed(k, plat) + R.im_reserved(k, plat))))
    if args.verbose:
        print("\nPASSED:")
        for e in plan:
            if e["result"]["status"] == "pass":
                show(e)
    if args.report:
        with open(args.report, "w", encoding="utf-8") as f:
            json.dump({"platform": plat, "look_and_feel": laf,
                       "native_menubar": args.native_menubar or "default",
                       "counts": counts,
                       "not_typed": [e["id"] for e in skipped],
                       "results": [{"id": e["id"], "doc": e["doc"],
                                    "kind": e["kind"], "source": e["source"],
                                    **e["result"]} for e in plan]},
                      f, ensure_ascii=False, indent=1)
        print("\nreport written to %s" % args.report)
    if not args.keep and not args.workdir:
        shutil.rmtree(workdir, ignore_errors=True)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
