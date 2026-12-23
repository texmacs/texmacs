# Keyboard shortcut tests

This directory checks that the keyboard shortcuts documented in the TeXmacs
manual really reach the editor, by typing them with native key events in a
running TeXmacs.

| File | Role |
|---|---|
| `extract_shortcuts.py` | Collects every `<key|…>`, `<key*|…>`, `<prefix|…>` and `<shortcut|(…)>` of `TeXmacs/doc/**/*.en.tm`, asks TeXmacs to resolve them for the macOS, Windows and GNOME look and feels, and writes `shortcuts.json` and `KEYBOARD_SHORTCUTS.md` |
| `KEYBOARD_SHORTCUTS.md` | Generated reference of all documented shortcuts (do not edit) |
| `kbd_test.py` | Launches TeXmacs, types the shortcuts and reports what the editor received |
| `scheme/kbd-test.scm` | TeXmacs side of the test (loaded with `texmacs -x`) |
| `scheme/kbd-resolve.scm` | TeXmacs side of `extract_shortcuts.py` |
| `injectors/` | Platform specific code that types the keys |
| `kbdlib/` | Shared Python code: `.tm` reader, key notation, launching TeXmacs, keys reserved by the operating systems |

## Running the tests

On macOS development builds, first set up the environment of the build
directory (the scripts launch `TeXmacs/bin/texmacs.bin` from this source
tree; use `--texmacs` or `$TMKBD_TEXMACS` for another executable):

```sh
cd /path/to/builder && source set-devel-paths
cd texmacs/src/tests/keyboard

python3 kbd_test.py                          # all shortcuts, patches on
python3 kbd_test.py --patches off            # same with the default code
python3 kbd_test.py --only 'accent|M-A-'     # subset (regex on id/page/keys)
python3 kbd_test.py --keys 'M-!' 'C-^' 'math l ^'   # ad hoc key sequences
python3 kbd_test.py --native-menubar on      # also exercise the native menus
python3 kbd_test.py --report report.json -v  # JSON report, list passes too
```

`--patches` sets the preference `use experimental keyboard patches`, and
`--look-and-feel` the look and feel (default: the one of the platform).  The
test uses a temporary TeXmacs profile: your own preferences are not touched.
It takes about four minutes for the 749 documented shortcuts.

While the test runs, every key that reaches `keyboard-press` is recorded and
**not executed**, so that no command is run (on macOS, the actions of native
menu items started by keys are blocked too).  Do not use the keyboard or the
mouse during the test (on Windows and Linux, TeXmacs must keep the focus).

### Statuses

* `pass`: the editor received exactly the expected key sequence;
* `fail`: it received something else (shown with what was injected);
* `skip`: nothing to type (prefix such as `A-C-`, or a key that cannot be
  produced, e.g. the hyper modifier);
* `reserved-pass` / `reserved-fail`: the keys are reserved by the operating
  system (see `kbdlib/reserved.py`): real users cannot type them, whatever
  TeXmacs does.  They are not counted as failures;
* `menu` (macOS, mostly with `--native-menubar on`): a native menu item took
  the keys, so that the menu item runs its command instead of the editor
  (the test blocks the command), or the system beeps because the menu item
  is disabled, as in other macOS applications (`Undo` in an empty document).
  Not counted as a failure; a key received by both the editor and a menu
  item is a failure (the command would run twice);
* not typed: system shortcuts that would quit or hide the application, lock
  the session, … (use `--unsafe` to type them anyway).

The exit code is 1 when there are failures.

## Updating the list of shortcuts

```sh
python3 extract_shortcuts.py              # needs a graphical session
python3 extract_shortcuts.py --from-json  # only regenerate the Markdown
```

## How the keys are typed

| Platform | Injector | Notes |
|---|---|---|
| macOS | `injectors/macos/kbd_inject.m`, compiled on the fly with `clang` and loaded with `DYLD_INSERT_LIBRARIES` | Posts `NSEvent`s inside the TeXmacs process, so that they follow the path of real keystrokes (menus key equivalents, `QNSView`, input method, Qt).  No Accessibility permission is needed, but the executable must not use the hardened runtime (development builds are fine).  The text input system does not compose dead keys for synthesized events, so the injector completes "dead key, space" itself, as the system does for real keys.  The actions of native menu items started by keys are blocked and reported (`menu` status). |
| Windows | `injectors/windows.py` (`SendInput`) | Not tested yet. |
| Linux | `injectors/x11.py` (XTest, X11 or XWayland; TeXmacs is started with `QT_QPA_PLATFORM=xcb`) | Not tested yet. |

Characters are looked up in the *current* keyboard layout, like a user
would type them: `M-!` is typed as Command+Shift+1 on a U.S. layout, and
characters that need a dead key (`^` with the U.S. International layout)
are typed as "dead key, space".

### Writing an injector for another platform

An injector implements a small file protocol (see the header of
`scheme/kbd-test.scm`): TeXmacs writes `request.txt` then `request.go` in
`$TMKBD_DIR`; the injector types the strokes and answers with
`response.txt` then `response.go`.  Each request line is either

* `stroke<TAB>MODS<TAB>KEY`: `MODS` is made of the letters `S`, `C`, `A`,
  `M` (TeXmacs modifiers) and `KEY` is a UTF-8 character or a TeXmacs key
  name (`return`, `F5`, `left`, …), or
* `reset` (bring the TeXmacs window to the front, end pending compositions)
  or `populate-menus` (macOS: open every menu once, so that the native
  menus know their key equivalents).

The easiest way is to derive from `injectors.FileProtocolInjector` and to
implement `stroke(mods, key)` (and `reset()` if needed), then register the
class in `make_injector()` of `kbd_test.py`.  The meaning of `C-`, `A-` and
`M-` depends on the platform: on macOS `C-` is Control, `A-` Option and `M-`
Command; elsewhere `C-` is Ctrl, `A-` Alt and `M-` the Windows/Super key.

## Experimental keyboard patches under macOS

With `use experimental keyboard patches` on, the Qt plug-in of TeXmacs
handles the keys as follows under macOS (`src/Plugins/Qt/QTMWidget.cpp`,
`QTMKeyboardEvent.cpp`, `src/Plugins/MacOS/mac_utilities.mm`):

* shortcuts (Command or Control combinations, special keys such as arrows,
  Tab or Return) are handled when Qt sends `ShortcutOverride`, and the input
  method is bypassed for them;
* keys that give text are handled after the input method, so that dead keys
  and input methods for Asian languages work as without the patches;
* the character of Command/Control combinations is computed from the native
  key code and the current keyboard layout: Shift is taken into account
  (`M-!`, `M-Z` with layouts whose Command layer ignores Shift), dead keys
  give their character (`C-^`, `M-"`), and Option is kept as `A-` unless it
  types an ASCII character (`M-A-]`, `A-C-=`);
* the `ShortcutOverride` events that native menus send before dispatching a
  key are ignored, so that keys are not handled twice;
* AppKit windows keep the key down events of Command+Tab combinations (only
  their key up events reach Qt): an event monitor sends them directly to the
  view with the keyboard focus (`mac_install_filter` in `mac_utilities.mm`;
  without the patches, the older filter of this function converts all Tab
  keys into Qt events).  Real users usually cannot type these combinations
  anyway, since the application switcher of macOS takes them.

With native menus (`use native menubar`), AppKit gives the keys to a menu
item when it recognizes its key equivalent but Qt does not (e.g. `M-?`,
typed as Command+Shift+/ with layouts whose Command layer ignores Shift), or
when the menu item is disabled (the system beeps).  This does not depend on
the keyboard patches; `--native-menubar on` reports these keys as `menu`.
