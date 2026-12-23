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
| `linux/` | Runs the test under Linux in a headless Wayland (sway) or X11 (Xvfb) session, with or without input method (IBus, Fcitx 5), in Docker: `run.sh`, `Dockerfile`, `session.sh`, `sway.config` |

## Running the tests

On macOS development builds, first set up the environment of the build
directory (the scripts launch `TeXmacs/bin/texmacs.bin` from this source
tree; use `--texmacs` or `$TMKBD_TEXMACS` for another executable):

```sh
cd /path/to/builder && source set-devel-paths
cd texmacs/src/tests/keyboard

python3 kbd_test.py                          # all shortcuts
python3 kbd_test.py --only 'accent|M-A-'     # subset (regex on id/page/keys)
python3 kbd_test.py --keys 'M-!' 'C-^' 'math l ^'   # ad hoc key sequences
python3 kbd_test.py --native-menubar on      # also exercise the native menus
python3 kbd_test.py --report report.json -v  # JSON report, list passes too
```

`--look-and-feel` sets the look and feel (default: the one of the
platform).  The test uses a temporary TeXmacs profile: your own preferences
are not touched.  It takes about four minutes for the 749 documented
shortcuts.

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
  the session, … (use `--unsafe` to type them anyway), and under Linux the
  keys of the input method given by `$TMKBD_IM` or `$QT_IM_MODULE` (IBus:
  `M-.` and `M-;` for emojis, `C-U` for Unicode input; Fcitx: `` M-` `` and
  `M-;` for quick phrases, `C-;` for the clipboard), which start a mode that
  also takes the next keys: these ones are never typed.

The exit code is 1 when there are failures.

### Linux (Wayland and X11)

Under Linux, the test runs in a headless graphical session inside a Docker
container, so that it needs neither a Linux desktop nor the focus.  From any
machine with Docker and Subversion:

```sh
tests/keyboard/linux/run.sh --unsafe                  # Wayland, U.S. layout
TMKBD_XKB_LAYOUT=fr tests/keyboard/linux/run.sh --unsafe
TMKBD_XKB_LAYOUT=us TMKBD_XKB_VARIANT=intl TMKBD_DEAD_KEYS=prefer \
  tests/keyboard/linux/run.sh --unsafe
TMKBD_SESSION=x11 TMKBD_IM=ibus tests/keyboard/linux/run.sh --unsafe
TMKBD_BASE=debian:trixie tests/keyboard/linux/run.sh --unsafe     # Qt 6.8
```

`run.sh` compiles TeXmacs from the working copy (local changes included) in
the Docker volume `tmkbd-build` (the first build takes a while, the next
ones only recompile what changed), then runs `kbd_test.py` with the given
options; its output and `report.json` are copied to `./tmkbd-linux`
(`$TMKBD_OUT`).  `--unsafe` is harmless in the container: neither the
compositor nor the X server has key bindings, so that the keys reserved by
the Linux desktops (`M-l`, `M-tab`, …, see `kbdlib/reserved.py`) are typed
and reach TeXmacs.  The environment variables choose the test setup:

* `TMKBD_BASE`: the Docker image, `ubuntu:noble` (default: Ubuntu 24.04, Qt
  6.4.2) or `debian:trixie` (Debian 13, Qt 6.8.2), each one with its own
  build volume (`tmkbd-build-debian-trixie`);
* `TMKBD_SESSION`: `wayland` (default: sway with its headless backend,
  without GPU nor input device; the keys are typed with a virtual keyboard)
  or `x11` (Xvfb without window manager; the keys are typed with XTest);
* `TMKBD_IM`: the input method, on a private session bus.  By default there
  is none, and Qt composes the dead keys itself; `ibus` (the IBus engine of
  the layout) and `fcitx5` (the keyboard of the layout) are used through the
  plug-ins of Qt (`QT_IM_MODULE`); `fcitx5-wayland` (Wayland only) runs
  Fcitx 5 as input method of the compositor (protocol `input-method-v2`),
  like GNOME and KDE do with IBus or Fcitx: Qt 6.7 and later talks to it with
  `text-input-v3`;
* `TMKBD_XKB_LAYOUT`, `TMKBD_XKB_VARIANT` and `TMKBD_XKB_OPTIONS`: the
  keyboard layout (XKB names, default `us`);
* `TMKBD_DEAD_KEYS`: by default, the characters are typed without dead keys
  whenever the layout allows it (`^` is AltGr+9 on a French keyboard); with
  `prefer`, the characters which need AltGr are rather typed with a dead key
  of the layout when there is one, like most users do: `^` is typed as "dead
  key, space", and `C-^` as Control with the dead key alone.

On macOS, Docker can be provided by Colima:

```sh
brew install colima docker docker-buildx
mkdir -p ~/.docker/cli-plugins
ln -sf "$(brew --prefix)/opt/docker-buildx/bin/docker-buildx" ~/.docker/cli-plugins/
colima start --cpu 6 --memory 6 --disk 40
```

On a Linux machine with sway or Xvfb (and the build dependencies of
`linux/Dockerfile`), the test can also be run without Docker, after
compiling TeXmacs: `tests/keyboard/linux/session.sh [options]` starts a
headless session for the test (same environment variables), and
`kbd_test.py --injector wayland` uses the current session of a compositor
based on wlroots.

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
| Linux (Wayland) | `injectors/wayland.py` and `injectors/wayland/kbd_wl_inject.c`, compiled on the fly with `cc` and `wayland-scanner`; TeXmacs is started with `QT_QPA_PLATFORM=wayland` | A virtual keyboard (protocol `zwp_virtual_keyboard_v1` of the compositors based on wlroots, such as sway; GNOME and KDE do not have it) with a real XKB keymap: the compositor sends its keys to TeXmacs like those of a physical keyboard, and Qt translates them with xkbcommon.  Tested in a headless sway (`linux/`). |
| Linux (X11) | `injectors/x11.py` (XTest, X11 or XWayland; TeXmacs is started with `QT_QPA_PLATFORM=xcb`) | Tested with Xvfb (`linux/`, `TMKBD_SESSION=x11`); without window manager, the injector gives the focus to the TeXmacs window itself. |

Characters are looked up in the *current* keyboard layout, like a user
would type them: `M-!` is typed as Command+Shift+1 on a U.S. layout, and
characters that need a dead key (`^` with the U.S. International layout
under macOS) are typed as "dead key, space" (under Linux, see also
`TMKBD_DEAD_KEYS` above).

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

## Keyboard handling with Qt 6 under macOS

With Qt 6, the Qt plug-in of TeXmacs handles the keys as follows under macOS
(`QTM_QT6_KEYBOARD` in `src/Plugins/Qt/QTMWidget.cpp`,
`QTMKeyboardEvent.cpp` and `src/Plugins/MacOS/mac_utilities.mm`; this was
the preference `use experimental keyboard patches`, Qt 4 and Qt 5 keep the
former handling):

* shortcuts (Command or Control combinations, special keys such as arrows,
  Tab or Return) are handled when Qt sends `ShortcutOverride`, and the input
  method is bypassed for them;
* keys that give text are handled after the input method, so that dead keys
  and input methods for Asian languages work as with the former handling;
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
  with Qt 4 and Qt 5, the older filter of this function converts all Tab
  keys into Qt events).  Real users usually cannot type these combinations
  anyway, since the application switcher of macOS takes them.

With native menus (`use native menubar`), AppKit gives the keys to a menu
item when it recognizes its key equivalent but Qt does not (e.g. `M-?`,
typed as Command+Shift+/ with layouts whose Command layer ignores Shift), or
when the menu item is disabled (the system beeps).  This does not depend on
the keyboard handling of TeXmacs; `--native-menubar on` reports these keys
as `menu`.

## Keyboard handling with Qt 6 under Linux (X11 and Wayland)

Qt gives each key press to the input method before sending it to the
application.  When no other input method is configured, the one of Qt that
composes dead keys (the `compose` input context, whose code the Wayland
plug-in of Qt 6.7 and later also uses) takes the dead keys even when they
are combined with Control, Alt or Super.  With the former handling (which
Qt 4 and Qt 5 keep), `A-^` (Alt and the ^ dead key of a French keyboard) or
`M-"` (Super, Shift and the ' dead key of the U.S. International layout)
therefore never reach TeXmacs, and the pending dead key changes the next key
(Alt+^ then e gives `ê`).

With Qt 6, the Qt plug-in of TeXmacs handles the keys as follows under X11
and Wayland (`QTM_XKB_KEYBOARD` in `src/Plugins/Qt/QTMWidget.cpp` and
`QTMKeyboardEvent.cpp`):

* the keys are handled when Qt sends `ShortcutOverride`, and the `KeyPress`
  events which follow are ignored;
* only the release of a dead key taken by the input method reaches TeXmacs:
  when a dead key is released with Control, Alt or Super and its press was
  not received, the input method is reset (it forgets the pending dead key)
  and the key is handled at its release.  Fcitx 5 shows the pending dead key
  in its pre-edit and commits its pre-edit when it is reset: the text which
  the dead key added to the pre-edit is then dropped;
* dead keys combined with Control, Alt or Super give the character typed
  with "dead key, space" (`` ` ' ^ ~ " ``), like under macOS and Windows,
  instead of the accent prefixes `grave`, `acute`, `hat`, `tilde` and
  `umlaut`.

Results with `linux/run.sh --unsafe` (749 shortcuts; in every run, 83
shortcuts are skipped, `M-l`, `M-space` and `M-tab` are reserved by GNOME but
reach TeXmacs, and `F14` cannot be typed since the default XKB keymaps have
no F14 key).  "With dead keys" means `TMKBD_DEAD_KEYS=prefer`: 10 shortcuts
are then typed with a dead key of the French layout, 4 of them with Control,
Alt or Super (37 and 22 with the U.S. International layout).  IBus and
Fcitx are used through the plug-ins of Qt (`QT_IM_MODULE`), except in the
line "Fcitx in the compositor" (`TMKBD_IM=fcitx5-wayland`):

| Qt | Session | Input method | Layouts | Result |
|---|---|---|---|---|
| 6.4.2 (Ubuntu 24.04) | Wayland | none | `us`; `fr` and `us` `intl` with dead keys | 662 pass, 0 fail |
| 6.4.2 | X11 | none | `us`; `fr` and `us` `intl`, with and without dead keys | 662 pass, 0 fail |
| 6.4.2 | Wayland | IBus 1.5.29 | `fr` with dead keys | 659 pass, 0 fail |
| 6.4.2 | X11 | IBus 1.5.29 | `fr` and `us` `intl` with dead keys | 659 pass, 0 fail |
| 6.4.2 | Wayland | Fcitx 5.1.7 | `fr` with dead keys | 657 pass, 0 fail |
| 6.4.2 | X11 | Fcitx 5.1.7 | `fr` and `us` `intl` with dead keys | 657 pass, 0 fail |
| 6.8.2 (Debian 13) | Wayland | none | `us`; `fr` and `us` `intl` with dead keys | 662 pass, 0 fail |
| 6.8.2 | X11 | none | `fr` and `us` `intl` with dead keys | 662 pass, 0 fail |
| 6.8.2 | X11 | IBus 1.5.32 | `fr` with dead keys | 659 pass, 0 fail |
| 6.8.2 | X11 | Fcitx 5.1.12 | `fr` with dead keys | 657 pass, 0 fail |
| 6.8.2 | Wayland | Fcitx 5.1.12 in the compositor | `fr` with dead keys | 655 pass, 2 fail |

The shortcuts which the input method takes are not typed (see the statuses
above): `M-;` and `M-.` (`accent:abovedot`) with IBus, `M-;` and `` M-` ``
(also `accent:grave`) with Fcitx.  They cannot work unless these keys are
changed in the configuration of the input method.

With the former handling (Wayland, Qt 6.4), the dead keys combined with
Control, Alt or Super failed: 4 failures with the French layout and dead
keys (`M-^`, `A-^`, `M-^ e`), 22 with the U.S. International one (`M-'`,
`` M-` ``, `A-"`, `A-~`, `M-~ a`, …); the other configurations above already
passed.

Limits:

* Fcitx 5 as input method of the Wayland compositor (as KDE Plasma runs it;
  Qt 6.7 and later then talks to it with `text-input-v3` when `QT_IM_MODULE`
  is not set) composes Alt and a dead key itself, and keeps both the press
  and the release of the dead key: TeXmacs only receives the pre-edit, so
  that `A-^` does not work and the pending ^ is inserted before the next key
  (the 2 failures), as in the other applications.  Control and Super with a
  dead key work.  With `QT_IM_MODULE=fcitx`, Qt uses the plug-in of Fcitx
  instead, and `A-^` works.
* Not tested: the desktops themselves (GNOME and KDE do not provide the
  virtual keyboard protocol of the injector), the input methods for Asian
  languages (only the keyboard engines of IBus and Fcitx are tested), and
  Windows.
* Qt sends the text composed by the input method at once but queues the key
  events: keys typed faster than TeXmacs handles them may be reordered
  around a dead key, so that the injector waits 10 ms after each stroke,
  like the X11 and Windows ones.
