#!/bin/sh
# Runs kbd_test.py in a headless graphical session:
#
#   [TMKBD_SESSION=wayland|x11] [TMKBD_IM=ibus|fcitx5|fcitx5-wayland] \
#     session.sh [kbd_test.py options]
#
# wayland (default): sway with the headless backend (no GPU and no input
#   device needed) and the configuration of sway.config (no key bindings);
#   the keys are typed with a virtual keyboard (injectors/wayland.py).
# x11: Xvfb, without window manager; the keys are typed with XTest
#   (injectors/x11.py).
#
# The keyboard layout is given by TMKBD_XKB_LAYOUT, TMKBD_XKB_VARIANT and
# TMKBD_XKB_OPTIONS (default: us).  Input methods, on a private session bus:
#   ibus            ibus-daemon with the keyboard engine of the layout, used
#                   by Qt through its IBus plug-in (QT_IM_MODULE=ibus)
#   fcitx5          fcitx5 with the keyboard of the layout, used by Qt through
#                   the plug-in of fcitx5-frontend-qt6 (QT_IM_MODULE=fcitx)
#   fcitx5-wayland  (Wayland) fcitx5 as input method of the compositor
#                   (input-method-v2), like GNOME and KDE do with IBus or
#                   Fcitx: Qt 6.7 and later talks to it with text-input-v3
#
# Works in the container of linux/Dockerfile (see run.sh) and on any Linux
# machine with sway or Xvfb.  The logs of the servers are written in
# $XDG_RUNTIME_DIR.

# Under Wayland, ibus-daemon quits when its parent is the process 1 (it then
# thinks that its parent died): when a container runs this script as its
# process 1, run it again as a child.
if [ $$ = 1 ]; then sh "$0" "$@"; exit $?; fi

HERE=$(cd "$(dirname "$0")" && pwd)
KBD=$(dirname "$HERE")
SESSION=${TMKBD_SESSION:-wayland}
IM=${TMKBD_IM:-none}
export TMKBD_IM="$IM"  # for kbdlib/reserved.py
LAYOUT=${TMKBD_XKB_LAYOUT:-us}
VARIANT=${TMKBD_XKB_VARIANT:-}
OPTIONS=${TMKBD_XKB_OPTIONS:-}

export XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR:-/tmp/tmkbd-runtime-$(id -u)}"
mkdir -p "$XDG_RUNTIME_DIR" && chmod 700 "$XDG_RUNTIME_DIR"
LOGS=$XDG_RUNTIME_DIR

pids=
cleanup () {
  for p in $pids; do kill "$p" 2>/dev/null; done
  for p in $pids; do wait "$p" 2>/dev/null; done
}
trap cleanup EXIT
trap 'exit 130' INT TERM

fail () {
  echo "$1:" >&2
  cat "$2" >&2
  exit 1
}

# wait_for COMMAND...: wait until COMMAND succeeds (10 seconds at most)
wait_for () {
  i=0
  while [ $i -lt 100 ]; do
    "$@" > /dev/null 2>&1 && return 0
    sleep 0.1
    i=$((i + 1))
  done
  return 1
}

case "$SESSION" in
wayland)
  unset DISPLAY WAYLAND_DISPLAY
  before=$(ls "$XDG_RUNTIME_DIR")
  WLR_BACKENDS=headless WLR_RENDERER=pixman WLR_LIBINPUT_NO_DEVICES=1 \
    sway --config "$HERE/sway.config" > "$LOGS/sway.log" 2>&1 &
  pids="$pids $!"
  new_socket () {
    for s in "$XDG_RUNTIME_DIR"/wayland-*; do
      case "$s" in *.lock) continue ;; esac
      name=$(basename "$s")
      if [ -S "$s" ] && ! echo "$before" | grep -qx "$name"; then
        echo "$name"
        return 0
      fi
    done
    return 1
  }
  wait_for new_socket || fail "sway did not start" "$LOGS/sway.log"
  export WAYLAND_DISPLAY="$(new_socket)"
  injector=wayland
  ;;
x11)
  unset WAYLAND_DISPLAY
  n=99
  while [ -e "/tmp/.X$n-lock" ]; do n=$((n + 1)); done
  # (-noreset: otherwise, the server resets itself, and forgets the layout
  # of setxkbmap, when its last client quits)
  Xvfb ":$n" -screen 0 1600x1000x24 -nolisten tcp -noreset \
    > "$LOGS/xvfb.log" 2>&1 &
  pids="$pids $!"
  export DISPLAY=":$n"
  wait_for xdpyinfo || fail "Xvfb did not start" "$LOGS/xvfb.log"
  setxkbmap -rules evdev -model pc105 -layout "$LAYOUT" \
            -variant "$VARIANT" -option "$OPTIONS" ||
    fail "setxkbmap failed" /dev/null
  injector=x11
  ;;
*)
  echo "unknown session TMKBD_SESSION=$SESSION (wayland or x11)" >&2
  exit 2
  ;;
esac

case "$IM" in
none) unset QT_IM_MODULE ;;
ibus|fcitx5|fcitx5-wayland)
  eval "$(dbus-launch --sh-syntax)"
  pids="$pids $DBUS_SESSION_BUS_PID"
  ;;
*)
  echo "unknown input method TMKBD_IM=$IM (ibus, fcitx5 or fcitx5-wayland)" >&2
  exit 2
  ;;
esac

case "$IM" in
ibus)
  ibus-daemon --replace --panel=disable > "$LOGS/ibus.log" 2>&1 &
  pids="$pids $!"
  wait_for ibus list-engine || fail "ibus-daemon did not start" "$LOGS/ibus.log"
  engine=$(ibus list-engine 2> /dev/null |
           sed -n "s/^ *\(xkb:$LAYOUT:$VARIANT:[a-z]*\) .*/\1/p" | head -n 1)
  [ -n "$engine" ] || fail "no IBus engine for the layout" /dev/null
  # ("ibus engine" also runs setxkbmap, which fails under Wayland)
  ibus engine "$engine" >> "$LOGS/ibus.log" 2>&1
  [ "$(ibus engine)" = "$engine" ] ||
    fail "cannot select the IBus engine" "$LOGS/ibus.log"
  export QT_IM_MODULE=ibus
  echo "input method:   IBus $(ibus version | sed 's/.* //'), engine $engine"
  ;;
fcitx5|fcitx5-wayland)
  # the configuration (only the keyboard of the layout) in a private
  # directory, which does not change the configuration of the user
  config="$XDG_RUNTIME_DIR/fcitx5-config"
  keyboard="$LAYOUT${VARIANT:+-$VARIANT}"
  mkdir -p "$config/fcitx5"
  cat > "$config/fcitx5/profile" <<EOF
[Groups/0]
Name=Default
Default Layout=$keyboard
DefaultIM=keyboard-$keyboard

[Groups/0/Items/0]
Name=keyboard-$keyboard
Layout=

[GroupOrder]
0=Default
EOF
  if [ "$IM" = fcitx5-wayland ]; then
    [ "$SESSION" = wayland ] ||
      { echo "TMKBD_IM=fcitx5-wayland needs a Wayland session" >&2; exit 2; }
    XDG_CONFIG_HOME="$config" fcitx5 --replace > "$LOGS/fcitx5.log" 2>&1 &
  else
    XDG_CONFIG_HOME="$config" fcitx5 --replace > "$LOGS/fcitx5.log" 2>&1 &
    export QT_IM_MODULE=fcitx
  fi
  pids="$pids $!"
  wait_for sh -c "dbus-send --session --print-reply \
      --dest=org.freedesktop.DBus /org/freedesktop/DBus \
      org.freedesktop.DBus.NameHasOwner string:org.fcitx.Fcitx5 | grep -q true" ||
    fail "fcitx5 did not start" "$LOGS/fcitx5.log"
  echo "input method:   Fcitx $(fcitx5 --version | sed 's/.* //') ($IM), keyboard-$keyboard"
  ;;
esac

python3 "$KBD/kbd_test.py" --injector "$injector" "$@"
exit $?
