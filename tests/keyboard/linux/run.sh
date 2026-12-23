#!/bin/sh
# Keyboard shortcut test of TeXmacs under Linux, in Docker:
#
#   tests/keyboard/linux/run.sh [kbd_test.py options]
#
# 1. builds the image of linux/Dockerfile (Ubuntu 24.04 and Qt 6.4 by
#    default, see TMKBD_BASE);
# 2. exports the source tree with "svn export" (local changes included), the
#    embedded Guile (tm-guile188) and the test harness as it is, and compiles
#    TeXmacs in a Docker volume (tmkbd-build by default); only the files which
#    changed are copied, so that the next builds are incremental;
# 3. runs kbd_test.py in a headless Wayland or X11 session (linux/session.sh)
#    and copies its output and report.json to $TMKBD_OUT (default:
#    ./tmkbd-linux).
#
# Environment:
#   TMKBD_BASE         base image: ubuntu:noble (default, Qt 6.4) or
#                      debian:trixie (Qt 6.8); each one has its own image and
#                      build volume
#   TMKBD_SESSION      wayland (default) or x11
#   TMKBD_IM           input method: ibus, fcitx5 or fcitx5-wayland (default:
#                      none, see linux/session.sh)
#   TMKBD_XKB_LAYOUT, TMKBD_XKB_VARIANT, TMKBD_XKB_OPTIONS
#                      keyboard layout (default: us)
#   TMKBD_DEAD_KEYS    "prefer": type the characters which need AltGr with a
#                      dead key of the layout when there is one
#   TMKBD_OUT          directory of the results
#   TMKBD_JOBS         make -j (default: 4)
# "docker volume rm tmkbd-build" forces a complete rebuild.  On macOS, Docker
# can be provided by Colima (see tests/keyboard/README.md).

set -e
HERE=$(cd "$(dirname "$0")" && pwd)
KBD=$(dirname "$HERE")
SRC=$(cd "$KBD/../.." && pwd)
BASE=${TMKBD_BASE:-ubuntu:noble}
if [ "$BASE" = ubuntu:noble ]; then
  IMAGE=texmacs-kbd-linux
  VOLUME=tmkbd-build
else
  tag=$(echo "$BASE" | tr -c 'a-z0-9\n' '-')
  IMAGE=texmacs-kbd-linux-$tag
  VOLUME=tmkbd-build-$tag
fi
OUT=${TMKBD_OUT:-$PWD/tmkbd-linux}
JOBS=${TMKBD_JOBS:-4}

echo "building the image $IMAGE ($BASE)"
docker build -q --build-arg BASE="$BASE" -t "$IMAGE" "$HERE" > /dev/null

echo "exporting $SRC"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT INT TERM
svn export -q --force "$SRC" "$tmp/src"
if [ -d "$SRC/tm-guile188/.svn" ]; then
  svn export -q --force "$SRC/tm-guile188" "$tmp/src/tm-guile188"
fi
rm -rf "$tmp/src/tests/keyboard"
cp -R "$KBD" "$tmp/src/tests/keyboard"

echo "compiling TeXmacs in the volume $VOLUME"
tar -C "$tmp/src" -cf - . | docker run --rm -i -v "$VOLUME:/build" "$IMAGE" \
  sh -c 'set -e
    rm -rf /build/export && mkdir -p /build/export /build/src
    # (no warnings for the extended attributes of the tar of macOS)
    tar -C /build/export --warning=no-unknown-keyword -xf -
    # copy the changed files only, without their dates (incremental make)
    rsync -rlpD --checksum /build/export/ /build/src/
    cd /build/src
    if [ ! -f config.status ] || [ configure -nt config.status ]; then
      ./configure --with-guile=embedded18 > /build/configure.log 2>&1
    fi
    if ! make -j'"$JOBS"' > /build/make.log 2>&1; then
      grep -E "error|Error" /build/make.log | tail -20
      exit 1
    fi'

echo "running the test"
status=0
docker run --rm -v "$VOLUME:/build" -e TMKBD_SESSION -e TMKBD_IM \
  -e TMKBD_XKB_LAYOUT -e TMKBD_XKB_VARIANT -e TMKBD_XKB_OPTIONS \
  -e TMKBD_DEAD_KEYS "$IMAGE" sh -c '
    rm -rf /build/out && mkdir -p /build/out
    { /build/src/tests/keyboard/linux/session.sh \
        --report /build/out/report.json "$@" 2>&1
      echo $? > /build/out/status; } | tee /build/out/output.txt
    exit $(cat /build/out/status)' sh "$@" \
  || status=$?
mkdir -p "$OUT"
docker run --rm -v "$VOLUME:/build" "$IMAGE" tar -C /build/out -cf - . \
  | tar -C "$OUT" -xf -
echo "results in $OUT"
exit $status
