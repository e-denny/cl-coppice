#!/usr/bin/env bash
# SPDX-FileCopyrightText: 2026 Edgar Denny
# SPDX-License-Identifier: GPL-3.0-or-later
#
# The phase-5 gate's second half (clause 27): the GPU draws the same frame pixman
# draws (D70).
#
#   tests/c-client/wayland-scale-client.c  -> the client (compiled here)
#   tests/c-client/wayland-damage-client.c -> the cache case's client (compiled here)
#   scripts/render-equivalence.lisp        -> the same scene on both renderers, compared
#
# A real libwayland client's buffer goes through the GL texture path at 1:1, magnified,
# at buffer scale 2 and through two transforms; then a scene with an opaque stack, a
# translucent veil and the software cursor goes through the solid and bitmap paths.
# Every frame is drawn twice -- once by the reference renderer, once by the GPU -- and
# the bytes compared exactly.
#
# The seventh case is the per-buffer texture cache (D81): a client that changes one
# small rectangle at a time, drawn by both renderers, with every frame compared *and*
# the GPU's upload counters checked -- a full repaint after a 10x6 change must read 240
# octets, and a full repaint of an unchanged buffer must read none.
#
# Requires cc, wayland-client headers and libpixman.  A machine with no usable EGL
# answers 77, which is a skip: the reference renderer is what the framework requires.

set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

runtime_dir="$(mktemp -d "${TMPDIR:-/tmp}/cl-wayland-equiv.XXXXXX")"
chmod 700 "$runtime_dir"
client="$runtime_dir/wayland-scale-client"
damage_client="$runtime_dir/wayland-damage-client"
log="$runtime_dir/gate.log"

cleanup() { rm -rf "$runtime_dir"; }
trap cleanup EXIT

fail() {
  printf 'render-equivalence: %s\n' "$*" >&2
  [ -f "$log" ] && tail -n 80 "$log" | sed 's/^/  /' >&2
  exit 1
}

cc -O2 -o "$client" "$repo_root/tests/c-client/wayland-scale-client.c" \
   $(pkg-config --cflags --libs wayland-client) \
   || fail "the scale client did not compile"

cc -O2 -o "$damage_client" "$repo_root/tests/c-client/wayland-damage-client.c" \
   $(pkg-config --cflags --libs wayland-client) \
   || fail "the damage client did not compile"

XDG_RUNTIME_DIR="$runtime_dir" WAYLAND_DISPLAY=wayland-0 CL_EQUIV_CLIENT="$client" \
  CL_DAMAGE_CLIENT="$damage_client" \
  timeout 600 sbcl --noinform --non-interactive --no-userinit --no-sysinit \
    "${sbcl_evals[@]}" \
    --load "$repo_root/scripts/render-equivalence.lisp" > "$log" 2>&1
status=$?

cat "$log"

if grep -q '^  SKIP' "$log"; then
  printf 'render-equivalence: skip %s\n' \
    "$(grep -a '^  SKIP' "$log" | tail -n 1 | sed 's/^  SKIP //')"
  exit 77
fi

if [ "$status" -ne 0 ] || grep -q '^  FAIL' "$log"; then
  fail "a frame drawn by the GPU was not the frame pixman drew"
fi

printf 'render-equivalence: %d checks\n' "$(grep -c '^  ok' "$log")"
exit 0
