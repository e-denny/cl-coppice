#!/usr/bin/env bash
# SPDX-FileCopyrightText: 2026 Edgar Denny
# SPDX-License-Identifier: GPL-3.0-or-later
#
# The linux-dmabuf gate (clause 29): a client hands us a dma-buf and we draw it (D72).
#
#   scripts/dmabuf-client.lisp       -> the client: a dumb buffer, a descriptor, a plane
#   scripts/render-dmabuf-gate.lisp  -> the compositor, the frame, and the comparisons
#
# The client and the compositor are two ends of a real Unix socket in one image, which
# is still two processes' worth of protocol: the descriptor travels as SCM_RIGHTS and
# the pixels never enter Lisp.  The frame is compared with the same quadrants filled by
# the reference renderer, and every quadrant's colour is counted -- a frame with no
# client in it would compare equal to another such frame (D76).
#
# A machine with no card, no permission or no usable GPU answers 77, which is a skip:
# the reference renderer is what the framework requires, and a dma-buf is what the GPU
# path adds.

set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

runtime_dir="$(mktemp -d "${TMPDIR:-/tmp}/cl-wayland-dmabuf.XXXXXX")"
chmod 700 "$runtime_dir"
log="$runtime_dir/gate.log"

cleanup() { rm -rf "$runtime_dir"; }
trap cleanup EXIT

fail() {
  printf 'render-dmabuf-gate: %s\n' "$*" >&2
  [ -f "$log" ] && tail -n 100 "$log" | sed 's/^/  /' >&2
  exit 1
}

XDG_RUNTIME_DIR="$runtime_dir" WAYLAND_DISPLAY=wayland-0 \
  timeout 900 sbcl --noinform --non-interactive --no-userinit --no-sysinit \
    "${sbcl_evals[@]}" \
    --load "$repo_root/scripts/render-dmabuf-gate.lisp" > "$log" 2>&1
status=$?

cat "$log"

if grep -q '^  SKIP' "$log"; then
  printf 'render-dmabuf-gate: skip %s\n' \
    "$(grep -a '^  SKIP' "$log" | tail -n 1 | sed 's/^  SKIP //')"
  exit 77
fi

if [ "$status" -ne 0 ] || grep -q '^  FAIL' "$log"; then
  fail "a client's dma-buf was not imported, or not drawn where the client put it"
fi

printf 'render-dmabuf-gate: %d checks\n' "$(grep -c '^  ok' "$log")"
exit 0
