#!/usr/bin/env bash
# SPDX-FileCopyrightText: 2026 Edgar Denny
# SPDX-License-Identifier: GPL-3.0-or-later
#
# The phase-5 gate's third half (clause 28): the GPU renders straight into a scanout
# buffer (D71).
#
#   scripts/render-scanout-gate.lisp   -> a dumb buffer, a dma-buf import, the same
#                                         scene on both renderers, compared in the
#                                         buffer's own mapping
#
# No master and no mode: creating and mapping a dumb buffer is allowed on a card
# another compositor owns, so this runs while the machine is in use.  A machine with
# no card, no permission or no usable EGL answers 77 and the clause skips.
#
# The card is CL_SCANOUT_CARD or /dev/dri/card1.  What this clause cannot answer is
# whether the CRTC shows it: that is a flip, and a flip is a screen (clause 25).

set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

log="$(mktemp "${TMPDIR:-/tmp}/cl-wayland-render-scanout.XXXXXX")"
cleanup() { rm -f "$log"; }
trap cleanup EXIT

sbcl --noinform --non-interactive --no-userinit --no-sysinit \
  "${sbcl_evals[@]}" \
  --load "$repo_root/scripts/render-scanout-gate.lisp" >> "$log" 2>&1
status=$?

cat "$log"

if grep -q '^  SKIP' "$log"; then
  printf 'render-scanout-gate: skip %s\n' \
    "$(grep -a '^  SKIP' "$log" | tail -n 1 | sed 's/^  SKIP //')"
  exit 77
fi

if [ "$status" -ne 0 ] || grep -q '^  FAIL' "$log"; then
  printf 'render-scanout-gate: the GPU frame in the scanout buffer was not pixman frame\n' >&2
  exit 1
fi

printf 'render-scanout-gate: %d checks\n' "$(grep -c '^  ok' "$log")"
exit 0
