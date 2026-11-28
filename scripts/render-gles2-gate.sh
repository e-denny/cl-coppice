#!/usr/bin/env bash
# SPDX-FileCopyrightText: 2026 Edgar Denny
# SPDX-License-Identifier: GPL-3.0-or-later
#
# The GPU renderer gate (clause 26): EGL surfaceless, a GLES2 context, the
# driver's dma-buf formats and modifiers, and a teardown that can be repeated
# (D69).
#
#   scripts/render-gles2-gate.lisp   -> the context, its capabilities, its teardown
#
# No card, no master, no VT: a render node is enough, and the renderer asks the
# driver rather than the screen.  A machine with no libEGL, no GPU or no usable
# driver answers 77, which is a skip: the reference renderer is what the framework
# requires, and a GPU is what phase 5 adds.

set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

log="$(mktemp "${TMPDIR:-/tmp}/cl-wayland-render-gles2-gate.XXXXXX")"
cleanup() { rm -f "$log"; }
trap cleanup EXIT

sbcl --noinform --non-interactive --no-userinit --no-sysinit \
  "${sbcl_evals[@]}" \
  --load "$repo_root/scripts/render-gles2-gate.lisp" >> "$log" 2>&1
status=$?

cat "$log"

if grep -q '^  SKIP' "$log"; then
  printf 'render-gles2-gate: skip %s\n' \
    "$(grep -a '^  SKIP' "$log" | tail -n 1 | sed 's/^  SKIP //')"
  exit 77
fi

if [ "$status" -ne 0 ] || grep -q '^  FAIL' "$log"; then
  printf 'render-gles2-gate: the GPU renderer was not openable, or could not do what phase 5 needs\n' >&2
  exit 1
fi

printf 'render-gles2-gate: %d checks\n' "$(grep -c '^  ok' "$log")"
exit 0
