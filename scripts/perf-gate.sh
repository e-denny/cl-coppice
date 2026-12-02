#!/usr/bin/env bash
# SPDX-FileCopyrightText: 2026 Edgar Denny
# SPDX-License-Identifier: GPL-3.0-or-later
#
# The performance gate (docs/testing.md §9): the frame costs phase 5's exit gate names.
#
#   scripts/perf-gate.sh            both renderers, 60 frames per case
#   scripts/perf-gate.sh --frames 200
#
# Four benchmarks, each against the threshold §9 has carried since phase 2:
#
#   1080p, 1 / 5 / 20 surfaces, whole-screen frame   p95 CPU ms   < 1.5 / 4 / 12
#   4K, 1 surface, whole-screen frame                p95 CPU ms   < 5
#   idle compositor                                  % CPU        < 1
#   wl_display.sync roundtrip                        p95 us       < 200
#
# p95 and not the mean: a threshold about "a frame" is a threshold about the frames a
# person notices, and a mean hides them.
#
# The pixman rows are measured and printed -- phase 5's gate asks for the comparison --
# but only the GL rows are enforced at 4K: the 4K thresholds are the GPU path's promise,
# and pixman is the fallback that exists so a machine with no GPU still works.
#
# No screen is touched and no VT is taken: a headless compositor at 1920x1080 and at
# 3840x2160, in this process.  A machine with no usable GPU skips the GL rows (the
# pixman and renderer-independent rows still run).

set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

frames="60"
while [ "$#" -gt 0 ]; do
  case "$1" in
    --frames) frames="${2:?--frames needs a number}"; shift 2 ;;
    --help|-h) sed -n '4,28p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'; exit 0 ;;
    *)         printf 'perf-gate: unknown option %s\n' "$1" >&2; exit 2 ;;
  esac
done

runtime_dir="$(mktemp -d "${TMPDIR:-/tmp}/cl-wayland-perf.XXXXXX")"
chmod 700 "$runtime_dir"
log="$runtime_dir/perf.log"

cleanup() { rm -rf "$runtime_dir"; }
trap cleanup EXIT

fail() {
  printf 'perf-gate: %s\n' "$*" >&2
  [ -f "$log" ] && tail -n 80 "$log" | sed 's/^/  /' >&2
  exit 1
}

XDG_RUNTIME_DIR="$runtime_dir" WAYLAND_DISPLAY=perf-0 PERF_GATE_FRAMES="$frames" \
  timeout 900 sbcl --noinform --non-interactive --no-userinit --no-sysinit \
    "${sbcl_evals[@]}" \
    --load "$repo_root/scripts/perf-gate.lisp" > "$log" 2>&1
status=$?

cat "$log"

if grep -q '^  SKIP' "$log"; then
  printf 'perf-gate: skip %s\n' "$(grep -a '^  SKIP' "$log" | tail -n 1 | sed 's/^  SKIP //')"
  exit 77
fi

if [ "$status" -ne 0 ] || grep -q '^  FAIL' "$log"; then
  fail "a frame cost is over its threshold, or the gate itself failed"
fi

printf 'perf-gate: %d benchmarks within their thresholds\n' \
  "$(grep -c '^  ok  ' "$log")"
exit 0
