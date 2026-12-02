#!/usr/bin/env bash
# SPDX-FileCopyrightText: 2026 Edgar Denny
# SPDX-License-Identifier: GPL-3.0-or-later
#
# The card run for phase 5's second sentence: does direct scanout let go when a menu
# opens, and take the screen back when it closes?
#
#   tests/c-client/wayland-dmabuf-popup-client.c   the fixture: a fullscreen dma-buf
#                                                  window that opens an xdg_popup and
#                                                  closes it again, on a timer
#   this script                                    takes the VT with tinywl --drm --gl,
#                                                  runs the fixture against it, and reads
#                                                  the compositor's own frame lines
#
# Run it from a *text console*, not from inside a session that owns the screen: taking
# the card is what the run is for.  Everything it learns it writes down -- the log, the
# frame lines, the client's own phases -- so a run can be quoted by path later:
#
#   ./scripts/dmabuf-popup-run.sh                     the run, default 6 s per phase
#   ./scripts/dmabuf-popup-run.sh --hold 10           longer phases, easier to watch
#   ./scripts/dmabuf-popup-run.sh --control           no menu: the engaging half alone
#   ./scripts/dmabuf-popup-run.sh --connector HDMI-A-1 --scale 2 --card /dev/dri/card1
#   ./scripts/dmabuf-popup-run.sh --analyse /tmp/run/tinywl.log
#                                             read a log without taking the screen,
#                                             which is how this script is tested
#
# What it checks, from the one interleaved log:
#
#   1. the session draws with gles2 and offers zwp_linux_dmabuf_v1 at version 5
#      (a pixman session offers no dma-buf at all, D72, and the fixture would die);
#   2. the client hands over a buffer the size of the screen at the output's scale;
#   3. phase direct: frames are `direct=t` -- the window's own memory is on the plane;
#   4. phase popup: the compositor says `no direct scanout (items): 2 things are drawn`
#      and no frame after that line is direct -- the plane let the buffer go.  A frame
#      already in flight when the menu mapped is direct and is counted separately: the
#      plane cannot take the menu off a frame it is presenting;
#   5. phase settle: frames are `direct=t` again, without a new import failing.
#
# Exit status: 0 every check passed, 1 something did not (the reason is printed),
# 2 the run could not be started (no compiler, no toolchain, no VT session).

set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

hold="6"
popup_hold=""
card="/dev/dri/card1"
connector=""
scale="2"
out_dir=""
control=""
analyse_only=""
frame_log_mode="1"

usage() {
  sed -n '4,32p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'
}

while [ "$#" -gt 0 ]; do
  case "$1" in
    --hold)       hold="${2:?--hold needs seconds}"; shift 2 ;;
    --popup-hold) popup_hold="${2:?--popup-hold needs seconds}"; shift 2 ;;
    --card)       card="${2:?--card needs a path}"; shift 2 ;;
    --connector)  connector="${2:?--connector needs a name}"; shift 2 ;;
    --scale)      scale="${2:?--scale needs a number}"; shift 2 ;;
    --out)        out_dir="${2:?--out needs a directory}"; shift 2 ;;
    --analyse)    analyse_only="${2:?--analyse needs a log}"; shift 2 ;;
    --control)    control="--no-popup"; shift ;;
    --help|-h)    usage; exit 0 ;;
    *)            printf 'dmabuf-popup-run: unknown option %s\n' "$1" >&2
                  usage >&2; exit 2 ;;
  esac
done

stop() {
  printf 'dmabuf-popup-run: %s\n' "$*" >&2
  exit 2
}

# ---------------------------------------------------------------------------
# What a log says: the checks, separated from the taking of the screen
# ---------------------------------------------------------------------------
#
# ANALYSE_LOG is the whole of the verdict, and it is callable on a log from anywhere --
# `--analyse' runs it without taking the VT, which is the only way a script that needs a
# screen can be tested on a machine that is busy using one.
analyse_log() {
  local log="$1" client_status="${2:-0}"
  local direct_direct direct_popup direct_settle items_refusals items_in_popup popup_phases
  local settle_phases frames_popup frames_in_flight renderer_line buffer_line summary

  summary="$(
    awk '
      /dmabuf-popup: phase direct/  { state = "direct" }
      # The menu is committed by the client here, but the compositor disengages when it
      # sees it: a frame may already be in flight, prepared before the popup mapped.  So
      # the popup phase is counted from the compositor refusal line, and the frames in
      # between are counted separately -- they went to the plane, and were decided before
      # the compositor could know about the menu.
      /dmabuf-popup: phase popup/   { popup_phases++; popup_announced = 1 }
      /no direct scanout \(items\)/ { items_refusals++
                                     if (popup_announced) { items_in_popup++
                                                            state = "popup"
                                                            popup_announced = 0 } }
      /dmabuf-popup: phase settle/  { state = "settle"; settle_phases++ }
      /^vt-frame /                  { if (popup_announced) frames_in_flight++;
                                      if (state == "direct") frames_direct++;
                                      if (state == "popup")  frames_popup++;
                                      if (state == "settle") frames_settle++ }
      /direct=t/                    { if (popup_announced) in_flight_direct++;
                                      if (state == "direct") direct_direct++;
                                      if (state == "popup")  direct_popup++;
                                      if (state == "settle") direct_settle++ }
      /zwp_linux_dmabuf_v1 at version/ { print "dmabuf_version_line " $0 }
      /drawing with /                  { print "renderer_line " $0 }
      /dmabuf-popup: buffer /          { print "buffer_line " $0 }
      END {
        printf "direct_direct %d\n", direct_direct + 0
        printf "direct_popup %d\n",  direct_popup + 0
        printf "direct_settle %d\n", direct_settle + 0
        printf "frames_direct %d\n", frames_direct + 0
        printf "frames_popup %d\n",  frames_popup + 0
        printf "frames_in_flight %d\n", frames_in_flight + 0
        printf "in_flight_direct %d\n", in_flight_direct + 0
        printf "frames_settle %d\n", frames_settle + 0
        printf "items_refusals %d\n", items_refusals + 0
        printf "items_in_popup %d\n", items_in_popup + 0
        printf "popup_phases %d\n", popup_phases + 0
        printf "settle_phases %d\n", settle_phases + 0
      }
    ' "$log"
  )"
  direct_direct="$(printf '%s\n' "$summary" | awk '$1 == "direct_direct" { print $2 }')"
  direct_popup="$(printf '%s\n' "$summary" | awk '$1 == "direct_popup" { print $2 }')"
  direct_settle="$(printf '%s\n' "$summary" | awk '$1 == "direct_settle" { print $2 }')"
  items_refusals="$(printf '%s\n' "$summary" | awk '$1 == "items_refusals" { print $2 }')"
  items_in_popup="$(printf '%s\n' "$summary" | awk '$1 == "items_in_popup" { print $2 }')"
  popup_phases="$(printf '%s\n' "$summary" | awk '$1 == "popup_phases" { print $2 }')"
  settle_phases="$(printf '%s\n' "$summary" | awk '$1 == "settle_phases" { print $2 }')"
  frames_popup="$(printf '%s\n' "$summary" | awk '$1 == "frames_popup" { print $2 }')"
  frames_in_flight="$(printf '%s\n' "$summary" | awk '$1 == "frames_in_flight" { print $2 }')"
  renderer_line="$(printf '%s\n' "$summary" | awk 'index($0, "renderer_line ") == 1 { sub("^[^ ]* ", ""); print }')"
  buffer_line="$(printf '%s\n' "$summary" | awk 'index($0, "buffer_line ") == 1 { sub("^[^ ]* ", ""); print }')"

  CHECKS=0
  FAILURES=0

  printf '\nphase summary: direct %s frame(s), popup %s, settle %s\n' \
    "${direct_direct:-0}" "${direct_popup:-0}" "${direct_settle:-0}"
  if [ "${frames_in_flight:-0}" -gt 0 ]; then
    printf '  (%s frame(s) were already in flight when the menu mapped: the pixels on the\n' \
      "$frames_in_flight"
    printf '   plane cannot change before the frame that is already being presented)\n'
  fi
  grep -a 'no direct scanout' "$log" 2>/dev/null | sed 's/^/  /' | tail -n 5

  check "$(printf '%s' "$renderer_line" | grep -q 'drawing with gles2' && echo 1 || echo 0)" \
        "the session draws with gles2" "$renderer_line"
  check "$(printf '%s' "$renderer_line" | grep -q 'zwp_linux_dmabuf_v1 at version 5' && echo 1 || echo 0)" \
        "and offers the dma-buf global at version 5" "$renderer_line"
  check "$(printf '%s' "$buffer_line" | grep -Eq 'buffer [0-9]{3,}x[0-9]{3,}' && echo 1 || echo 0)" \
        "the client handed over a buffer the size of the screen" "$buffer_line"
  check "$( [ "${client_status:-1}" -eq 0 ] && echo 1 || echo 0)" \
        "the fixture ran its three phases and exited" "exit status ${client_status:-1}"
  check "$(grep -aq 'dmabuf-popup: phase direct' "$log" && echo 1 || echo 0)" \
        "the fixture's own phase lines are in the log" \
        "the run is undiagnosable without them"
  check "$( [ "${direct_direct:-0}" -gt 0 ] && echo 1 || echo 0)" \
        "phase direct: the window's own memory is on the plane" \
        "${direct_direct:-0} direct frame(s)"

  if [ -n "$control" ]; then
    check "$( [ "${popup_phases:-0}" -eq 0 ] && echo 1 || echo 0)" \
          "the control run opened no menu" "${popup_phases:-0} popup phase(s)"
  else
    check "$( [ "${popup_phases:-0}" -eq 1 ] && echo 1 || echo 0)" \
          "phase popup: the menu was opened" "${popup_phases:-0} popup phase(s)"
    check "$( [ "${items_in_popup:-0}" -eq 1 ] && echo 1 || echo 0)" \
          "the compositor named the menu as why the plane was refused" \
          "${items_in_popup:-0} (items) line(s) after the client mapped it"
    check "$( [ "${frames_popup:-0}" -gt 0 ] && echo 1 || echo 0)" \
          "the popup phase drew frames" "${frames_popup:-0} frame(s)"
    check "$( [ "${direct_popup:-0}" -eq 0 ] && echo 1 || echo 0)" \
          "no frame after the refusal went straight to the plane" \
          "${direct_popup:-0} direct frame(s)"
    check "$( [ "${frames_in_flight:-0}" -le 2 ] && echo 1 || echo 0)" \
          "the compositor saw the menu within a frame or two of it mapping" \
          "${frames_in_flight:-0} frame(s) in flight"
    check "$( [ "${settle_phases:-0}" -eq 1 ] && echo 1 || echo 0)" \
          "phase settle: the menu was dismissed" "${settle_phases:-0} settle phase(s)"
    check "$( [ "${direct_settle:-0}" -gt 0 ] && echo 1 || echo 0)" \
          "the plane took the window's buffer back afterwards" \
          "${direct_settle:-0} direct frame(s)"
  fi

  [ "$FAILURES" -eq 0 ]
}

check() {
  local ok="$1" description="$2" detail="${3:-}"
  CHECKS=$((CHECKS + 1))
  if [ "$ok" = "1" ]; then
    printf '  ok   %s%s\n' "$description" "${detail:+ — $detail}"
  else
    printf '  FAIL %s%s\n' "$description" "${detail:+ — $detail}"
    FAILURES=$((FAILURES + 1))
  fi
}

if [ -n "$analyse_only" ]; then
  [ -f "$analyse_only" ] || stop "$analyse_only is not a file"
  printf 'dmabuf-popup-run: analysing %s, without taking the screen\n' "$analyse_only"
  analyse_log "$analyse_only" 0
  status=$?
  exit "$status"
fi

command -v cc >/dev/null 2>&1 || stop "no C compiler; the fixture has to be built"
command -v wayland-scanner >/dev/null 2>&1 || stop "no wayland-scanner; xdg-shell's client code is generated from it"
pkg-config --exists wayland-client 2>/dev/null || stop "no wayland-client development files"
pkg-config --exists libdrm 2>/dev/null || stop "no libdrm development files"
[ -e "$card" ] || stop "$card does not exist; name another with --card"
[ -r "$card" ] && [ -w "$card" ] \
  || stop "$card is not readable and writable by $USER (the video group is what a card node is usually given to)"

if [ -z "$out_dir" ]; then
  out_dir="$(mktemp -d "${TMPDIR:-/tmp}/cl-wayland-popup-run.XXXXXX")"
else
  mkdir -p "$out_dir" || stop "cannot make $out_dir"
  out_dir="$(cd "$out_dir" && pwd)"
fi
build_dir="$out_dir/build"
runtime_dir="$out_dir/runtime"
mkdir -p "$build_dir" || stop "cannot make $build_dir"
mkdir -p "$runtime_dir" || stop "cannot make $runtime_dir"
chmod 700 "$runtime_dir"

log="$out_dir/tinywl.log"
# Created (and emptied) once, then *appended* by both writers -- the compositor and the
# client.  A `>` for one and a `>>` for the other is two file offsets in one file: the
# compositor's next line is written at its own offset, over the client's lines, and the
# run's phase lines vanish without a word.  That is what the first card run of this
# script did (D135), and why the analysis below insists on the client's own lines.
: > "$log"

# The generated protocol code is a build artifact of the fixture, not of the project:
# it is produced here from the vendored XML, exactly as the popup gate does.
wayland-scanner client-header \
  "$repo_root/protocols/wayland-protocols/stable/xdg-shell/xdg-shell.xml" \
  "$build_dir/xdg-shell-client-protocol.h" || stop "wayland-scanner could not generate xdg-shell's header"
wayland-scanner private-code \
  "$repo_root/protocols/wayland-protocols/stable/xdg-shell/xdg-shell.xml" \
  "$build_dir/xdg-shell-protocol.c" || stop "wayland-scanner could not generate xdg-shell's code"
wayland-scanner client-header \
  "$repo_root/protocols/wayland-protocols/stable/linux-dmabuf/linux-dmabuf-v1.xml" \
  "$build_dir/linux-dmabuf-v1-client-protocol.h" || stop "wayland-scanner could not generate linux-dmabuf's header"
wayland-scanner private-code \
  "$repo_root/protocols/wayland-protocols/stable/linux-dmabuf/linux-dmabuf-v1.xml" \
  "$build_dir/linux-dmabuf-v1-protocol.c" || stop "wayland-scanner could not generate linux-dmabuf's code"

client="$build_dir/wayland-dmabuf-popup-client"
cc -std=c11 -Wall -Wextra -Werror -Wno-missing-field-initializers \
   -I"$build_dir" -o "$client" \
   "$repo_root/tests/c-client/wayland-dmabuf-popup-client.c" \
   "$build_dir/xdg-shell-protocol.c" \
   "$build_dir/linux-dmabuf-v1-protocol.c" \
   $(pkg-config --cflags --libs wayland-client libdrm) \
   || stop "the fixture did not compile"

if [ -n "${WAYLAND_DISPLAY:-}" ]; then
  printf 'dmabuf-popup-run: note: WAYLAND_DISPLAY=%s is set; this run wants a text console\n' \
    "$WAYLAND_DISPLAY" >&2
fi

tinywl_arguments=(--drm --gl --scale "$scale" --card "$card"
                  --runtime-dir "$runtime_dir")
if [ -n "$connector" ]; then
  tinywl_arguments+=(--connector "$connector")
fi

printf 'dmabuf-popup-run: logs in %s\n' "$out_dir"
printf 'dmabuf-popup-run: taking the screen: tinywl %s\n' "${tinywl_arguments[*]}"

# No `timeout` around the compositor: TINYWL.SH execs sbcl, so this PID *is* the
# compositor, and a wrapper that had to be killed could leave a process holding the
# screen.  The script stops it itself, with SIGTERM, which is the path that gives the
# screen back.
TINYWL_FRAME_LOG="$frame_log_mode" \
  "$repo_root/scripts/tinywl.sh" "${tinywl_arguments[@]}" \
  >> "$log" 2>&1 &
tinywl_pid=$!

wait_for_log() {
  local pattern="$1" patience="$2" waited="0"
  while [ "$waited" -lt "$patience" ]; do
    grep -aq "$pattern" "$log" 2>/dev/null && return 0
    kill -0 "$tinywl_pid" 2>/dev/null || return 1
    sleep 0.2
    waited=$((waited + 1))
  done
  return 1
}

cleanup() {
  if kill -0 "$tinywl_pid" 2>/dev/null; then
    kill -TERM "$tinywl_pid" 2>/dev/null
    for _ in $(seq 1 100); do
      kill -0 "$tinywl_pid" 2>/dev/null || break
      sleep 0.1
    done
    kill -KILL "$tinywl_pid" 2>/dev/null
  fi
  wait "$tinywl_pid" 2>/dev/null
}
trap cleanup EXIT

if ! wait_for_log "is listening on\|listening on" 300; then
  printf 'dmabuf-popup-run: the compositor did not start.\n' >&2
  # The reason tinywl gives is a paragraph in its own voice (and it follows that
  # with its usage text); the first line that starts with its name is the message.
  awk '/^tinywl: / { printing = 1 } printing && (/^$/ || /^Usage: /) { exit } printing' \
    "$log" >&2 || true
  printf 'dmabuf-popup-run: full log: %s\n' "$log" >&2
  exit 2
fi
# The screen is programmed a moment after the socket exists, and a client that maps
# before that is a client whose first frames are composited for a reason that is not
# the one this run is asking about.
wait_for_log "layout, scale" 75 || true

client_arguments=("--hold" "$hold" "--card" "$card")
[ -n "$popup_hold" ] && client_arguments+=("--popup-hold" "$popup_hold")
[ -n "$control" ] && client_arguments+=("$control")

printf 'dmabuf-popup-run: running %s %s\n' "$client" "${client_arguments[*]}"
WAYLAND_DISPLAY=tinywl-1 XDG_RUNTIME_DIR="$runtime_dir" \
  timeout 240 "$client" "${client_arguments[@]}" >> "$log" 2>&1
client_status=$?

# Give the compositor the moment it needs to present the last frame before it is asked
# to give the screen back, so the settle phase's frames are in the log.
sleep 1
cleanup

grep -a '^vt-frame ' "$log" > "$out_dir/frames.log" 2>/dev/null
grep -a 'dmabuf-popup:' "$log" > "$out_dir/client.log" 2>/dev/null

printf '\nlogs: %s (interleaved), %s, %s\n' "$log" "$out_dir/frames.log" "$out_dir/client.log"
analyse_log "$log" "$client_status"
