#!/usr/bin/env bash
# SPDX-FileCopyrightText: 2026 Edgar Denny
# SPDX-License-Identifier: GPL-3.0-or-later
#
# The screencopy gate: a headless compositor, a window, and scripts/screenshot.sh
# as a separate process.  The tool's PNG is decoded here and its pixels checked,
# which is the half the Lisp side cannot answer.
#
#   this script                  sets up the session and checks the PNGs
#   scripts/screenshot-gate.lisp the compositor, the window and the tool's runs
#   scripts/screenshot.sh        the tool, exactly as a person would run it

set -uo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

runtime_dir="$(mktemp -d "${TMPDIR:-/tmp}/cl-wayland-screenshot.XXXXXX")"
chmod 700 "$runtime_dir"
whole="$runtime_dir/whole.png"
region="$runtime_dir/region.png"
log="$runtime_dir/gate.log"

cleanup() { rm -rf "$runtime_dir"; }
trap cleanup EXIT

fail() {
  printf 'screenshot-gate: %s\n' "$*" >&2
  [ -f "$log" ] && tail -n 40 "$log" | sed 's/^/  /' >&2
  exit 1
}

command -v python3 >/dev/null 2>&1 || fail "python3 is needed to decode the PNG"

XDG_RUNTIME_DIR="$runtime_dir" WAYLAND_DISPLAY="screenshot-0" \
  SCREENSHOT_TOOL="$repo_root/scripts/screenshot.sh" \
  SCREENSHOT_PNG="$whole" SCREENSHOT_REGION_PNG="$region" \
  sbcl --noinform --non-interactive --no-userinit --no-sysinit \
  "${sbcl_evals[@]}" \
  --load "$repo_root/scripts/screenshot-gate.lisp" > "$log" 2>&1
status=$?

cat "$log"

[ "$status" -eq 0 ] || fail "the screenshot gate failed"
[ -s "$whole" ] || fail "no whole-output screenshot was written"
[ -s "$region" ] || fail "no region screenshot was written"

# A PNG in, four pixels out.  The encoder writes stored deflate blocks and filter
# 0, so decoding is two lines of zlib and one of string slicing; anything else in
# the file means the encoder is wrong, and this check says so.
python3 - "$whole" "$region" <<'PY' || fail "a screenshot is not the expected PNG"
import struct, sys, zlib

def decode(path):
    data = open(path, 'rb').read()
    assert data[:8] == b'\x89PNG\r\n\x1a\n', 'bad signature'
    pos, width, height, idat = 8, None, None, b''
    while pos < len(data):
        length = struct.unpack('>I', data[pos:pos+4])[0]
        kind = data[pos+4:pos+8]
        body = data[pos+8:pos+8+length]
        crc = struct.unpack('>I', data[pos+8+length:pos+12+length])[0]
        assert crc == zlib.crc32(kind + body) & 0xFFFFFFFF, 'bad CRC in %r' % kind
        if kind == b'IHDR':
            width, height, depth, colour, _, _, interlace = struct.unpack('>IIBBBBB', body)
            assert (depth, colour, interlace) == (8, 6, 0), (depth, colour, interlace)
        elif kind == b'IDAT':
            idat += body
        pos += 12 + length
    raw = zlib.decompress(idat)
    stride = width * 4
    rows = []
    for row in range(height):
        line = raw[row * (stride + 1):(row + 1) * (stride + 1)]
        assert line[0] == 0, 'unexpected filter %d' % line[0]
        rows.append(line[1:])
    def pixel(x, y):
        offset = x * 4
        r, g, b, a = rows[y][offset:offset+4]
        return (r, g, b, a)
    return width, height, pixel

def rgba(argb):
    return ((argb >> 16) & 0xFF, (argb >> 8) & 0xFF, argb & 0xFF, (argb >> 24) & 0xFF)

w, h, pixel = decode(sys.argv[1])
assert (w, h) == (16, 12), (w, h)
assert pixel(0, 0) == rgba(0xFF204060), ('background', pixel(0, 0))
assert pixel(5, 4) == rgba(0xFFFFFFFF), ('window', pixel(5, 4))
print('  ok   the whole frame is 16x12 with the background and the window')

w, h, pixel = decode(sys.argv[2])
assert (w, h) == (6, 4), (w, h)
assert pixel(2, 2) == rgba(0xFFFFFFFF), ('window in the region', pixel(2, 2))
assert pixel(0, 0) == rgba(0xFF204060), ('background in the region', pixel(0, 0))
print('  ok   the region is 6x4, clipped from (2,1), window at (2,2)')
PY

printf 'screenshot-gate: %s and %s bytes\n' "$(stat -c %s "$whole")" "$(stat -c %s "$region")"
