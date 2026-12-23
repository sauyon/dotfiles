#!/usr/bin/env python3
"""Unit and end-to-end mock-server tests for home/scripts/comfy-gen."""

import contextlib
import http.client
import importlib.machinery
import importlib.util
import io
import json
import os
import socket
import struct
import subprocess
import sys
import tempfile
import threading
import time
import tracemalloc
import unittest
import urllib.parse
import zlib
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from typing import Any
from unittest import mock

PNG_HEADER = b"\x89PNG\r\n\x1a\n"
JPEG_HEADER = b"\xff\xd8\xff\xe0"


def _png_chunk(chunk_type: bytes, data: bytes) -> bytes:
    crc = zlib.crc32(chunk_type + data) & 0xFFFFFFFF
    return struct.pack(">I", len(data)) + chunk_type + data + struct.pack(">I", crc)


def make_png(tag: bytes = b"test") -> bytes:
    # Real 1x1 RGB PNG with valid IHDR, tEXt tag, zlib-compressed IDAT, CRC-32, and IEND.
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
    text = _png_chunk(b"tEXt", b"tag\x00" + tag)
    idat = _png_chunk(b"IDAT", zlib.compress(b"\x00\x00\x00\x00"))
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + text + idat + iend


def make_interlaced_png() -> bytes:
    # Real 2x2 RGB Adam7-interlaced PNG:
    # pass 1 (0,0,8,8): 1x1 -> 1*(1+3)=4 bytes
    # pass 6 (1,0,2,2): 1x1 -> 1*(1+3)=4 bytes
    # pass 7 (0,1,1,2): 2x1 -> 1*(1+6)=7 bytes
    # Total decompressed bytes = 15.
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 2, 2, 8, 2, 0, 0, 1))
    raw_pixels = (b"\x00\x01\x02\x03") + (b"\x00\x04\x05\x06") + (b"\x00\x07\x08\x09\x0a\x0b\x0c")
    idat = _png_chunk(b"IDAT", zlib.compress(raw_pixels))
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + idat + iend


def make_pillow_image(fmt: str) -> bytes:
    assert COMFY_GEN._PILImage is not None
    buf = io.BytesIO()
    COMFY_GEN._PILImage.new("RGB", (1, 1), (12, 34, 56)).save(buf, format=fmt)
    return buf.getvalue()


def make_pillow_multiframe_image(fmt: str) -> bytes:
    assert COMFY_GEN._PILImage is not None
    f1 = COMFY_GEN._PILImage.new("RGB", (8, 8), (255, 0, 0))
    f2 = COMFY_GEN._PILImage.new("RGB", (8, 8), (0, 255, 0))
    buf = io.BytesIO()
    if fmt in ("GIF", "WEBP"):
        f1.save(buf, format=fmt, save_all=True, append_images=[f2], duration=100, loop=0)
    else:
        f1.save(buf, format=fmt, save_all=True, append_images=[f2])
    return buf.getvalue()


def make_orphan_fctl_png() -> bytes:
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
    fctl = _png_chunk(b"fcTL", struct.pack(">IIIIIHHBB", 0, 1, 1, 0, 0, 1, 10, 0, 0))
    idat = _png_chunk(b"IDAT", zlib.compress(b"\x00\x00\x00\x00"))
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + fctl + idat + iend


def make_unknown_critical_chunk_png() -> bytes:
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
    unknown_crit = _png_chunk(b"XXXX", b"payload")
    idat = _png_chunk(b"IDAT", zlib.compress(b"\x00\x00\x00\x00"))
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + unknown_crit + idat + iend


def make_grayscale_png_with_plte() -> bytes:
    # PNG spec forbids PLTE in grayscale (color_type=0) images
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 0, 0, 0, 0))
    plte = _png_chunk(b"PLTE", b"\x00\x00\x00")
    idat = _png_chunk(b"IDAT", zlib.compress(b"\x00\x00"))
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + plte + idat + iend


def make_indexed_png(pixel_index: int, plte_entries: int = 1, *, plte_after_idat: bool = False) -> bytes:
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 3, 0, 0, 0))
    plte = _png_chunk(b"PLTE", b"\x10\x20\x30" * plte_entries)
    idat = _png_chunk(b"IDAT", zlib.compress(bytes([0, pixel_index])))
    iend = _png_chunk(b"IEND", b"")
    if plte_after_idat:
        return PNG_HEADER + ihdr + idat + plte + iend
    return PNG_HEADER + ihdr + plte + idat + iend


def make_nonconsecutive_idat_png() -> bytes:
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
    zdata = zlib.compress(b"\x00\x01\x02\x03")
    mid = max(1, len(zdata) // 2)
    idat1 = _png_chunk(b"IDAT", zdata[:mid])
    text_chunk = _png_chunk(b"tEXt", b"Comment\x00between-idat")
    idat2 = _png_chunk(b"IDAT", zdata[mid:])
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + idat1 + text_chunk + idat2 + iend


def make_nonalpha_chunk_png() -> bytes:
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
    bad_chunk = _png_chunk(b"a123", b"x")
    idat = _png_chunk(b"IDAT", zlib.compress(b"\x00\x01\x02\x03"))
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + bad_chunk + idat + iend


def make_rgba_png_with_dup_trns() -> bytes:
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 6, 0, 0, 0))
    trns = _png_chunk(b"tRNS", b"\x00\x00")
    idat = _png_chunk(b"IDAT", zlib.compress(b"\x00\x01\x02\x03\xff"))
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + trns + trns + idat + iend


def make_dup_srgb_png() -> bytes:
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
    srgb = _png_chunk(b"sRGB", b"\x00")
    idat = _png_chunk(b"IDAT", zlib.compress(b"\x00\x01\x02\x03"))
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + srgb + srgb + idat + iend


def make_large_indexed_png(width: int = 2048, height: int = 2048) -> bytes:
    # Solid 2048x2048 8-bit indexed PNG compresses to ~4-8.5 KiB while decompressing to ~4 MiB.
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", width, height, 8, 3, 0, 0, 0))
    plte = _png_chunk(b"PLTE", b"\x10\x20\x30")
    # Filter type 1 (Sub) with zeros: pure-Python scanline unfilter takes hundreds of ms,
    # whereas Pillow C getextrema() takes ~1-2ms.
    raw = (b"\x01" + b"\x00" * width) * height
    idat = _png_chunk(b"IDAT", zlib.compress(raw, level=9))
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + plte + idat + iend


def make_webp_anmf_exceeds_canvas(anim_webp: bytes) -> bytes:
    # Mutate the first ANMF chunk's frame_w to 136 (135 encoded in 24-bit LE) on an 8px canvas.
    buf = bytearray(anim_webp)
    pos = 12
    while pos + 8 <= len(buf):
        fourcc = bytes(buf[pos:pos + 4])
        sz = struct.unpack("<I", buf[pos + 4:pos + 8])[0]
        if fourcc == b"ANMF":
            # ANMF payload: x(3B), y(3B), w-1(3B), h-1(3B)
            buf[pos + 8 + 6:pos + 8 + 9] = (136 - 1).to_bytes(3, "little")
            return bytes(buf)
        pos += 8 + sz + (sz & 1)
    raise AssertionError("expected ANMF chunk in animated WebP")


def make_synth_webp_anmf_exceeds_canvas() -> bytes:
    # Synthetic animated WebP: 8x8 VP8X canvas with ANMF claiming width=136.
    vp8x = b"VP8X" + struct.pack("<I", 10) + bytes([0x02, 0, 0, 0, 7, 0, 0, 7, 0, 0])
    anim = b"ANIM" + struct.pack("<I", 6) + b"\x00" * 6
    sub_vp8_payload = b"\x00\x00\x00\x9d\x01\x2a" + struct.pack("<HH", 8, 8)
    sub_vp8 = b"VP8 " + struct.pack("<I", len(sub_vp8_payload)) + sub_vp8_payload
    anmf_hdr = (
        (0).to_bytes(3, "little")
        + (0).to_bytes(3, "little")
        + (136 - 1).to_bytes(3, "little")
        + (8 - 1).to_bytes(3, "little")
        + (100).to_bytes(3, "little")
        + b"\x00"
    )
    anmf_payload = anmf_hdr + sub_vp8
    anmf = b"ANMF" + struct.pack("<I", len(anmf_payload)) + anmf_payload
    body = b"WEBP" + vp8x + anim + anmf
    return b"RIFF" + struct.pack("<I", len(body)) + body


def make_synth_vp8_webp(width: int = 2, height: int = 1) -> bytes:
    vp8_payload = b"\x00\x00\x00\x9d\x01\x2a" + struct.pack("<HH", width, height)
    vp8_chunk = b"VP8 " + struct.pack("<I", len(vp8_payload)) + vp8_payload
    return b"RIFF" + struct.pack("<I", 4 + len(vp8_chunk)) + b"WEBP" + vp8_chunk


def make_synth_webp_iccp_after_image() -> bytes:
    vp8x = b"VP8X" + struct.pack("<I", 10) + bytes([0x20, 0, 0, 0, 1, 0, 0, 0, 0, 0])
    vp8_payload = b"\x00\x00\x00\x9d\x01\x2a" + struct.pack("<HH", 2, 1)
    vp8 = b"VP8 " + struct.pack("<I", len(vp8_payload)) + vp8_payload
    iccp = b"ICCP" + struct.pack("<I", 4) + b"iccp"
    body = b"WEBP" + vp8x + vp8 + iccp
    return b"RIFF" + struct.pack("<I", len(body)) + body


def make_webp_anmf_reserved_flags(anim_webp: bytes) -> bytes:
    buf = bytearray(anim_webp)
    pos = 12
    while pos + 8 <= len(buf):
        fourcc = bytes(buf[pos:pos + 4])
        sz = struct.unpack("<I", buf[pos + 4:pos + 8])[0]
        if fourcc == b"ANMF":
            buf[pos + 8 + 15] |= 0x04  # set reserved bit 2 (0xFC mask)
            return bytes(buf)
        pos += 8 + sz + (sz & 1)
    raise AssertionError("expected ANMF chunk in animated WebP")


def make_indexed_png_trns_before_plte() -> bytes:
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 3, 0, 0, 0))
    trns = _png_chunk(b"tRNS", b"\xff")
    plte = _png_chunk(b"PLTE", b"\x10\x20\x30")
    idat = _png_chunk(b"IDAT", zlib.compress(b"\x00\x00"))
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + trns + plte + idat + iend


def make_indexed_png_bad_hist_len() -> bytes:
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 3, 0, 0, 0))
    plte = _png_chunk(b"PLTE", b"\x10\x20\x30")  # 1 entry -> hIST must be 2 bytes
    hist = _png_chunk(b"hIST", b"\x00\x01\x00\x02")  # 4 bytes != 2 * 1
    idat = _png_chunk(b"IDAT", zlib.compress(b"\x00\x00"))
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + plte + hist + idat + iend


def make_webp_vp8x_missing_iccp(static_webp: bytes) -> bytes:
    # Wrap a real VP8/VP8L chunk inside a VP8X container with ICC flag (0x20) set
    # but NO ICCP chunk present.
    assert static_webp[:4] == b"RIFF" and static_webp[8:12] == b"WEBP"
    pos = 12
    vp8_chunk = b""
    while pos + 8 <= len(static_webp):
        fourcc = static_webp[pos:pos + 4]
        sz = struct.unpack("<I", static_webp[pos + 4:pos + 8])[0]
        end = pos + 8 + sz + (sz & 1)
        if fourcc in (b"VP8 ", b"VP8L"):
            vp8_chunk = static_webp[pos:end]
            break
        pos = end
    assert vp8_chunk
    # VP8X: flags=0x20 (ICC), 3 reserved zero bytes, canvas width-1 (3B LE), height-1 (3B LE)
    vp8x_payload = bytes([0x20, 0, 0, 0, 7, 0, 0, 7, 0, 0])
    vp8x_chunk = b"VP8X" + struct.pack("<I", 10) + vp8x_payload
    body = b"WEBP" + vp8x_chunk + vp8_chunk
    return b"RIFF" + struct.pack("<I", len(body)) + body


def make_simple_webp_with_trailing_alph(static_webp: bytes) -> bytes:
    assert static_webp[:4] == b"RIFF" and static_webp[8:12] == b"WEBP"
    trailing_alph = b"ALPH" + struct.pack("<I", 2) + b"\x00\x00"
    combined = static_webp + trailing_alph
    return b"RIFF" + struct.pack("<I", len(combined) - 8) + combined[8:]


def make_duplicate_vp8_webp(static_webp: bytes) -> bytes:
    # Duplicate the VP8 / VP8L chunk inside a valid still WebP and adjust the RIFF size header.
    assert static_webp[:4] == b"RIFF" and static_webp[8:12] == b"WEBP"
    pos = 12
    dup_chunk = b""
    while pos + 8 <= len(static_webp):
        fourcc = static_webp[pos:pos + 4]
        sz = struct.unpack("<I", static_webp[pos + 4:pos + 8])[0]
        end = pos + 8 + sz + (sz & 1)
        if fourcc in (b"VP8 ", b"VP8L"):
            dup_chunk = static_webp[pos:end]
            break
        pos = end
    assert dup_chunk, "expected VP8/VP8L chunk in static WebP"
    combined = static_webp + dup_chunk
    return b"RIFF" + struct.pack("<I", len(combined) - 8) + combined[8:]


def make_2frame_apng(*, strip_frame2_zlib_trailer: bool = False) -> bytes:
    ihdr = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 2, 2, 8, 2, 0, 0, 0))
    actl = _png_chunk(b"acTL", struct.pack(">II", 2, 0))
    fctl0 = _png_chunk(b"fcTL", struct.pack(">IIIIIHHBB", 0, 2, 2, 0, 0, 1, 10, 0, 0))
    frame_raw = b"\x00\x01\x02\x03\x04\x05\x06" * 2
    idat = _png_chunk(b"IDAT", zlib.compress(frame_raw))
    fctl1 = _png_chunk(b"fcTL", struct.pack(">IIIIIHHBB", 1, 2, 2, 0, 0, 1, 10, 0, 0))
    z2 = zlib.compress(frame_raw)
    if strip_frame2_zlib_trailer:
        z2 = z2[:-4]
    fdat1 = _png_chunk(b"fdAT", struct.pack(">I", 2) + z2)
    iend = _png_chunk(b"IEND", b"")
    return PNG_HEADER + ihdr + actl + fctl0 + idat + fctl1 + fdat1 + iend


def make_1byte_scan_512x512_jpeg() -> bytes:
    # Exact 512x512 JPEG reduced to 1 scan byte + EOI (0xFFD9), which libjpeg silently decodes.
    if COMFY_GEN._PILImage is not None:
        buf = io.BytesIO()
        COMFY_GEN._PILImage.new("RGB", (512, 512), (12, 34, 56)).save(buf, format="JPEG")
        raw = buf.getvalue()
        sos_pos = raw.find(b"\xff\xda")
        assert sos_pos != -1
        sos_len = struct.unpack(">H", raw[sos_pos + 2:sos_pos + 4])[0]
        return raw[:sos_pos + 2 + sos_len] + b"\x00\xff\xd9"
    sof0_body = struct.pack(">BHHBBBB", 8, 512, 512, 1, 1, 0x11, 0)
    sof0_seg = b"\xff\xc0" + struct.pack(">H", len(sof0_body) + 2) + sof0_body
    sos_body = bytes([1, 1, 0x00, 0, 63, 0])
    sos_seg = b"\xff\xda" + struct.pack(">H", len(sos_body) + 2) + sos_body
    return b"\xff\xd8" + sof0_seg + sos_seg + b"\x00\xff\xd9"

REPO_ROOT = Path(__file__).resolve().parent.parent
COMFY_GEN_BIN = Path(os.environ.get("COMFY_GEN_BIN", str(REPO_ROOT / "home/scripts/comfy-gen")))


def load_comfy_gen_module():
    source_path = REPO_ROOT / "home/scripts/comfy-gen"
    loader = importlib.machinery.SourceFileLoader("comfy_gen_mod", str(source_path))
    spec = importlib.util.spec_from_loader("comfy_gen_mod", loader)
    assert spec is not None
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


COMFY_GEN = load_comfy_gen_module()


class MockComfyState:
    def __init__(self) -> None:
        self.reset()

    def reset(self) -> None:
        self.prompt_requests: list[dict[str, Any]] = []
        self.history_requests: list[str] = []
        self.view_requests: list[dict[str, list[str]]] = []
        self.prompt_status: int = 200
        self.prompt_response: dict[str, Any] = {
            "prompt_id": "pid-default-1",
            "number": 1,
            "node_errors": {},
        }
        self.history_sequence: list[dict[str, Any]] = []
        self.history_poll_count: int = 0
        self.view_files: dict[tuple[str, str, str], bytes] = {}
        self.view_content_types: dict[tuple[str, str, str], str] = {}
        self.view_declared_lengths: dict[tuple[str, str, str], int | None] = {}
        self.view_status: int = 200
        self.prompt_delay: float = 0.0
        self.prompt_trickle: tuple[int, float] | None = None
        self.prompt_redirect: str | None = None
        self.prompt_raw_body: bytes | None = None
        self.prompt_reason: str | None = None
        self.history_delay: float = 0.0
        self.view_trickle: tuple[int, float] | None = None


class MockComfyHandler(BaseHTTPRequestHandler):
    state: MockComfyState

    def log_message(self, format: str, *args: Any) -> None:  # noqa: A002
        return

    def _send_json(
        self,
        code: int,
        payload: Any,
        *,
        trickle: tuple[int, float] | None = None,
    ) -> None:
        raw = json.dumps(payload).encode("utf-8")
        self.send_response(code)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(raw)))
        self.end_headers()
        try:
            if trickle is not None:
                chunk_size, pause_s = trickle
                for offset in range(0, len(raw), chunk_size):
                    self.wfile.write(raw[offset:offset + chunk_size])
                    self.wfile.flush()
                    time.sleep(pause_s)
            else:
                self.wfile.write(raw)
        except OSError:
            pass

    def do_POST(self) -> None:  # noqa: N802
        if not self.path.endswith("/prompt"):
            self._send_json(404, {"error": "not found"})
            return
        length = int(self.headers.get("Content-Length", "0"))
        body = self.rfile.read(length)
        self.state.prompt_requests.append(json.loads(body.decode("utf-8")))
        if self.state.prompt_delay > 0:
            time.sleep(self.state.prompt_delay)
        if self.state.prompt_redirect is not None:
            body_bytes = b"redirecting"
            self.send_response(302)
            self.send_header("Location", self.state.prompt_redirect)
            self.send_header("Content-Length", str(len(body_bytes)))
            self.end_headers()
            try:
                self.wfile.write(body_bytes)
            except OSError:
                pass
            return
        if self.state.prompt_raw_body is not None:
            raw = self.state.prompt_raw_body
            self.send_response(self.state.prompt_status, self.state.prompt_reason)
            self.send_header("Content-Type", "text/plain")
            self.send_header("Content-Length", str(len(raw)))
            self.end_headers()
            try:
                self.wfile.write(raw)
            except OSError:
                pass
            return
        self._send_json(
            self.state.prompt_status,
            self.state.prompt_response,
            trickle=self.state.prompt_trickle,
        )

    def do_GET(self) -> None:  # noqa: N802
        parsed = urllib.parse.urlparse(self.path)
        if parsed.path.startswith("/history/"):
            pid = urllib.parse.unquote(parsed.path[len("/history/"):])
            self.state.history_requests.append(pid)
            idx = self.state.history_poll_count
            self.state.history_poll_count += 1
            if self.state.history_delay > 0:
                time.sleep(self.state.history_delay)
            if not self.state.history_sequence:
                self._send_json(200, {})
                return
            pos = min(idx, len(self.state.history_sequence) - 1)
            self._send_json(200, self.state.history_sequence[pos])
            return

        if parsed.path == "/view":
            qs = urllib.parse.parse_qs(parsed.query, keep_blank_values=True)
            self.state.view_requests.append(qs)
            filename = qs.get("filename", [""])[0]
            subfolder = qs.get("subfolder", [""])[0]
            img_type = qs.get("type", ["output"])[0]
            key = (filename, subfolder, img_type)
            if self.state.view_status != 200 or key not in self.state.view_files:
                self._send_json(self.state.view_status if self.state.view_status != 200 else 404, {"error": "missing"})
                return
            data = self.state.view_files[key]
            content_type = self.state.view_content_types.get(key, "image/png")
            self.send_response(200)
            if content_type:
                self.send_header("Content-Type", content_type)
            if key in self.state.view_declared_lengths:
                declared = self.state.view_declared_lengths[key]
                if declared is not None:
                    self.send_header("Content-Length", str(declared))
                else:
                    self.send_header("Connection", "close")
                    self.close_connection = True
            else:
                self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            try:
                if self.state.view_trickle is not None:
                    chunk_size, pause_s = self.state.view_trickle
                    for offset in range(0, len(data), chunk_size):
                        self.wfile.write(data[offset:offset + chunk_size])
                        self.wfile.flush()
                        time.sleep(pause_s)
                else:
                    self.wfile.write(data)
                    self.wfile.flush()
            except OSError:
                pass
            if key in self.state.view_declared_lengths:
                self.close_connection = True
            return

        self._send_json(404, {"error": "not found"})


def get_closed_port() -> int:
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as sock:
        sock.bind(("127.0.0.1", 0))
        return sock.getsockname()[1]


class ComfyGenTest(unittest.TestCase):
    server: ThreadingHTTPServer
    thread: threading.Thread
    state: MockComfyState
    base_url: str

    @classmethod
    def setUpClass(cls) -> None:
        cls.state = MockComfyState()

        class BoundHandler(MockComfyHandler):
            state = cls.state

        cls.server = ThreadingHTTPServer(("127.0.0.1", 0), BoundHandler)
        port = cls.server.server_address[1]
        cls.base_url = f"http://127.0.0.1:{port}"
        cls.thread = threading.Thread(target=cls.server.serve_forever, daemon=True)
        cls.thread.start()

    @classmethod
    def tearDownClass(cls) -> None:
        cls.server.shutdown()
        cls.server.server_close()
        cls.thread.join(timeout=5)

    def setUp(self) -> None:
        self.state.reset()
        self.tmp = tempfile.TemporaryDirectory()
        self.tmp_path = Path(self.tmp.name)
        self.output_dir = self.tmp_path / "comfyui-output"
        self.output_dir.mkdir(parents=True, exist_ok=True)

    def tearDown(self) -> None:
        self.tmp.cleanup()

    def run_cli(
        self,
        args: list[str],
        *,
        stdin_text: str | None = None,
        env_extra: dict[str, str] | None = None,
    ) -> subprocess.CompletedProcess[str]:
        env = os.environ.copy()
        env["COMFYUI_OUTPUT_DIR"] = str(self.output_dir)
        env["COMFYUI_POLL_INTERVAL"] = "0.02"
        env.pop("COMFYUI_URL", None)
        if env_extra:
            env.update(env_extra)
        return subprocess.run(
            [str(COMFY_GEN_BIN), *args],
            input=stdin_text,
            text=True,
            capture_output=True,
            env=env,
            timeout=15,
            check=False,
        )

    def test_turbo_preset_and_dry_run_payload(self) -> None:
        closed_url = f"http://127.0.0.1:{get_closed_port()}"
        res = self.run_cli(["--dry-run", "--url", closed_url, "a serene bamboo forest"])
        self.assertEqual(res.returncode, 0, res.stderr)
        payload = json.loads(res.stdout)
        self.assertIn("client_id", payload)
        g = payload["prompt"]
        self.assertEqual(g["1"]["class_type"], "UNETLoader")
        self.assertEqual(g["1"]["inputs"], {"unet_name": "anima-turbo-v1.2b.safetensors", "weight_dtype": "default"})
        self.assertEqual(g["2"]["class_type"], "CLIPLoader")
        self.assertEqual(
            g["2"]["inputs"],
            {"clip_name": "qwen_3_06b_base.safetensors", "type": "stable_diffusion", "device": "default"},
        )
        self.assertEqual(g["3"]["class_type"], "VAELoader")
        self.assertEqual(g["3"]["inputs"], {"vae_name": "qwen_image_vae.safetensors"})
        self.assertEqual(g["4"]["inputs"], {"width": 1024, "height": 1024, "batch_size": 1})
        self.assertEqual(g["5"]["inputs"], {"text": "a serene bamboo forest", "clip": ["2", 0]})
        self.assertEqual(g["6"]["inputs"]["text"], COMFY_GEN.DEFAULT_NEGATIVE)
        self.assertEqual(g["7"]["inputs"]["steps"], 10)
        self.assertEqual(g["7"]["inputs"]["cfg"], 1.0)
        self.assertEqual(g["7"]["inputs"]["sampler_name"], "euler")
        self.assertEqual(g["7"]["inputs"]["scheduler"], "simple")
        self.assertEqual(g["7"]["inputs"]["denoise"], 1.0)
        seed = g["7"]["inputs"]["seed"]
        self.assertIsInstance(seed, int)
        self.assertGreater(seed, 0)
        self.assertLessEqual(seed, (1 << 53) - 1)
        self.assertIn(f"seed={seed}", res.stderr)
        self.assertEqual(g["8"]["inputs"], {"samples": ["7", 0], "vae": ["3", 0]})
        self.assertEqual(g["9"]["inputs"], {"images": ["8", 0], "filename_prefix": "comfy-gen"})

    def test_aesthetic_preset_and_all_overrides(self) -> None:
        res_preset = self.run_cli(["--dry-run", "-m", "aesthetic", "-p", "moonlit temple"])
        self.assertEqual(res_preset.returncode, 0, res_preset.stderr)
        g = json.loads(res_preset.stdout)["prompt"]
        self.assertEqual(g["1"]["inputs"]["unet_name"], "anima-aesthetic-v1.1.safetensors")
        self.assertEqual(g["7"]["inputs"]["steps"], 30)
        self.assertEqual(g["7"]["inputs"]["cfg"], 4.5)
        self.assertEqual(g["7"]["inputs"]["sampler_name"], "er_sde")
        self.assertEqual(g["7"]["inputs"]["scheduler"], "simple")

        res_override = self.run_cli(
            [
                "--dry-run",
                "-m",
                "aesthetic",
                "--unet",
                "custom-unet.safetensors",
                "--clip",
                "custom-clip.safetensors",
                "--clip-type",
                "sdxl",
                "--vae",
                "custom-vae.safetensors",
                "-n",
                "",
                "--steps",
                "18",
                "--cfg",
                "2.5",
                "--sampler",
                "dpmpp_2m",
                "--scheduler",
                "karras",
                "--denoise",
                "0.75",
                "--seed",
                "42",
                "--size",
                "832x1216",
                "--width",
                "896",
                "--batch",
                "3",
                "--prefix",
                "portraits/hero",
                "cyberpunk fox",
            ]
        )
        self.assertEqual(res_override.returncode, 0, res_override.stderr)
        go = json.loads(res_override.stdout)["prompt"]
        self.assertEqual(go["1"]["inputs"]["unet_name"], "custom-unet.safetensors")
        self.assertEqual(go["2"]["inputs"]["clip_name"], "custom-clip.safetensors")
        self.assertEqual(go["2"]["inputs"]["type"], "sdxl")
        self.assertEqual(go["3"]["inputs"]["vae_name"], "custom-vae.safetensors")
        self.assertEqual(go["4"]["inputs"], {"width": 896, "height": 1216, "batch_size": 3})
        self.assertEqual(go["5"]["inputs"]["text"], "cyberpunk fox")
        self.assertEqual(go["6"]["inputs"]["text"], "")
        self.assertEqual(go["7"]["inputs"]["steps"], 18)
        self.assertEqual(go["7"]["inputs"]["cfg"], 2.5)
        self.assertEqual(go["7"]["inputs"]["sampler_name"], "dpmpp_2m")
        self.assertEqual(go["7"]["inputs"]["scheduler"], "karras")
        self.assertEqual(go["7"]["inputs"]["denoise"], 0.75)
        self.assertEqual(go["7"]["inputs"]["seed"], 42)
        self.assertEqual(go["9"]["inputs"]["filename_prefix"], "portraits/hero")

    def test_stdin_prompt_dash_and_piped(self) -> None:
        r1 = self.run_cli(["--dry-run", "-"], stdin_text="  prompt from dash stdin \n")
        self.assertEqual(r1.returncode, 0, r1.stderr)
        self.assertEqual(json.loads(r1.stdout)["prompt"]["5"]["inputs"]["text"], "prompt from dash stdin")

        r2 = self.run_cli(["--dry-run"], stdin_text="prompt from piped stdin\n")
        self.assertEqual(r2.returncode, 0, r2.stderr)
        self.assertEqual(json.loads(r2.stdout)["prompt"]["5"]["inputs"]["text"], "prompt from piped stdin")

    def test_validation_errors(self) -> None:
        bad_cases = [
            (["--dry-run", "--size", "not-a-size", "hi"], "--size"),
            (["--dry-run", "--size", "1025x1024", "hi"], "multiple of 8"),
            (["--dry-run", "--width", "0", "hi"], "multiple of 8"),
            (["--dry-run", "--steps", "0", "hi"], "--steps"),
            (["--dry-run", "--denoise", "1.5", "hi"], "--denoise"),
            (["--dry-run", "--seed", "-1", "hi"], "--seed"),
            (["--dry-run", "--batch", "0", "hi"], "--batch"),
            (["--dry-run", "--prefix", "../escape", "hi"], "--prefix"),
            (["--dry-run", "-p", "a", "b"], "not both"),
        ]
        for args, expected in bad_cases:
            res = self.run_cli(args)
            self.assertEqual(res.returncode, 2, f"args={args} stdout={res.stdout} stderr={res.stderr}")
            self.assertIn(expected, res.stderr)

        # --size must never echo user input / credentials and must guard huge digit strings cleanly
        r_size_secret = self.run_cli(["--dry-run", "--size", "http://user:SIZE_SECRET@localhost/", "hi"])
        self.assertEqual(r_size_secret.returncode, 2)
        self.assertIn("invalid --size: expected WxH", r_size_secret.stderr)
        self.assertNotIn("SIZE_SECRET", r_size_secret.stderr)
        self.assertNotIn("localhost", r_size_secret.stderr)

        r_size_huge = self.run_cli(["--dry-run", "--size", ("9" * 5000) + "x8", "hi"])
        self.assertEqual(r_size_huge.returncode, 2)
        self.assertIn("invalid --size: expected WxH", r_size_huge.stderr)
        self.assertNotIn("traceback", r_size_huge.stderr.lower())

        # COMFYUI_POLL_INTERVAL must never echo raw env values (including ANSI / Bearer secrets)
        r_poll = self.run_cli(
            ["--url", self.base_url, "--no-wait", "hi"],
            env_extra={"COMFYUI_POLL_INTERVAL": "Bearer\x1b[31m POLL_ENV_SECRET"},
        )
        self.assertEqual(r_poll.returncode, 2)
        self.assertIn("invalid COMFYUI_POLL_INTERVAL: expected positive number", r_poll.stderr)
        self.assertNotIn("POLL_ENV_SECRET", r_poll.stderr)
        self.assertNotIn("\x1b", r_poll.stderr)

        # Raw invalid UTF-8 bytes in prompt argv (surrogateescape) must exit 2 cleanly without traceback
        cmd_bytes: list[bytes] = [
            os.fsencode(str(COMFY_GEN_BIN))
            if COMFY_GEN_BIN != (REPO_ROOT / "home/scripts/comfy-gen")
            else os.fsencode(sys.executable),
        ]
        if COMFY_GEN_BIN == (REPO_ROOT / "home/scripts/comfy-gen"):
            cmd_bytes.append(os.fsencode(str(COMFY_GEN_BIN)))
        cmd_bytes.extend([b"--dry-run", b"hello\xffworld"])
        r_raw_utf8 = subprocess.run(cmd_bytes, capture_output=True, timeout=30)
        stderr_txt = r_raw_utf8.stderr.decode("utf-8", errors="replace")
        self.assertEqual(r_raw_utf8.returncode, 2, stderr_txt)
        self.assertIn("surrogate", stderr_txt.lower())
        self.assertNotIn("traceback", stderr_txt.lower())

    def test_no_wait_plain_and_json(self) -> None:
        self.state.prompt_response = {"prompt_id": "pid-nowait-99", "number": 1, "node_errors": {}}
        res = self.run_cli(["--url", self.base_url, "--no-wait", "--seed", "777", "quick test"])
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "pid-nowait-99")
        self.assertEqual(self.state.history_requests, [])

        res_json = self.run_cli(["--url", self.base_url, "--no-wait", "--json", "--seed", "777", "quick test"])
        self.assertEqual(res_json.returncode, 0, res_json.stderr)
        data = json.loads(res_json.stdout)
        self.assertEqual(data["prompt_id"], "pid-nowait-99")
        self.assertEqual(data["seed"], 777)
        self.assertEqual(data["model"], "turbo")
        self.assertEqual(data["unet"], "anima-turbo-v1.2b.safetensors")
        self.assertEqual(data["images"], [])
        self.assertIsInstance(data["elapsed_s"], float)

    def test_workflow_bare_wrapped_and_ui_rejection(self) -> None:
        bare = {
            "1": {"class_type": "SaveImage", "inputs": {"images": ["0", 0], "filename_prefix": "raw"}},
        }
        bare_path = self.tmp_path / "bare.json"
        bare_path.write_text(json.dumps(bare), encoding="utf-8")

        res_bare = self.run_cli(["--dry-run", "--workflow", str(bare_path)])
        self.assertEqual(res_bare.returncode, 0, res_bare.stderr)
        self.assertEqual(json.loads(res_bare.stdout)["prompt"], bare)

        wrapped = {"prompt": bare, "client_id": "custom-client", "extra_data": {"foo": "bar"}}
        wrapped_path = self.tmp_path / "wrapped.json"
        wrapped_path.write_text(json.dumps(wrapped), encoding="utf-8")

        res_wrapped = self.run_cli(["--dry-run", "--workflow", str(wrapped_path)])
        self.assertEqual(res_wrapped.returncode, 0, res_wrapped.stderr)
        parsed_wrapped = json.loads(res_wrapped.stdout)
        self.assertEqual(parsed_wrapped["prompt"], bare)
        self.assertEqual(parsed_wrapped["client_id"], "custom-client")
        self.assertEqual(parsed_wrapped["extra_data"], {"foo": "bar"})

        ui_graph = {"last_node_id": 9, "nodes": [{"id": 1, "type": "KSampler"}], "links": []}
        ui_path = self.tmp_path / "ui.json"
        ui_path.write_text(json.dumps(ui_graph), encoding="utf-8")

        res_ui = self.run_cli(["--dry-run", "--workflow", str(ui_path)])
        self.assertEqual(res_ui.returncode, 2)
        self.assertIn("UI-format", res_ui.stderr)
        self.assertIn("API format", res_ui.stderr)

        res_conflict = self.run_cli(["--dry-run", "--workflow", str(bare_path), "--steps", "20"])
        self.assertEqual(res_conflict.returncode, 2)
        self.assertIn("--workflow cannot be combined", res_conflict.stderr)

        # Invalid UTF-8 workflow file must fail cleanly without a traceback
        bad_utf8_path = self.tmp_path / "bad-utf8.json"
        bad_utf8_path.write_bytes(b"\xff\xfe\x00\x80invalid")
        res_bad_utf8 = self.run_cli(["--dry-run", "--workflow", str(bad_utf8_path)])
        self.assertEqual(res_bad_utf8.returncode, 2)
        self.assertIn("failed to read workflow", res_bad_utf8.stderr.lower())
        self.assertNotIn("traceback", res_bad_utf8.stderr.lower())

        # Workflow containing NaN / Infinity or nested lone surrogates must be rejected before submission
        nan_path = self.tmp_path / "nan-wf.json"
        nan_path.write_text('{"1": {"class_type": "KSampler", "inputs": {"cfg": NaN}}}', encoding="utf-8")
        r_nan = self.run_cli(["--url", self.base_url, "--workflow", str(nan_path)])
        self.assertEqual(r_nan.returncode, 2)
        self.assertIn("invalid json", r_nan.stderr.lower())
        self.assertNotIn("traceback", r_nan.stderr.lower())
        self.assertEqual(self.state.prompt_requests, [])

        surr_path = self.tmp_path / "surr-wf.json"
        surr_path.write_text(
            '{"1": {"class_type": "CLIPTextEncode", "inputs": {"nested": [{"text": "bad\\ud800val"}]}}}',
            encoding="utf-8",
        )
        r_surr = self.run_cli(["--url", self.base_url, "--workflow", str(surr_path)])
        self.assertEqual(r_surr.returncode, 2)
        self.assertIn("surrogate", r_surr.stderr.lower())
        self.assertNotIn("traceback", r_surr.stderr.lower())
        self.assertEqual(self.state.prompt_requests, [])

        # --workflow error messages must never echo raw path or ANSI/Bearer secrets
        r_wf_secret = self.run_cli(["--dry-run", "--workflow", "Bearer\x1b[0m WF_PATH_SECRET.json"])
        self.assertEqual(r_wf_secret.returncode, 2)
        self.assertIn("failed to read workflow", r_wf_secret.stderr.lower())
        self.assertNotIn("WF_PATH_SECRET", r_wf_secret.stderr)
        self.assertNotIn("\x1b", r_wf_secret.stderr)

        # --workflow - reads raw API JSON from stdin and works end-to-end with --json
        pid = "pid-wf-stdin"
        expected_file = self.output_dir / "raw_00001_.png"
        expected_file.write_bytes(b"PNG-WF")
        self.state.prompt_response = {"prompt_id": pid, "number": 1, "node_errors": {}}
        self.state.history_sequence = [
            {
                pid: {
                    "outputs": {
                        "1": {"images": [{"filename": "raw_00001_.png", "subfolder": "", "type": "output"}]}
                    },
                    "status": {"status_str": "success", "completed": True, "messages": []},
                }
            }
        ]
        res_stdin = self.run_cli(
            ["--workflow", "-", "--json"],
            stdin_text=json.dumps(bare),
            env_extra={"COMFYUI_URL": self.base_url},
        )
        self.assertEqual(res_stdin.returncode, 0, res_stdin.stderr)
        wf_json = json.loads(res_stdin.stdout)
        self.assertEqual(wf_json["prompt_id"], pid)
        self.assertIsNone(wf_json["seed"])
        self.assertIsNone(wf_json["model"])
        self.assertIsNone(wf_json["unet"])
        self.assertEqual(wf_json["images"], [str(expected_file.resolve())])

    def test_local_resolution_with_subfolder_and_json_mode(self) -> None:
        pid = "pid-local-1"
        sub = self.output_dir / "portraits" / "2026"
        sub.mkdir(parents=True, exist_ok=True)
        expected_file = sub / "hero_00001_.png"
        expected_file.write_bytes(b"\x89PNG\r\n\x1a\nfakedata")

        self.state.prompt_response = {"prompt_id": pid, "number": 1, "node_errors": {}}
        self.state.history_sequence = [
            {},
            {
                pid: {
                    "outputs": {},
                    "status": {"status_str": "running", "completed": False, "messages": []},
                }
            },
            {
                pid: {
                    "outputs": {
                        "9": {
                            "images": [
                                {
                                    "filename": "hero_00001_.png",
                                    "subfolder": "portraits/2026",
                                    "type": "output",
                                }
                            ]
                        }
                    },
                    "status": {"status_str": "success", "completed": True, "messages": []},
                }
            },
        ]

        res = self.run_cli(["--url", self.base_url, "--seed", "1234", "--json", "sunset"])
        self.assertEqual(res.returncode, 0, res.stderr)
        data = json.loads(res.stdout)
        self.assertEqual(data["prompt_id"], pid)
        self.assertEqual(data["seed"], 1234)
        self.assertEqual(data["images"], [str(expected_file.resolve())])
        self.assertEqual(len(self.state.history_requests), 3)

        # Non-ASCII digit node ID ("²") and 5000-digit numeric key must not crash _node_sort_key
        huge_key = "9" * 5000
        imgs = COMFY_GEN.extract_output_images(
            {
                "outputs": {
                    "\u00b2": {"images": [{"filename": "sup.png", "subfolder": "", "type": "output"}]},
                    huge_key: {"images": [{"filename": "huge.png", "subfolder": "", "type": "output"}]},
                    "9": {"images": [{"filename": "nine.png", "subfolder": "", "type": "output"}]},
                }
            }
        )
        self.assertEqual([img["filename"] for img in imgs], ["nine.png", "huge.png", "sup.png"])

    def test_output_single_file_directory_and_batch_via_view(self) -> None:
        pid = "pid-view-1"
        self.state.prompt_response = {"prompt_id": pid, "number": 1, "node_errors": {}}
        self.state.history_sequence = [
            {
                pid: {
                    "outputs": {
                        "9": {
                            "images": [
                                {"filename": "img_00001_.png", "subfolder": "sub", "type": "output"},
                            ]
                        }
                    },
                    "status": {"status_str": "success", "completed": True, "messages": []},
                }
            }
        ]
        single_png = make_png(b"SINGLE-BYTES")
        self.state.view_files[("img_00001_.png", "sub", "output")] = single_png

        # 1) Single file path (and explicit single-file overwrite)
        single_dest = self.tmp_path / "nested" / "result.png"
        r1 = self.run_cli(["--url", self.base_url, "-o", str(single_dest), "cat"])
        self.assertEqual(r1.returncode, 0, r1.stderr)
        self.assertEqual(r1.stdout.strip(), str(single_dest))
        self.assertEqual(single_dest.read_bytes(), single_png)
        # Ensure atomic write left no temp files behind
        self.assertEqual(list(single_dest.parent.iterdir()), [single_dest])

        # Explicit single-file overwrite replaces existing file atomically
        updated_png = make_png(b"SINGLE-OVERWRITE")
        self.state.history_poll_count = 0
        self.state.view_files[("img_00001_.png", "sub", "output")] = updated_png
        r1b = self.run_cli(["--url", self.base_url, "-o", str(single_dest), "cat"])
        self.assertEqual(r1b.returncode, 0, r1b.stderr)
        self.assertEqual(single_dest.read_bytes(), updated_png)

        self.state.view_files[("img_00001_.png", "sub", "output")] = single_png

        # 2) Existing directory target (and preserves pre-existing file on second run)
        self.state.history_poll_count = 0
        dir_dest = self.tmp_path / "existing-dir"
        dir_dest.mkdir()
        r2 = self.run_cli(["--url", self.base_url, "-o", str(dir_dest), "cat"])
        self.assertEqual(r2.returncode, 0, r2.stderr)
        saved_in_dir = dir_dest / "img_00001_.png"
        self.assertEqual(r2.stdout.strip(), str(saved_in_dir.resolve()))
        self.assertEqual(saved_in_dir.read_bytes(), single_png)

        self.state.history_poll_count = 0
        second_png = make_png(b"SECOND-IN-DIR")
        self.state.view_files[("img_00001_.png", "sub", "output")] = second_png
        r2_second = self.run_cli(["--url", self.base_url, "-o", str(dir_dest), "cat"])
        self.assertEqual(r2_second.returncode, 0, r2_second.stderr)
        saved_second = dir_dest / "img_00001__2.png"
        self.assertEqual(r2_second.stdout.strip(), str(saved_second.resolve()))
        self.assertEqual(saved_in_dir.read_bytes(), single_png)
        self.assertEqual(saved_second.read_bytes(), second_png)

        self.state.view_files[("img_00001_.png", "sub", "output")] = single_png

        # 2b) Non-existent directory target with trailing slash is created automatically
        self.state.history_poll_count = 0
        new_dir = self.tmp_path / "created-dir"
        r2b = self.run_cli(["--url", self.base_url, "-o", f"{new_dir}/", "cat"])
        self.assertEqual(r2b.returncode, 0, r2b.stderr)
        saved_in_new_dir = new_dir / "img_00001_.png"
        self.assertEqual(r2b.stdout.strip(), str(saved_in_new_dir.resolve()))
        self.assertEqual(saved_in_new_dir.read_bytes(), single_png)

        # 3) Multi-image batch saved to file path stem_1.png, stem_2.png (and preserves pre-existing numbered files)
        pid_batch = "pid-batch-2"
        self.state.history_poll_count = 0
        self.state.prompt_response = {"prompt_id": pid_batch, "number": 2, "node_errors": {}}
        self.state.history_sequence = [
            {
                pid_batch: {
                    "outputs": {
                        "9": {
                            "images": [
                                {"filename": "b_00001_.png", "subfolder": "", "type": "output"},
                                {"filename": "b_00002_.png", "subfolder": "", "type": "output"},
                            ]
                        }
                    },
                    "status": {"status_str": "success", "completed": True, "messages": []},
                }
            }
        ]
        batch_1 = make_png(b"BATCH-1")
        batch_2 = make_png(b"BATCH-2")
        self.state.view_files[("b_00001_.png", "", "output")] = batch_1
        self.state.view_files[("b_00002_.png", "", "output")] = batch_2

        batch_dest = self.tmp_path / "shot.png"
        r3 = self.run_cli(["--url", self.base_url, "--batch", "2", "-o", str(batch_dest), "dogs"])
        self.assertEqual(r3.returncode, 0, r3.stderr)
        expected_1 = self.tmp_path / "shot_1.png"
        expected_2 = self.tmp_path / "shot_2.png"
        self.assertEqual(r3.stdout.splitlines(), [str(expected_1), str(expected_2)])
        self.assertEqual(expected_1.read_bytes(), batch_1)
        self.assertEqual(expected_2.read_bytes(), batch_2)

        # Second multi-image batch into same prefix preserves shot_1.png/shot_2.png and writes shot_3/shot_4
        self.state.history_poll_count = 0
        batch_3 = make_png(b"BATCH-3")
        batch_4 = make_png(b"BATCH-4")
        self.state.view_files[("b_00001_.png", "", "output")] = batch_3
        self.state.view_files[("b_00002_.png", "", "output")] = batch_4
        r3b = self.run_cli(["--url", self.base_url, "--batch", "2", "-o", str(batch_dest), "dogs"])
        self.assertEqual(r3b.returncode, 0, r3b.stderr)
        expected_3 = self.tmp_path / "shot_3.png"
        expected_4 = self.tmp_path / "shot_4.png"
        self.assertEqual(r3b.stdout.splitlines(), [str(expected_3), str(expected_4)])
        self.assertEqual(expected_1.read_bytes(), batch_1)
        self.assertEqual(expected_2.read_bytes(), batch_2)
        self.assertEqual(expected_3.read_bytes(), batch_3)
        self.assertEqual(expected_4.read_bytes(), batch_4)

    def test_directory_batch_filename_collision_avoided(self) -> None:
        # Distinct subfolders + colliding names like (a_3.png, a.png, a.png, a.png) must never overwrite
        pid = "pid-collision"
        self.state.prompt_response = {"prompt_id": pid, "number": 1, "node_errors": {}}
        self.state.history_sequence = [
            {
                pid: {
                    "outputs": {
                        "9": {
                            "images": [
                                {"filename": "a_3.png", "subfolder": "s0", "type": "output"},
                                {"filename": "a.png", "subfolder": "s1", "type": "output"},
                                {"filename": "a.png", "subfolder": "s2", "type": "output"},
                                {"filename": "a.png", "subfolder": "s3", "type": "output"},
                            ]
                        }
                    },
                    "status": {"status_str": "success", "completed": True, "messages": []},
                }
            }
        ]
        img0 = make_png(b"IMG-0")
        img1 = make_png(b"IMG-1")
        img2 = make_png(b"IMG-2")
        img3 = make_png(b"IMG-3")
        self.state.view_files[("a_3.png", "s0", "output")] = img0
        self.state.view_files[("a.png", "s1", "output")] = img1
        self.state.view_files[("a.png", "s2", "output")] = img2
        self.state.view_files[("a.png", "s3", "output")] = img3

        out_dir = self.tmp_path / "collision-dir"
        out_dir.mkdir()
        res = self.run_cli(["--url", self.base_url, "-o", str(out_dir), "batch"])
        self.assertEqual(res.returncode, 0, res.stderr)
        paths = [Path(line) for line in res.stdout.splitlines()]
        self.assertEqual(len(paths), 4)
        self.assertEqual(len(set(paths)), 4)
        self.assertEqual(
            [p.name for p in paths],
            ["a_3.png", "a.png", "a_2.png", "a_4.png"],
        )
        self.assertEqual((out_dir / "a_3.png").read_bytes(), img0)
        self.assertEqual((out_dir / "a.png").read_bytes(), img1)
        self.assertEqual((out_dir / "a_2.png").read_bytes(), img2)
        self.assertEqual((out_dir / "a_4.png").read_bytes(), img3)

    def test_view_validation_rejects_empty_truncated_and_non_image_without_clobbering(self) -> None:
        pid = "pid-bad-view"
        self.state.prompt_response = {"prompt_id": pid, "number": 1, "node_errors": {}}
        self.state.history_sequence = [
            {
                pid: {
                    "outputs": {
                        "9": {"images": [{"filename": "bad.png", "subfolder": "", "type": "output"}]}
                    },
                    "status": {"status_str": "success", "completed": True, "messages": []},
                }
            }
        ]
        dest = self.tmp_path / "view-check" / "existing.png"
        dest.parent.mkdir()
        sentinel = make_png(b"EXISTING-DO-NOT-CLOBBER")
        dest.write_bytes(sentinel)

        bad_crc_png = bytearray(make_png(b"crc-test"))
        bad_crc_png[-1] ^= 0xFF
        no_idat_png = (
            PNG_HEADER
            + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
            + _png_chunk(b"IEND", b"")
        )
        empty_idat_png = (
            PNG_HEADER
            + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
            + _png_chunk(b"IDAT", b"")
            + _png_chunk(b"IEND", b"")
        )
        zlib_empty_png = (
            PNG_HEADER
            + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
            + _png_chunk(b"IDAT", zlib.compress(b""))
            + _png_chunk(b"IEND", b"")
        )
        corrupt_zlib_png = (
            PNG_HEADER
            + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
            + _png_chunk(b"IDAT", b"not-zlib-data")
            + _png_chunk(b"IEND", b"")
        )
        zero_dim_png = (
            PNG_HEADER
            + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 0, 1, 8, 2, 0, 0, 0))
            + _png_chunk(b"IDAT", zlib.compress(b"\x00"))
            + _png_chunk(b"IEND", b"")
        )
        width_only_tiff = (
            b"II"
            + struct.pack("<HI", 42, 8)
            + struct.pack("<H", 1)
            + struct.pack("<HHII", 256, 4, 1, 1)
            + struct.pack("<I", 0)
        )
        fake_avif = b"\x00\x00\x00\x10ftypavif\x00\x00\x00\x00\x00\x00\x00\x08mdat"

        base_png = make_png(b"dup-ihdr")
        dup_ihdr_png = base_png[:33] + base_png[8:]
        bad_cases = [
            (b"", "image/png", "empty", None),
            (b"<html><body>502 Bad Gateway</body></html>", "text/html; charset=utf-8; SENTINEL_CT_HDR", "non-image", None),
            (b"not valid image bytes", "image/png", "valid image", None),
            # Duplicate-IHDR PNG probe: p[:33] + p[8:]
            (dup_ihdr_png, "image/png", "valid image", None),
            # Degenerate 4-byte JPEG and 512x512 1-scan-byte + EOI truncated JPEG (libjpeg accepts it)
            (b"\xff\xd8\xff\xd9", "image/jpeg", "valid image", None),
            (make_1byte_scan_512x512_jpeg(), "image/jpeg", "valid image", None),
            # APNG (both complete and corrupted), orphan fcTL PNG, and unknown critical PNG chunk (XXXX)
            (make_2frame_apng(strip_frame2_zlib_trailer=False), "image/png", "valid image", None),
            (make_2frame_apng(strip_frame2_zlib_trailer=True), "image/png", "valid image", None),
            (make_orphan_fctl_png(), "image/png", "valid image", None),
            (make_unknown_critical_chunk_png(), "image/png", "valid image", None),
            # Strict PNG PLTE, tRNS, single-occurrence ancillary, consecutive IDAT, and ASCII-letter chunk rules
            (make_grayscale_png_with_plte(), "image/png", "valid image", None),
            (make_indexed_png(0, plte_entries=1, plte_after_idat=True), "image/png", "valid image", None),
            (make_indexed_png(255, plte_entries=1), "image/png", "valid image", None),
            (make_nonconsecutive_idat_png(), "image/png", "valid image", None),
            (make_nonalpha_chunk_png(), "image/png", "valid image", None),
            # PNG chunk with reserved 3rd-byte bit set (lowercase 'x' in tExt) must be rejected
            (
                PNG_HEADER
                + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
                + _png_chunk(b"tExt", b"k\x00v")
                + _png_chunk(b"IDAT", zlib.compress(b"\x00\x01\x02\x03"))
                + _png_chunk(b"IEND", b""),
                "image/png",
                "valid image",
                None,
            ),
            (make_rgba_png_with_dup_trns(), "image/png", "valid image", None),
            (make_dup_srgb_png(), "image/png", "valid image", None),
            (make_indexed_png_trns_before_plte(), "image/png", "valid image", None),
            (make_indexed_png_bad_hist_len(), "image/png", "valid image", None),
            (
                PNG_HEADER
                + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
                + _png_chunk(b"sBIT", b"")
                + _png_chunk(b"IDAT", zlib.compress(b"\x00\x01\x02\x03"))
                + _png_chunk(b"IEND", b""),
                "image/png",
                "valid image",
                None,
            ),
            (
                PNG_HEADER
                + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
                + _png_chunk(b"bKGD", b"")
                + _png_chunk(b"IDAT", zlib.compress(b"\x00\x01\x02\x03"))
                + _png_chunk(b"IEND", b""),
                "image/png",
                "valid image",
                None,
            ),
            # Out-of-range tRNS samples on grayscale (color_type 0) and truecolor RGB (color_type 2)
            (
                PNG_HEADER
                + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 0, 0, 0, 0))
                + _png_chunk(b"tRNS", struct.pack(">H", 256))
                + _png_chunk(b"IDAT", zlib.compress(b"\x00\x01"))
                + _png_chunk(b"IEND", b""),
                "image/png",
                "valid image",
                None,
            ),
            (
                PNG_HEADER
                + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
                + _png_chunk(b"tRNS", struct.pack(">HHH", 256, 0, 0))
                + _png_chunk(b"IDAT", zlib.compress(b"\x00\x01\x02\x03"))
                + _png_chunk(b"IEND", b""),
                "image/png",
                "valid image",
                None,
            ),
            # gAMA / sBIT appearing after PLTE, and sRGB + iCCP together
            (
                PNG_HEADER
                + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 3, 0, 0, 0))
                + _png_chunk(b"PLTE", b"\x10\x20\x30")
                + _png_chunk(b"gAMA", struct.pack(">I", 45455))
                + _png_chunk(b"IDAT", zlib.compress(b"\x00\x00"))
                + _png_chunk(b"IEND", b""),
                "image/png",
                "valid image",
                None,
            ),
            (
                PNG_HEADER
                + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 3, 0, 0, 0))
                + _png_chunk(b"PLTE", b"\x10\x20\x30")
                + _png_chunk(b"sBIT", b"\x08\x08\x08")
                + _png_chunk(b"IDAT", zlib.compress(b"\x00\x00"))
                + _png_chunk(b"IEND", b""),
                "image/png",
                "valid image",
                None,
            ),
            (
                PNG_HEADER
                + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
                + _png_chunk(b"sRGB", b"\x00")
                + _png_chunk(b"iCCP", b"icc\x00\x00" + zlib.compress(b"prof"))
                + _png_chunk(b"IDAT", zlib.compress(b"\x00\x01\x02\x03"))
                + _png_chunk(b"IEND", b""),
                "image/png",
                "valid image",
                None,
            ),
            # Degenerate 8-byte header-only TIFF and pixel-free width-only TIFF
            (b"II*\x00\x08\x00\x00\x00", "image/tiff", "valid image", None),
            (width_only_tiff, "image/tiff", "valid image", None),
            # Pixel-free fake AVIF
            (fake_avif, "image/avif", "valid image", None),
            # PNG with corrupted CRC-32, missing IDAT, empty IDAT, pixel-free zlib stream, corrupt zlib, zero dims
            (bytes(bad_crc_png), "image/png", "valid image", None),
            (no_idat_png, "image/png", "valid image", None),
            (empty_idat_png, "image/png", "valid image", None),
            (zlib_empty_png, "image/png", "valid image", None),
            (corrupt_zlib_png, "image/png", "valid image", None),
            (zero_dim_png, "image/png", "valid image", None),
            # Degenerate GIF without image descriptor
            (b"GIF89a\x01\x00\x01\x00\x00\x00\x00\x3b", "image/gif", "valid image", None),
            # Declared Content-Length: 20000 with only 8-byte PNG signature
            (PNG_HEADER, "image/png", "incomplete", 20000),
            # No Content-Length (Connection: close), truncated PNG missing IEND
            (make_png(b"partial")[:-12], "image/png", "valid image", "close"),
            # No Content-Length (Connection: close), truncated JPEG missing FFD9
            (JPEG_HEADER + b"truncated-jpeg", "image/jpeg", "valid image", "close"),
            # No Content-Length (Connection: close), WebP RIFF declared size > actual bytes
            (b"RIFF" + struct.pack("<I", 500) + b"WEBPshort", "image/webp", "valid image", "close"),
        ]
        for body, content_type, expected_err, length_mode in bad_cases:
            self.state.history_poll_count = 0
            self.state.view_declared_lengths.clear()
            self.state.view_files[("bad.png", "", "output")] = body
            self.state.view_content_types[("bad.png", "", "output")] = content_type
            if length_mode == "close":
                self.state.view_declared_lengths[("bad.png", "", "output")] = None
            elif isinstance(length_mode, int):
                self.state.view_declared_lengths[("bad.png", "", "output")] = length_mode
            res = self.run_cli(["--url", self.base_url, "-o", str(dest), "test"])
            self.assertNotEqual(res.returncode, 0, f"expected rejection for {(len(body), content_type, length_mode)}")
            self.assertIn(expected_err, res.stderr.lower())
            self.assertNotIn("SENTINEL_CT_HDR", res.stderr)
            self.assertEqual(dest.read_bytes(), sentinel)
            self.assertEqual(list(dest.parent.iterdir()), [dest])

        # Huge 5000-digit Content-Length header must fail cleanly without int-max-str-digits ValueError
        with self.assertRaises(COMFY_GEN.ComfyError) as cm_huge_cl:
            COMFY_GEN._parse_content_length({"content-length": "9" * 5000})
        self.assertIn("invalid content-length", str(cm_huge_cl.exception).lower())
        self.assertNotIn("9999999999", str(cm_huge_cl.exception))

        # Verify stdlib-only PNG decoder path directly (non-interlaced, Adam7 interlaced, zip-bomb, and rejections)
        zip_bomb_png = (
            PNG_HEADER
            + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
            + _png_chunk(b"IDAT", zlib.compress(b"\x00" * (2 * 1024 * 1024)))
            + _png_chunk(b"IEND", b"")
        )
        with mock.patch.object(COMFY_GEN, "_PILImage", None):
            self.assertTrue(COMFY_GEN._is_valid_image_payload(make_png(b"stdlib")))
            self.assertTrue(COMFY_GEN._is_valid_image_payload(make_interlaced_png()))
            self.assertTrue(COMFY_GEN._is_valid_image_payload(make_indexed_png(0, plte_entries=1)))
            self.assertFalse(COMFY_GEN._is_valid_image_payload(make_grayscale_png_with_plte()))
            self.assertFalse(COMFY_GEN._is_valid_image_payload(make_indexed_png(255, plte_entries=1)))
            self.assertFalse(COMFY_GEN._is_valid_image_payload(make_nonconsecutive_idat_png()))
            self.assertFalse(COMFY_GEN._is_valid_image_payload(make_nonalpha_chunk_png()))
            self.assertFalse(COMFY_GEN._is_valid_image_payload(make_rgba_png_with_dup_trns()))
            self.assertFalse(COMFY_GEN._is_valid_image_payload(make_dup_srgb_png()))
            self.assertFalse(COMFY_GEN._is_valid_image_payload(make_indexed_png_trns_before_plte()))
            self.assertFalse(COMFY_GEN._is_valid_image_payload(make_indexed_png_bad_hist_len()))
            # Valid 2-byte hIST for 1-entry PLTE is accepted
            valid_hist_png = (
                PNG_HEADER
                + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 3, 0, 0, 0))
                + _png_chunk(b"PLTE", b"\x10\x20\x30")
                + _png_chunk(b"hIST", b"\x00\x01")
                + _png_chunk(b"IDAT", zlib.compress(b"\x00\x00"))
                + _png_chunk(b"IEND", b"")
            )
            self.assertTrue(COMFY_GEN._is_valid_image_payload(valid_hist_png))
            # Fixed-length PNG ancillary chunk strictness (gAMA=4, sRGB=1 in 0..3, pHYs=9, tIME=7)
            ihdr1 = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0))
            idat1 = _png_chunk(b"IDAT", zlib.compress(b"\x00\x01\x02\x03"))
            iend1 = _png_chunk(b"IEND", b"")
            for bad_anc in (
                _png_chunk(b"gAMA", b"\x00\x00\x00"),
                _png_chunk(b"sRGB", b"\x09"),
                _png_chunk(b"cHRM", b"\x00" * 16),
                _png_chunk(b"pHYs", b"\x00" * 8),
                _png_chunk(b"tIME", b"\x00" * 6),
                _png_chunk(b"sBIT", b""),
                _png_chunk(b"sBIT", b"\x00\x08\x08"),
                _png_chunk(b"sBIT", b"\x09\x08\x08"),
                _png_chunk(b"bKGD", b""),
                _png_chunk(b"bKGD", struct.pack(">HHH", 256, 0, 0)),
            ):
                self.assertFalse(COMFY_GEN._is_valid_image_payload(PNG_HEADER + ihdr1 + bad_anc + idat1 + iend1))
            # Valid sBIT and bKGD on truecolor 8-bit PNG are accepted
            self.assertTrue(
                COMFY_GEN._is_valid_image_payload(
                    PNG_HEADER
                    + ihdr1
                    + _png_chunk(b"sBIT", b"\x08\x08\x08")
                    + _png_chunk(b"bKGD", struct.pack(">HHH", 255, 128, 0))
                    + idat1
                    + iend1
                )
            )
            # Indexed PNG bKGD out-of-range index vs PLTE entries is rejected
            ihdr_idx = _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 1, 8, 3, 0, 0, 0))
            plte_idx = _png_chunk(b"PLTE", b"\x10\x20\x30")
            idat_idx = _png_chunk(b"IDAT", zlib.compress(b"\x00\x00"))
            self.assertFalse(
                COMFY_GEN._is_valid_image_payload(
                    PNG_HEADER + ihdr_idx + plte_idx + _png_chunk(b"bKGD", b"\x01") + idat_idx + iend1
                )
            )
            self.assertTrue(
                COMFY_GEN._is_valid_image_payload(
                    PNG_HEADER + ihdr_idx + plte_idx + _png_chunk(b"bKGD", b"\x00") + idat_idx + iend1
                )
            )
            self.assertFalse(COMFY_GEN._is_valid_image_payload(empty_idat_png))
            self.assertFalse(COMFY_GEN._is_valid_image_payload(zlib_empty_png))
            self.assertFalse(COMFY_GEN._is_valid_image_payload(zip_bomb_png))
            # 59-byte truncated 1x89,478,485 16-bit RGBA PNG must not trigger a 768 MiB zlib.flush malloc
            trunc_huge_png = (
                PNG_HEADER
                + _png_chunk(b"IHDR", struct.pack(">IIBBBBB", 1, 89_478_485, 16, 6, 0, 0, 0))
                + _png_chunk(b"IDAT", b"\x78\x9c")
                + _png_chunk(b"IEND", b"")
            )
            self.assertEqual(len(trunc_huge_png), 59)
            tracemalloc.start()
            try:
                tracemalloc.reset_peak()
                self.assertFalse(COMFY_GEN._is_valid_image_payload(trunc_huge_png))
                _cur, peak = tracemalloc.get_traced_memory()
            finally:
                tracemalloc.stop()
            self.assertLess(peak, 8 * 1024 * 1024)
            self.assertFalse(COMFY_GEN._is_valid_image_payload(width_only_tiff))
            self.assertFalse(COMFY_GEN._is_valid_image_payload(fake_avif))

        # Simple WebP single-chunk rule, VP8X flag-to-chunk consistency, ICCP ordering, & ANMF canvas bounds
        synth_simple = make_synth_vp8_webp(2, 1)
        self.assertTrue(COMFY_GEN._is_valid_webp_riff_structure(synth_simple))
        self.assertFalse(
            COMFY_GEN._is_valid_webp_riff_structure(make_simple_webp_with_trailing_alph(synth_simple))
        )
        self.assertFalse(
            COMFY_GEN._is_valid_webp_riff_structure(make_webp_vp8x_missing_iccp(synth_simple))
        )
        self.assertFalse(
            COMFY_GEN._is_valid_webp_riff_structure(make_synth_webp_anmf_exceeds_canvas())
        )
        self.assertFalse(
            COMFY_GEN._is_valid_webp_riff_structure(make_synth_webp_iccp_after_image())
        )
        # WebP EXIF and XMP must appear strictly AFTER image data (reject before VP8/VP8L/ANMF)
        vp8_meta_payload = b"\x00\x00\x00\x9d\x01\x2a" + struct.pack("<HH", 2, 1)
        vp8_meta_chunk = b"VP8 " + struct.pack("<I", len(vp8_meta_payload)) + vp8_meta_payload
        for flag_bit, fourcc_meta in ((0x08, b"EXIF"), (0x04, b"XMP ")):
            vp8x_m = b"VP8X" + struct.pack("<I", 10) + bytes([flag_bit, 0, 0, 0, 1, 0, 0, 0, 0, 0])
            meta_chunk = fourcc_meta + struct.pack("<I", 4) + b"meta"
            bad_before = b"WEBP" + vp8x_m + meta_chunk + vp8_meta_chunk
            bad_before_riff = b"RIFF" + struct.pack("<I", len(bad_before)) + bad_before
            self.assertFalse(COMFY_GEN._is_valid_webp_riff_structure(bad_before_riff))
            good_after = b"WEBP" + vp8x_m + vp8_meta_chunk + meta_chunk
            good_after_riff = b"RIFF" + struct.pack("<I", len(good_after)) + good_after
            self.assertTrue(COMFY_GEN._is_valid_webp_riff_structure(good_after_riff))
        # WebP ANMF with reserved flag bits (0xFC) set must be rejected
        synth_vp8x = b"VP8X" + struct.pack("<I", 10) + bytes([0x02, 0, 0, 0, 7, 0, 0, 7, 0, 0])
        synth_anim = b"ANIM" + struct.pack("<I", 6) + b"\x00" * 6
        synth_sub_vp8 = b"VP8 " + struct.pack("<I", 10) + b"\x00\x00\x00\x9d\x01\x2a" + struct.pack("<HH", 8, 8)
        synth_anmf_hdr = (
            (0).to_bytes(3, "little")
            + (0).to_bytes(3, "little")
            + (8 - 1).to_bytes(3, "little")
            + (8 - 1).to_bytes(3, "little")
            + (100).to_bytes(3, "little")
            + b"\x00"
        )
        synth_anmf = b"ANMF" + struct.pack("<I", len(synth_anmf_hdr) + len(synth_sub_vp8)) + synth_anmf_hdr + synth_sub_vp8
        synth_valid_anim = (
            b"RIFF"
            + struct.pack("<I", 4 + len(synth_vp8x) + len(synth_anim) + len(synth_anmf))
            + b"WEBP"
            + synth_vp8x
            + synth_anim
            + synth_anmf
        )
        self.assertTrue(COMFY_GEN._is_valid_webp_riff_structure(synth_valid_anim))
        self.assertFalse(
            COMFY_GEN._is_valid_webp_riff_structure(make_webp_anmf_reserved_flags(synth_valid_anim))
        )
        # Pixel cap enforced in WebP RIFF header check BEFORE Pillow opens the image
        with mock.patch.object(COMFY_GEN, "MAX_IMAGE_PIXELS", 1):
            if COMFY_GEN._PILImage is not None:
                with mock.patch.object(COMFY_GEN._PILImage, "open") as mock_open:
                    self.assertFalse(COMFY_GEN._is_valid_image_payload(synth_simple))
                    mock_open.assert_not_called()
            else:
                self.assertFalse(COMFY_GEN._is_valid_webp_riff_structure(synth_simple))

        # http.client.IncompleteRead is handled cleanly as ComfyError without touching dest
        fake_opener = mock.Mock()
        fake_opener.open.side_effect = http.client.IncompleteRead(PNG_HEADER, expected=1024)
        with self.assertRaises(COMFY_GEN.ComfyError) as cm:
            COMFY_GEN.http_request(
                fake_opener,
                "http://127.0.0.1:8188/view?filename=bad.png",
                deadline=time.monotonic() + 5.0,
                base_url="http://127.0.0.1:8188",
            )
        self.assertIn("incomplete", str(cm.exception).lower())
        self.assertEqual(dest.read_bytes(), sentinel)

        # Valid complete Adam7 PNG is accepted on both stdlib and Pillow paths
        self.state.view_declared_lengths.clear()
        interlaced = make_interlaced_png()
        self.state.history_poll_count = 0
        self.state.view_files[("bad.png", "", "output")] = interlaced
        self.state.view_content_types[("bad.png", "", "output")] = "image/png"
        out_interlaced = self.tmp_path / "valid_interlaced.png"
        r_interlaced = self.run_cli(["--url", self.base_url, "-o", str(out_interlaced), "test"])
        self.assertEqual(r_interlaced.returncode, 0, r_interlaced.stderr)
        self.assertEqual(out_interlaced.read_bytes(), interlaced)

        # HTTP response hard byte limit (upfront Content-Length and mid-stream without Content-Length)
        opener = COMFY_GEN.build_opener(self.base_url)
        self.state.view_files[("big.png", "", "output")] = b"x" * 1024
        self.state.view_declared_lengths.clear()
        with self.assertRaises(COMFY_GEN.ComfyError) as cm_cl:
            COMFY_GEN.http_request(
                opener,
                f"{self.base_url}/view?filename=big.png&subfolder=&type=output",
                deadline=time.monotonic() + 5.0,
                base_url=self.base_url,
                max_bytes=512,
            )
        self.assertIn("maximum size limit", str(cm_cl.exception).lower())

        self.state.view_declared_lengths[("big.png", "", "output")] = None
        with self.assertRaises(COMFY_GEN.ComfyError) as cm_stream:
            COMFY_GEN.http_request(
                opener,
                f"{self.base_url}/view?filename=big.png&subfolder=&type=output",
                deadline=time.monotonic() + 5.0,
                base_url=self.base_url,
                max_bytes=512,
            )
        self.assertIn("maximum size limit", str(cm_stream.exception).lower())
        self.state.view_declared_lengths.clear()

        # When Pillow is available (Nix-packaged comfy-gen), static & animated WebP decode cleanly,
        # truncated animated WebP and unsupported GIF/JPEG/TIFF are rejected without clobbering
        # sentinel, and single/cumulative pixel caps are enforced.
        if COMFY_GEN._PILImage is not None:
            static_webp = make_pillow_image("WEBP")
            self.state.history_poll_count = 0
            self.state.view_files[("bad.png", "", "output")] = static_webp
            self.state.view_content_types[("bad.png", "", "output")] = "image/webp"
            out_webp = self.tmp_path / "valid_static.webp"
            res_webp = self.run_cli(["--url", self.base_url, "-o", str(out_webp), "test"])
            self.assertEqual(res_webp.returncode, 0, res_webp.stderr)
            self.assertEqual(out_webp.read_bytes(), static_webp)

            full_webp2 = make_pillow_multiframe_image("WEBP")
            self.state.history_poll_count = 0
            self.state.view_files[("bad.png", "", "output")] = full_webp2
            self.state.view_content_types[("bad.png", "", "output")] = "image/webp"
            out_webp2 = self.tmp_path / "valid_anim.webp"
            r_ok_webp2 = self.run_cli(["--url", self.base_url, "-o", str(out_webp2), "test"])
            self.assertEqual(r_ok_webp2.returncode, 0, r_ok_webp2.stderr)
            self.assertEqual(out_webp2.read_bytes(), full_webp2)

            full_gif2 = make_pillow_multiframe_image("GIF")
            full_tiff2 = make_pillow_multiframe_image("TIFF")
            dup_vp8_webp = make_duplicate_vp8_webp(static_webp)
            trailing_alph_webp = make_simple_webp_with_trailing_alph(static_webp)
            vp8x_missing_iccp = make_webp_vp8x_missing_iccp(static_webp)
            anmf_oob_webp = make_webp_anmf_exceeds_canvas(full_webp2)
            anmf_bad_flags_webp = make_webp_anmf_reserved_flags(full_webp2)
            for bad_bytes, ctype, label in [
                (dup_vp8_webp, "image/webp", "still WebP with duplicate VP8/VP8L chunk"),
                (trailing_alph_webp, "image/webp", "simple WebP with trailing 2-byte ALPH chunk"),
                (vp8x_missing_iccp, "image/webp", "WebP with VP8X ICC flag set but no ICCP chunk"),
                (anmf_oob_webp, "image/webp", "WebP with ANMF width 136 exceeding 8px canvas"),
                (anmf_bad_flags_webp, "image/webp", "WebP with ANMF reserved flag bits set"),
                (full_webp2[:-5], "image/webp", "truncated 2-frame WebP"),
                (full_webp2[:-1], "image/webp", "1-byte truncated 2-frame WebP"),
                (full_gif2, "image/gif", "unsupported GIF format"),
                (full_gif2[:-3] + b";", "image/gif", "truncated-subblock GIF"),
                (make_pillow_image("GIF"), "image/gif", "unsupported single-frame GIF"),
                (full_tiff2[:-10], "image/tiff", "truncated 2-frame TIFF"),
                (make_pillow_image("TIFF"), "image/tiff", "unsupported TIFF format"),
                (make_pillow_image("JPEG"), "image/jpeg", "unsupported JPEG format"),
            ]:
                self.state.history_poll_count = 0
                self.state.view_files[("bad.png", "", "output")] = bad_bytes
                self.state.view_content_types[("bad.png", "", "output")] = ctype
                r_rej = self.run_cli(["--url", self.base_url, "-o", str(dest), "test"])
                self.assertNotEqual(r_rej.returncode, 0, f"expected rejection for {label}")
                self.assertIn("valid image", r_rej.stderr.lower())
                self.assertEqual(dest.read_bytes(), sentinel)
                self.assertEqual(list(dest.parent.iterdir()), [dest])

            # Single-frame pixel cap (before Pillow opens) and cumulative multi-frame / frame count cap
            buf_2x1 = io.BytesIO()
            COMFY_GEN._PILImage.new("RGB", (2, 1), (1, 2, 3)).save(buf_2x1, format="WEBP")
            webp_2x1 = buf_2x1.getvalue()
            with (
                mock.patch.object(COMFY_GEN, "MAX_IMAGE_PIXELS", 1),
                mock.patch.object(COMFY_GEN._PILImage, "open") as mock_pil_open,
            ):
                self.assertFalse(COMFY_GEN._is_valid_image_payload(webp_2x1))
                mock_pil_open.assert_not_called()
            with (
                mock.patch.object(COMFY_GEN, "MAX_IMAGE_FRAMES", 1),
                mock.patch.object(COMFY_GEN._PILImage, "open") as mock_pil_open2,
            ):
                self.assertFalse(COMFY_GEN._is_valid_image_payload(full_webp2))
                mock_pil_open2.assert_not_called()

            buf_16 = io.BytesIO()
            COMFY_GEN._PILImage.new("RGB", (16, 16), (1, 2, 3)).save(buf_16, format="PNG")
            png_16x16 = buf_16.getvalue()
            buf_8 = io.BytesIO()
            COMFY_GEN._PILImage.new("RGB", (8, 8), (1, 2, 3)).save(buf_8, format="WEBP")
            webp_8x8 = buf_8.getvalue()
            with mock.patch.object(COMFY_GEN, "MAX_IMAGE_PIXELS", 100):
                # 16x16 = 256 > 100 -> rejected
                self.assertFalse(COMFY_GEN._decode_with_pillow(png_16x16))
                # 2-frame 8x8 WebP = 64 + 64 = 128 > 100 cumulative -> rejected
                self.assertFalse(COMFY_GEN._decode_with_pillow(full_webp2))
                # 1-frame 8x8 WebP = 64 <= 100 -> accepted
                self.assertTrue(COMFY_GEN._decode_with_pillow(webp_8x8))

    def test_path_traversal_and_symlink_escape_rejected(self) -> None:
        bad_pairs = [
            ("../secret.png", ""),
            ("sub/file.png", ""),
            ("/etc/passwd", ""),
            ("ok\n.png", ""),
            ("ok\r.png", ""),
            ("ok.png", "../../etc"),
            ("ok.png", "/etc"),
            ("ok.png", "a/../b"),
            ("ok.png", r"a\b"),
            ("ok.png", "sub\x1b[31m"),
        ]
        for filename, subfolder in bad_pairs:
            pid = "pid-traversal"
            self.state.history_poll_count = 0
            self.state.prompt_response = {"prompt_id": pid, "number": 1, "node_errors": {}}
            self.state.history_sequence = [
                {
                    pid: {
                        "outputs": {
                            "9": {"images": [{"filename": filename, "subfolder": subfolder, "type": "output"}]}
                        },
                        "status": {"status_str": "success", "completed": True, "messages": []},
                    }
                }
            ]
            res = self.run_cli(["--url", self.base_url, "test"])
            self.assertNotEqual(res.returncode, 0, f"expected failure for {(filename, subfolder)}")
            self.assertIn("unsafe", res.stderr.lower())

        # Symlink inside output_dir pointing outside must be rejected
        outside = self.tmp_path / "outside"
        outside.mkdir()
        victim = outside / "leak.png"
        victim.write_bytes(b"KEEP-ME")
        symlink_sub = self.output_dir / "escape"
        symlink_sub.symlink_to(outside)

        with self.assertRaises(COMFY_GEN.ComfyError):
            COMFY_GEN.resolve_safe_path(self.output_dir, "escape", "leak.png")

        # Symlinked local output root directory itself must be refused cleanly
        symlink_root = self.tmp_path / "symlink-output-root"
        symlink_root.symlink_to(outside)
        with self.assertRaises(COMFY_GEN.ComfyError) as cm_root:
            COMFY_GEN.resolve_safe_path(symlink_root, "", "leak.png")
        self.assertIn("refusing", str(cm_root.exception).lower())

        # Symlinked ancestor directory above local output root must also be refused cleanly
        real_child = outside / "nested-output"
        real_child.mkdir()
        (real_child / "pic.png").write_bytes(b"KEEP")
        with self.assertRaises(COMFY_GEN.ComfyError) as cm_anc:
            COMFY_GEN.resolve_safe_path(symlink_root / "nested-output", "", "pic.png")
        self.assertIn("refusing", str(cm_anc.exception).lower())

        # Overly long filename (ENAMETOOLONG OSError) must raise ComfyError cleanly, not uncaught OSError
        with self.assertRaises(COMFY_GEN.ComfyError) as cm_long:
            COMFY_GEN.resolve_safe_path(self.output_dir, "", "a" * 300 + ".png")
        self.assertIn("inspect output path", str(cm_long.exception).lower())

        # Lone Unicode surrogates in filename, subfolder, and prompt_id must raise ComfyError cleanly
        with self.assertRaises(COMFY_GEN.ComfyError):
            COMFY_GEN.validate_output_components("bad\ud800.png", "")
        with self.assertRaises(COMFY_GEN.ComfyError):
            COMFY_GEN.validate_output_components("ok.png", "sub\ud800dir")
        with self.assertRaises(COMFY_GEN.ComfyError):
            COMFY_GEN.build_view_url(
                self.base_url, {"filename": "bad\ud800.png", "subfolder": "", "type": "output"}
            )
        fake_surr_opener = mock.Mock()
        with mock.patch.object(
            COMFY_GEN,
            "http_request",
            return_value=(b'{"prompt_id": "pid\\ud800bad", "node_errors": {}}', {}),
        ):
            with self.assertRaises(COMFY_GEN.ComfyError) as cm_surr:
                COMFY_GEN.submit_prompt(
                    fake_surr_opener, self.base_url, {"prompt": {}}, time.monotonic() + 5.0
                )
        self.assertIn("prompt_id", str(cm_surr.exception).lower())

        # Symlink inside -o <dir> target must also be refused without touching outside file
        pid = "pid-dir-symlink"
        self.state.history_poll_count = 0
        self.state.prompt_response = {"prompt_id": pid, "number": 1, "node_errors": {}}
        self.state.history_sequence = [
            {
                pid: {
                    "outputs": {
                        "9": {"images": [{"filename": "leak.png", "subfolder": "", "type": "output"}]}
                    },
                    "status": {"status_str": "success", "completed": True, "messages": []},
                }
            }
        ]
        self.state.view_files[("leak.png", "", "output")] = make_png(b"OVERWRITE-ATTEMPT")
        sym_dir = self.tmp_path / "sym-target-dir"
        sym_dir.mkdir()
        (sym_dir / "leak.png").symlink_to(victim)

        res_sym = self.run_cli(["--url", self.base_url, "-o", str(sym_dir), "test"])
        self.assertNotEqual(res_sym.returncode, 0)
        self.assertIn("refusing", res_sym.stderr.lower())
        self.assertEqual(victim.read_bytes(), b"KEEP-ME")

        # Symlinked target directory itself (-o <symlink-to-dir>) must also be refused
        self.state.history_poll_count = 0
        sym_parent = self.tmp_path / "symlink-dir"
        sym_parent.symlink_to(outside)
        res_sym_dir = self.run_cli(["--url", self.base_url, "-o", str(sym_parent), "test"])
        self.assertNotEqual(res_sym_dir.returncode, 0)
        self.assertIn("refusing", res_sym_dir.stderr.lower())
        self.assertEqual(victim.read_bytes(), b"KEEP-ME")

        # Ancestor symlink in -o path (-o <symlink-ancestor>/sub/out.png) must be refused cleanly
        self.state.history_poll_count = 0
        res_anc = self.run_cli(["--url", self.base_url, "-o", str(sym_parent / "sub" / "out.png"), "test"])
        self.assertNotEqual(res_anc.returncode, 0)
        self.assertIn("refusing", res_anc.stderr.lower())
        self.assertFalse((outside / "sub").exists())

        # Uncreatable output directory (file blocks parent mkdir) fails cleanly without traceback
        self.state.history_poll_count = 0
        blocker = self.tmp_path / "not-a-dir"
        blocker.write_bytes(b"file")
        res_mkdir = self.run_cli(["--url", self.base_url, "-o", f"{blocker}/sub/", "test"])
        self.assertNotEqual(res_mkdir.returncode, 0)
        self.assertIn("output directory", res_mkdir.stderr.lower())
        self.assertNotIn("traceback", res_mkdir.stderr.lower())

        # Unknown ~user in -o path must fail cleanly without RuntimeError traceback
        self.state.history_poll_count = 0
        res_tilde = self.run_cli(["--url", self.base_url, "-o", "~nonexistentuser_comfy_gen_xyz/out.png", "test"])
        self.assertEqual(res_tilde.returncode, 2)
        self.assertIn("expand", res_tilde.stderr.lower())
        self.assertNotIn("traceback", res_tilde.stderr.lower())

    def test_url_rejects_credentials_query_and_fragment(self) -> None:
        r_cred = self.run_cli(["--dry-run", "--url", "http://alice:supersecret@127.0.0.1:8188", "hi"])
        self.assertEqual(r_cred.returncode, 2)
        self.assertIn("credentials", r_cred.stderr.lower())
        self.assertNotIn("supersecret", r_cred.stderr)

        r_env_cred = self.run_cli(
            ["--dry-run", "hi"],
            env_extra={"COMFYUI_URL": "http://bob:topsecret@127.0.0.1:8188"},
        )
        self.assertEqual(r_env_cred.returncode, 2)
        self.assertIn("credentials", r_env_cred.stderr.lower())
        self.assertNotIn("topsecret", r_env_cred.stderr)

        # Malformed port with fullwidth colon + userinfo must NEVER disclose credentials in stderr
        r_fullwidth = self.run_cli(
            ["--dry-run", "--url", "http://alice:supersecret@host\uff1a8188", "hi"],
        )
        self.assertEqual(r_fullwidth.returncode, 2)
        self.assertIn("invalid comfyui url", r_fullwidth.stderr.lower())
        self.assertNotIn("supersecret", r_fullwidth.stderr)
        self.assertNotIn("alice", r_fullwidth.stderr)
        self.assertNotIn("traceback", r_fullwidth.stderr.lower())

        r_query = self.run_cli(["--dry-run", "--url", "http://127.0.0.1:8188?token=abc", "hi"])
        self.assertEqual(r_query.returncode, 2)
        self.assertIn("query", r_query.stderr.lower())

        r_frag = self.run_cli(["--dry-run", "--url", "http://127.0.0.1:8188#section", "hi"])
        self.assertEqual(r_frag.returncode, 2)
        self.assertIn("fragment", r_frag.stderr.lower())

        r_ipv6 = self.run_cli(["--dry-run", "--url", "http://[::1", "hi"])
        self.assertEqual(r_ipv6.returncode, 2)
        self.assertIn("invalid comfyui url", r_ipv6.stderr.lower())
        self.assertNotIn("traceback", r_ipv6.stderr.lower())

        r_env_ipv6 = self.run_cli(["--dry-run", "hi"], env_extra={"COMFYUI_URL": "http://[::1"})
        self.assertEqual(r_env_ipv6.returncode, 2)
        self.assertIn("invalid comfyui url", r_env_ipv6.stderr.lower())
        self.assertNotIn("traceback", r_env_ipv6.stderr.lower())

        # Percent-encoded userinfo, control chars, and whitespace must be rejected without leaking secrets
        r_pct = self.run_cli(["--dry-run", "--url", "http://alice%3Asupersecret%40127.0.0.1:8188", "hi"])
        self.assertEqual(r_pct.returncode, 2)
        self.assertIn("percent-encoding", r_pct.stderr.lower())
        self.assertNotIn("supersecret", r_pct.stderr)

        r_ctrl = self.run_cli(["--dry-run", "--url", "http://127.0.0.1:8188\r\nX-Inject: 1", "hi"])
        self.assertEqual(r_ctrl.returncode, 2)
        self.assertIn("control characters", r_ctrl.stderr.lower())

        r_ws = self.run_cli(["--dry-run", "--url", "http://127.0.0.1:8188/bad path", "hi"])
        self.assertEqual(r_ws.returncode, 2)
        self.assertIn("whitespace", r_ws.stderr.lower())

        # Non-ASCII URL path must fail cleanly with exit 2 (no UnicodeEncodeError traceback)
        r_non_ascii = self.run_cli(["--url", "http://127.0.0.1:8188/caf\u00e9", "hi"])
        self.assertEqual(r_non_ascii.returncode, 2)
        self.assertIn("non-ascii", r_non_ascii.stderr.lower())
        self.assertNotIn("traceback", r_non_ascii.stderr.lower())

        # Malformed hostname labels (empty label, leading/trailing dot or hyphen) fail cleanly with exit 2
        for bad_host_url in (
            "http://bad..host:8188",
            "http://.bad.host:8188",
            "http://bad.host.:8188",
            "http://-bad.host:8188",
            "http://bad-.host:8188",
        ):
            r_host = self.run_cli(["--url", bad_host_url, "hi"])
            self.assertEqual(r_host.returncode, 2, f"expected exit 2 for {bad_host_url}")
            self.assertIn("malformed hostname", r_host.stderr.lower())
            self.assertNotIn("traceback", r_host.stderr.lower())

        # argparse errors must never echo raw unrecognized arguments or invalid flag values
        # (including ESC sequences, URL creds, IPv6/semicolon URLs, and Bearer\tSECRET).
        r_arg_err = self.run_cli(
            [
                "--unknown-flag=\x1b[31mhttp://u:supersecret@h/p?token=querysecret#frag",
                "http://[::1]/?token=IPV6_SECRET",
                "http://u:p;SEMI_SECRET@host/",
                "Basic c2VjcmV0",
                "Bearer\tTAB_SECRET",
                "hi",
            ]
        )
        self.assertEqual(r_arg_err.returncode, 2)
        self.assertIn("unrecognized arguments", r_arg_err.stderr)
        for leak in ("\x1b", "supersecret", "querysecret", "IPV6_SECRET", "SEMI_SECRET", "c2VjcmV0", "TAB_SECRET"):
            self.assertNotIn(leak, r_arg_err.stderr)

        for flag_args in (
            ["--steps", "Bearer\tSTEP_SECRET", "hi"],
            ["--model", "Bearer\tMODEL_SECRET", "hi"],
        ):
            r_flag = self.run_cli(flag_args)
            self.assertEqual(r_flag.returncode, 2)
            self.assertNotIn("STEP_SECRET", r_flag.stderr)
            self.assertNotIn("MODEL_SECRET", r_flag.stderr)

        # Queued stderr must never echo a private base URL path
        self.state.prompt_response = {"prompt_id": "pid-priv-path", "number": 1, "node_errors": {}}
        r_priv = self.run_cli(
            ["--url", f"{self.base_url}/private-secret-path", "--no-wait", "hi"]
        )
        self.assertEqual(r_priv.returncode, 0, r_priv.stderr)
        self.assertEqual(r_priv.stdout.strip(), "pid-priv-path")
        self.assertNotIn("private-secret-path", r_priv.stderr)

        # Repr-escaped whitespace after Bearer/Basic (e.g. Bearer\tSECRET) must be redacted in diagnostics
        redacted_repr = COMFY_GEN._sanitize_diag_str(r"bad token: Bearer\tREPR_SECRET Basic\nREPR_BASIC")
        self.assertNotIn("REPR_SECRET", redacted_repr)
        self.assertNotIn("REPR_BASIC", redacted_repr)
        self.assertIn("<redacted-auth>", redacted_repr)

        # Log sanitizer must strip credentials/query/fragment even if given an unvalidated URL
        self.assertEqual(
            COMFY_GEN._sanitize_url_for_log("http://alice:secret@127.0.0.1:8188/prompt?tok=1#f"),
            "http://127.0.0.1:8188/prompt",
        )
        self.assertEqual(
            COMFY_GEN._sanitize_url_for_log("http://alice:secret@host\uff1a8188"),
            "<invalid-url>",
        )

    def test_failed_and_interrupted_atomic_write_cleans_up_temp_files(self) -> None:
        dest = self.tmp_path / "atomic" / "out.png"
        dest.parent.mkdir(parents=True)
        dest.write_bytes(b"ORIGINAL")

        # Exercise the real production single-file replacement helper (_replace_in_dir)
        dir_fd = COMFY_GEN._mkdir_and_open_dir_fd(dest.parent)
        try:
            with mock.patch.object(COMFY_GEN.os, "replace", side_effect=KeyboardInterrupt):
                with self.assertRaises(KeyboardInterrupt):
                    COMFY_GEN._replace_in_dir(dir_fd, dest.parent, dest.name, make_png(b"NEW"))
            self.assertEqual(dest.read_bytes(), b"ORIGINAL")
            self.assertEqual(list(dest.parent.iterdir()), [dest])

            with mock.patch.object(COMFY_GEN.os, "replace", side_effect=OSError("disk full")):
                with self.assertRaises(OSError):
                    COMFY_GEN._replace_in_dir(dir_fd, dest.parent, dest.name, make_png(b"NEW"))
            self.assertEqual(dest.read_bytes(), b"ORIGINAL")
            self.assertEqual(list(dest.parent.iterdir()), [dest])
        finally:
            os.close(dir_fd)

        # Atomic no-clobber link cleans up temp files on KeyboardInterrupt and handles concurrent FileExistsError
        pub_dir = self.tmp_path / "pub-atomic"
        pub_dir.mkdir()
        pub_fd = COMFY_GEN._mkdir_and_open_dir_fd(pub_dir)
        try:
            with mock.patch.object(COMFY_GEN.os, "link", side_effect=KeyboardInterrupt):
                with self.assertRaises(KeyboardInterrupt):
                    COMFY_GEN._publish_no_clobber_in_dir(pub_fd, pub_dir, "a.png", make_png(b"X"))
            self.assertEqual(list(pub_dir.iterdir()), [])

            # Simulate concurrent creation racing on first os.link("a.png")
            real_link = os.link
            calls = {"n": 0}

            def racing_link(src: str, dst: str, **kwargs: Any) -> None:
                calls["n"] += 1
                if calls["n"] == 1:
                    (pub_dir / dst).write_bytes(b"CONCURRENT-WINNER")
                    raise FileExistsError(dst)
                real_link(src, dst, **kwargs)

            with mock.patch.object(COMFY_GEN.os, "link", side_effect=racing_link):
                published = COMFY_GEN._publish_no_clobber_in_dir(pub_fd, pub_dir, "a.png", make_png(b"OUR-IMG"))
            self.assertEqual(published.name, "a_2.png")
            self.assertEqual((pub_dir / "a.png").read_bytes(), b"CONCURRENT-WINNER")
            self.assertEqual((pub_dir / "a_2.png").read_bytes(), make_png(b"OUR-IMG"))
            self.assertEqual(sorted(p.name for p in pub_dir.iterdir()), ["a.png", "a_2.png"])
        finally:
            os.close(pub_fd)

    def test_non_local_url_prints_view_url(self) -> None:
        buf = io.StringIO()
        with contextlib.redirect_stderr(buf):
            urls = COMFY_GEN.resolve_outputs_without_download(
                "http://remote-gpu.internal:8188",
                [{"filename": "pic_00001_.png", "subfolder": "run1", "type": "output"}],
                self.output_dir,
            )
        self.assertEqual(
            urls,
            ["http://remote-gpu.internal:8188/view?filename=pic_00001_.png&subfolder=run1&type=output"],
        )
        self.assertIn("remote server", buf.getvalue())

    def test_http_200_partial_submission_and_interrupted_history(self) -> None:
        # ComfyUI v0.49.0: HTTP 200 with prompt_id AND node_errors means the valid
        # subgraph WAS queued — preserve prompt_id, warn on stderr, and finish cleanly.
        pid_partial = "pid-partial-ok"
        partial_file = self.output_dir / "partial_00001_.png"
        partial_file.write_bytes(PNG_HEADER + b"PARTIAL-OK")
        self.state.prompt_status = 200
        self.state.prompt_response = {
            "prompt_id": pid_partial,
            "number": 1,
            "node_errors": {
                "2": {
                    "class_type": "CLIPLoader",
                    "errors": [{"message": "Missing file", "details": "unused.safetensors"}],
                }
            },
        }
        self.state.history_sequence = [
            {
                pid_partial: {
                    "outputs": {
                        "9": {"images": [{"filename": "partial_00001_.png", "subfolder": "", "type": "output"}]}
                    },
                    "status": {"status_str": "success", "completed": True, "messages": []},
                }
            }
        ]

        r_nowait = self.run_cli(["--url", self.base_url, "--no-wait", "test"])
        self.assertEqual(r_nowait.returncode, 0, r_nowait.stderr)
        self.assertEqual(r_nowait.stdout.strip(), pid_partial)
        self.assertIn("warning", r_nowait.stderr.lower())
        self.assertIn("CLIPLoader", r_nowait.stderr)
        self.assertIn("Missing file", r_nowait.stderr)

        r_wait = self.run_cli(["--url", self.base_url, "test"])
        self.assertEqual(r_wait.returncode, 0, r_wait.stderr)
        self.assertEqual(r_wait.stdout.strip(), str(partial_file.resolve()))
        self.assertIn("warning", r_wait.stderr.lower())

        # prompt_id containing control characters / newlines must be rejected
        self.state.prompt_response = {"prompt_id": "pid-bad\nINJECTED", "number": 1, "node_errors": {}}
        r_bad_pid = self.run_cli(["--url", self.base_url, "--no-wait", "test"])
        self.assertNotEqual(r_bad_pid.returncode, 0)
        self.assertIn("prompt_id", r_bad_pid.stderr.lower())
        self.assertNotIn("INJECTED", r_bad_pid.stderr)

        # HTTP 200 with node_errors and NO prompt_id must fail immediately without leaking non-allowlisted fields
        self.state.prompt_response = {
            "secret_blob": "SENTINEL_PROMPT_SECRET",
            "node_errors": {
                "2": {
                    "class_type": "CLIPLoader",
                    "errors": [
                        {
                            "type": "missing_file",
                            "message": "Missing file",
                            "details": "SENTINEL_DETAILS_SECRET",
                            "extra_info": {"received_value": "SENTINEL_EXTRA_INFO_SECRET"},
                        }
                    ],
                }
            },
        }
        r_missing_pid = self.run_cli(["--url", self.base_url, "test"])
        self.assertNotEqual(r_missing_pid.returncode, 0)
        self.assertIn("CLIPLoader", r_missing_pid.stderr)
        self.assertIn("Missing file", r_missing_pid.stderr)
        self.assertNotIn("SENTINEL_PROMPT_SECRET", r_missing_pid.stderr)
        self.assertNotIn("SENTINEL_DETAILS_SECRET", r_missing_pid.stderr)
        self.assertNotIn("SENTINEL_EXTRA_INFO_SECRET", r_missing_pid.stderr)

        pid = "pid-interrupted"
        self.state.history_poll_count = 0
        self.state.history_requests.clear()
        self.state.prompt_response = {"prompt_id": pid, "number": 1, "node_errors": {}}
        self.state.history_sequence = [
            {
                pid: {
                    "outputs": {},
                    "status": {
                        "status_str": "error",
                        "completed": False,
                        "messages": [["execution_interrupted", {"prompt_id": pid}]],
                    },
                }
            }
        ]
        r2 = self.run_cli(["--url", self.base_url, "--timeout", "30", "test"])
        self.assertNotEqual(r2.returncode, 0)
        self.assertIn("interrupted", r2.stderr.lower())
        self.assertEqual(len(self.state.history_requests), 1)

    def test_connection_error_surfaces_service_hint(self) -> None:
        closed_url = f"http://127.0.0.1:{get_closed_port()}"
        res = self.run_cli(["--url", closed_url, "hello"])
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("could not connect", res.stderr.lower())
        self.assertIn("systemctl --user status comfyui.service", res.stderr)

    def test_http_400_and_node_errors_on_prompt(self) -> None:
        self.state.prompt_status = 400
        self.state.prompt_response = {
            "error": {
                "type": "prompt_outputs_failed_validation",
                "message": "Prompt outputs failed validation",
                "details": "SENTINEL_ERR_DETAILS",
                "extra_info": {"token": "SENTINEL_ERR_EXTRA"},
            },
            "node_errors": {
                "1": {
                    "class_type": "UNETLoader",
                    "errors": [
                        {
                            "type": "value_not_in_list",
                            "message": "Value not in list",
                            "details": "SENTINEL_NODE_DETAILS",
                            "extra_info": {"received_value": "SENTINEL_NODE_EXTRA"},
                        }
                    ],
                }
            },
        }
        res = self.run_cli(["--url", self.base_url, "test"])
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("HTTP 400", res.stderr)
        self.assertIn("UNETLoader", res.stderr)
        self.assertIn("Value not in list", res.stderr)
        self.assertNotIn("SENTINEL_ERR_DETAILS", res.stderr)
        self.assertNotIn("SENTINEL_ERR_EXTRA", res.stderr)
        self.assertNotIn("SENTINEL_NODE_DETAILS", res.stderr)
        self.assertNotIn("SENTINEL_NODE_EXTRA", res.stderr)

        # Raw non-JSON HTTP 400 and HTTP 500 error bodies and untrusted HTTP reason phrases
        # must NEVER be echoed to stderr, and C0/C1 control characters must be stripped everywhere.
        for status_code, expected_phrase in ((400, "Bad Request"), (500, "Internal Server Error")):
            self.state.prompt_status = status_code
            self.state.prompt_reason = "SENTINEL_UNTRUSTED_REASON"
            self.state.prompt_raw_body = b"<html>Internal secret: SENTINEL_RAW_HTTP_BODY</html>"
            r_raw = self.run_cli(["--url", self.base_url, "test"])
            self.assertNotEqual(r_raw.returncode, 0)
            self.assertIn(f"HTTP {status_code} {expected_phrase}", r_raw.stderr)
            self.assertNotIn("SENTINEL_RAW_HTTP_BODY", r_raw.stderr)
            self.assertNotIn("SENTINEL_UNTRUSTED_REASON", r_raw.stderr)
        self.state.prompt_raw_body = None
        self.state.prompt_reason = None

        # C0/C1 ESC & CSI sequences in --unet or API error messages must be stripped from stderr
        r_ctrl_unet = self.run_cli(["--dry-run", "--unet", "bad\x1b[31m\x9b31m.safetensors", "hi"])
        self.assertEqual(r_ctrl_unet.returncode, 0)
        self.assertNotIn("\x1b", r_ctrl_unet.stderr)
        self.assertNotIn("\x9b", r_ctrl_unet.stderr)

        self.state.prompt_status = 400
        self.state.prompt_response = {
            "error": {
                "type": "err\x1b[2J",
                "message": (
                    "boom\x9b31m via http://alice:supersecret@host:8188/p?token=querysecret#f "
                    "http://[::1]/?token=IPV6_SECRET http://u:p;SEMI_SECRET@host/ "
                    "http://user:\x1b[31mANSI_URL_SECRET@host/ "
                    "http://user:\x1b]0;title\x07OSC_URL_SECRET@host/ "
                    "Bearer tok\x1b[31mANSI_BEARER_SECRET Basic \x1b[31mANSI_BASIC_SECRET "
                    "Bearer\x1b[38:5:1m COLON_CSI_SECRET "
                    "Bearer SECRET_BEARER_XYZ Basic c2VjcmV0"
                ),
            },
        }
        r_ctrl_err = self.run_cli(["--url", self.base_url, "test"])
        self.assertNotEqual(r_ctrl_err.returncode, 0)
        self.assertNotIn("\x1b", r_ctrl_err.stderr)
        self.assertNotIn("\x9b", r_ctrl_err.stderr)
        for leak in (
            "supersecret",
            "querysecret",
            "IPV6_SECRET",
            "SEMI_SECRET",
            "ANSI_URL_SECRET",
            "OSC_URL_SECRET",
            "ANSI_BEARER_SECRET",
            "ANSI_BASIC_SECRET",
            "COLON_CSI_SECRET",
            "38:5:1",
            "SECRET_BEARER_XYZ",
            "c2VjcmV0",
        ):
            self.assertNotIn(leak, r_ctrl_err.stderr)
        self.assertIn("<redacted-url>", r_ctrl_err.stderr)
        self.assertIn("<redacted-auth>", r_ctrl_err.stderr)

        # 40,000-char partial node error with secrets both within first 200 chars and at end
        # must redact in linear time (<1ms in-process, fast CLI) without leaking either secret.
        huge_msg = (
            ("a" * 60)
            + " http://[::1]/?token=EARLY_SECRET http://u:p;SEMI_EARLY@host/ Basic EARLY_BASIC "
            + ("b" * 40000)
            + " http://host/p?token=LATE_SECRET Basic c2VjcmV0"
        )
        t_red = time.monotonic()
        sanitized_huge = COMFY_GEN._sanitize_diag_str(huge_msg)
        self.assertLess(time.monotonic() - t_red, 0.05)
        for leak in ("EARLY_SECRET", "SEMI_EARLY", "EARLY_BASIC", "LATE_SECRET", "c2VjcmV0"):
            self.assertNotIn(leak, sanitized_huge)
        self.assertIn("<redacted-url>", sanitized_huge)
        self.assertIn("<redacted-auth>", sanitized_huge)

        self.state.prompt_status = 200
        self.state.prompt_response = {
            "prompt_id": "pid-huge-partial",
            "number": 1,
            "node_errors": {
                "1": {
                    "class_type": "UNETLoader",
                    "errors": [{"type": "huge", "message": huge_msg}],
                }
            },
        }
        t_cli = time.monotonic()
        r_huge = self.run_cli(["--url", self.base_url, "--timeout", "1.0", "--no-wait", "test"])
        self.assertEqual(r_huge.returncode, 0, r_huge.stderr)
        self.assertLess(time.monotonic() - t_cli, 0.8)
        self.assertEqual(r_huge.stdout.strip(), "pid-huge-partial")
        for leak in ("EARLY_SECRET", "SEMI_EARLY", "EARLY_BASIC", "LATE_SECRET", "c2VjcmV0"):
            self.assertNotIn(leak, r_huge.stderr)

        # Huge-digit integer JSON (ValueError) and deeply nested JSON (RecursionError)
        # in /prompt 200, /prompt 400, and --workflow must fail cleanly without traceback.
        big_int_json = (b'{"a": ' + b"9" * 5000 + b"}")
        deep_json = (b"[" * 100000 + b"]" * 100000)
        for bad_json_body in (big_int_json, deep_json):
            self.state.prompt_status = 200
            self.state.prompt_raw_body = bad_json_body
            r_rec200 = self.run_cli(["--url", self.base_url, "test"])
            self.assertNotEqual(r_rec200.returncode, 0)
            self.assertIn("invalid json", r_rec200.stderr.lower())
            self.assertNotIn("traceback", r_rec200.stderr.lower())

        self.state.prompt_status = 400
        self.state.prompt_raw_body = big_int_json
        r_rec400 = self.run_cli(["--url", self.base_url, "test"])
        self.assertNotEqual(r_rec400.returncode, 0)
        self.assertIn("HTTP 400", r_rec400.stderr)
        self.assertNotIn("traceback", r_rec400.stderr.lower())
        self.state.prompt_raw_body = None

        deep_wf = self.tmp_path / "deep.json"
        deep_wf.write_bytes(deep_json)
        r_rec_wf = self.run_cli(["--dry-run", "--workflow", str(deep_wf)])
        self.assertEqual(r_rec_wf.returncode, 2)
        self.assertIn("invalid json", r_rec_wf.stderr.lower())
        self.assertNotIn("traceback", r_rec_wf.stderr.lower())

    def test_execution_error_in_history_fails_immediately(self) -> None:
        pid = "pid-exec-err"
        self.state.prompt_response = {"prompt_id": pid, "number": 1, "node_errors": {}}
        self.state.history_sequence = [
            {
                pid: {
                    "outputs": {},
                    "status": {
                        "status_str": "error",
                        "completed": False,
                        "messages": [
                            ["execution_start", {"prompt_id": pid}],
                            [
                                "execution_error",
                                {
                                    "prompt_id": pid,
                                    "node_id": "7",
                                    "node_type": "KSampler",
                                    "exception_type": "RuntimeError",
                                    "exception_message": "HIP out of memory\n",
                                },
                            ],
                        ],
                    },
                }
            }
        ]
        res = self.run_cli(["--url", self.base_url, "--timeout", "30", "boom"])
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("KSampler", res.stderr)
        self.assertIn("HIP out of memory", res.stderr)
        self.assertEqual(len(self.state.history_requests), 1)

        # Empty exception_message must NEVER leak current_inputs or non-allowlisted fields
        pid_secret = "pid-exec-secret"
        self.state.history_poll_count = 0
        self.state.prompt_response = {"prompt_id": pid_secret, "number": 1, "node_errors": {}}
        self.state.history_sequence = [
            {
                pid_secret: {
                    "outputs": {},
                    "status": {
                        "status_str": "error",
                        "completed": False,
                        "messages": [
                            [
                                "execution_error",
                                {
                                    "prompt_id": pid_secret,
                                    "node_id": "12",
                                    "node_type": "CustomApiNode",
                                    "exception_type": "RuntimeError",
                                    "exception_message": "",
                                    "current_inputs": {"api_key": "SENTINEL_SECRET_TOKEN_999"},
                                },
                            ],
                        ],
                    },
                }
            }
        ]
        res_secret = self.run_cli(["--url", self.base_url, "--timeout", "30", "boom2"])
        self.assertNotEqual(res_secret.returncode, 0)
        self.assertIn("CustomApiNode", res_secret.stderr)
        self.assertNotIn("SENTINEL_SECRET_TOKEN_999", res_secret.stderr)
        self.assertNotIn("current_inputs", res_secret.stderr)

        # All allowlisted fields empty -> generic fallback without leaking arbitrary dict contents
        self.assertEqual(
            COMFY_GEN.extract_execution_error(
                {
                    "status_str": "error",
                    "messages": [
                        ["execution_error", {"current_inputs": {"secret": "SENTINEL_SECRET_TOKEN_999"}}],
                    ],
                }
            ),
            "ComfyUI execution_error",
        )

    def test_timeout_and_absolute_deadline_enforcement(self) -> None:
        # 1) Polling timeout on /history
        pid = "pid-timeout"
        self.state.prompt_response = {"prompt_id": pid, "number": 1, "node_errors": {}}
        self.state.history_sequence = [{}]
        res = self.run_cli(["--url", self.base_url, "--timeout", "0.15", "slow"])
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("timed out", res.stderr.lower())
        self.assertIn(pid, res.stderr)

        # 2) Slow /prompt submission exceeds deadline
        self.state.reset()
        self.state.prompt_delay = 0.6
        t0 = time.monotonic()
        r_prompt = self.run_cli(["--url", self.base_url, "--timeout", "0.15", "slow-prompt"])
        elapsed_prompt = time.monotonic() - t0
        self.assertNotEqual(r_prompt.returncode, 0)
        self.assertIn("timed out", r_prompt.stderr.lower())
        self.assertLess(elapsed_prompt, 0.55)

        # 2b) Slow /history response exceeds absolute deadline
        self.state.reset()
        pid_slow_hist = "pid-slow-history"
        self.state.prompt_response = {"prompt_id": pid_slow_hist, "number": 1, "node_errors": {}}
        self.state.history_delay = 0.6
        t_hist = time.monotonic()
        r_hist = self.run_cli(["--url", self.base_url, "--timeout", "0.15", "slow-history"])
        elapsed_hist = time.monotonic() - t_hist
        self.assertNotEqual(r_hist.returncode, 0)
        self.assertIn("timed out", r_hist.stderr.lower())
        self.assertIn(pid_slow_hist, r_hist.stderr)
        self.assertLess(elapsed_hist, 0.55)

        # 3) Trickling /view download (4 bytes every 0.04s -> ~2s total) must fail at
        # absolute deadline (0.25s) even though per-read gaps are well below timeout.
        self.state.reset()
        pid_trickle = "pid-trickle"
        self.state.prompt_response = {"prompt_id": pid_trickle, "number": 1, "node_errors": {}}
        self.state.history_sequence = [
            {
                pid_trickle: {
                    "outputs": {
                        "9": {"images": [{"filename": "slow.png", "subfolder": "", "type": "output"}]}
                    },
                    "status": {"status_str": "success", "completed": True, "messages": []},
                }
            }
        ]
        self.state.view_files[("slow.png", "", "output")] = make_png(b"x" * 200)
        self.state.view_trickle = (4, 0.04)

        dest = self.tmp_path / "trickle-out.png"
        t1 = time.monotonic()
        r_trickle = self.run_cli(["--url", self.base_url, "--timeout", "0.25", "-o", str(dest), "trickle"])
        elapsed_trickle = time.monotonic() - t1
        self.assertNotEqual(r_trickle.returncode, 0)
        self.assertIn("timed out", r_trickle.stderr.lower())
        self.assertLess(elapsed_trickle, 1.0)
        self.assertFalse(dest.exists())

        # 4) Trickling HTTP 400 error body on /prompt must fail at absolute deadline (0.15s),
        # not wait for the entire ~1s trickled error payload.
        self.state.reset()
        self.state.prompt_status = 400
        self.state.prompt_response = {"error": {"message": "x" * 160}}
        self.state.prompt_trickle = (4, 0.03)
        t_err = time.monotonic()
        r_err = self.run_cli(["--url", self.base_url, "--timeout", "0.15", "trickle-400"])
        elapsed_err = time.monotonic() - t_err
        self.assertNotEqual(r_err.returncode, 0)
        self.assertIn("timed out", r_err.stderr.lower())
        self.assertLess(elapsed_err, 0.65)

        # 5) Trickling HTTP response headers must also fail at absolute deadline (0.15s)
        srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        srv.bind(("127.0.0.1", 0))
        hdr_port = srv.getsockname()[1]
        srv.listen(1)

        def serve_trickling_headers() -> None:
            try:
                conn, _ = srv.accept()
                try:
                    conn.recv(4096)
                    conn.sendall(b"HTTP/1.1 200 OK\r\n")
                    for i in range(30):
                        time.sleep(0.04)
                        conn.sendall(f"X-Slow-{i}: pad\r\n".encode("ascii"))
                    conn.sendall(b"Content-Length: 2\r\n\r\n{}")
                except OSError:
                    pass
                finally:
                    conn.close()
            finally:
                srv.close()

        hdr_thread = threading.Thread(target=serve_trickling_headers, daemon=True)
        hdr_thread.start()
        t_hdr = time.monotonic()
        r_hdr = self.run_cli(["--url", f"http://127.0.0.1:{hdr_port}", "--timeout", "0.15", "trickle-hdr"])
        elapsed_hdr = time.monotonic() - t_hdr
        hdr_thread.join(timeout=2)
        self.assertNotEqual(r_hdr.returncode, 0)
        self.assertIn("timed out", r_hdr.stderr.lower())
        self.assertLess(elapsed_hdr, 0.65)

        # 6) Slow DNS resolution (300ms) must fail promptly at 50ms absolute deadline
        def slow_getaddrinfo(*args: Any, **kwargs: Any) -> list[Any]:
            time.sleep(0.3)
            return []

        opener = COMFY_GEN.build_opener("http://slow-dns.invalid:8188")
        with mock.patch.object(COMFY_GEN.socket, "getaddrinfo", side_effect=slow_getaddrinfo):
            t_dns = time.monotonic()
            with self.assertRaises(TimeoutError):
                COMFY_GEN.http_request(
                    opener,
                    "http://slow-dns.invalid:8188/prompt",
                    method="POST",
                    json_body={"prompt": {}},
                    deadline=t_dns + 0.05,
                    base_url="http://slow-dns.invalid:8188",
                )
            elapsed_dns = time.monotonic() - t_dns
        self.assertLess(elapsed_dns, 0.25)

        # 7) HTTP 302 redirect (e.g. to ftp://) must fail immediately without following
        self.state.reset()
        self.state.prompt_redirect = "ftp://evil.invalid/escaped"
        t_redir = time.monotonic()
        r_redir = self.run_cli(["--url", self.base_url, "--timeout", "1.0", "redirect-test"])
        elapsed_redir = time.monotonic() - t_redir
        self.assertNotEqual(r_redir.returncode, 0)
        self.assertIn("302", r_redir.stderr)
        self.assertIn("redirect", r_redir.stderr.lower())
        self.assertLess(elapsed_redir, 0.5)

        # 8) Stalled POST upload (server accepts TCP and never reads while client sends large body)
        # must abort strictly at the short --timeout deadline.
        stall_srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        stall_srv.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 4096)
        stall_srv.bind(("127.0.0.1", 0))
        stall_port = stall_srv.getsockname()[1]
        stall_srv.listen(1)
        stall_stop = threading.Event()

        def serve_stalled_upload() -> None:
            try:
                conn, _ = stall_srv.accept()
                try:
                    conn.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 4096)
                    stall_stop.wait(timeout=2.0)
                finally:
                    conn.close()
            finally:
                stall_srv.close()

        stall_thread = threading.Thread(target=serve_stalled_upload, daemon=True)
        stall_thread.start()
        big_prompt_file = self.tmp_path / "big-wf.json"
        big_prompt_file.write_text(
            json.dumps({"1": {"class_type": "CLIPTextEncode", "inputs": {"text": "A" * (6 * 1024 * 1024)}}}),
            encoding="utf-8",
        )
        t_post = time.monotonic()
        r_post = self.run_cli(
            ["--url", f"http://127.0.0.1:{stall_port}", "--timeout", "0.2", "--workflow", str(big_prompt_file)]
        )
        elapsed_post = time.monotonic() - t_post
        stall_stop.set()
        stall_thread.join(timeout=2)
        self.assertNotEqual(r_post.returncode, 0)
        self.assertIn("timed out", r_post.stderr.lower())
        self.assertLess(elapsed_post, 0.8)

        # 9) Validation that finishes past the monotonic deadline must abort cleanly
        # before publishing/replacing the destination sentinel file.
        self.state.reset()
        self.state.view_files[("late.png", "", "output")] = make_png(b"NEW-IMAGE")
        late_dir = self.tmp_path / "late-validate"
        late_dir.mkdir()
        late_dest = late_dir / "keep.png"
        late_dest.write_bytes(b"SENTINEL-KEEP")

        real_validate = COMFY_GEN.validate_downloaded_image

        def slow_validate(
            data: bytes,
            headers: dict[str, str],
            view_url: str,
            *,
            deadline: float | None = None,
        ) -> None:
            real_validate(data, headers, view_url, deadline=deadline)
            time.sleep(0.12)

        opener_late = COMFY_GEN.build_opener(self.base_url)
        with mock.patch.object(COMFY_GEN, "validate_downloaded_image", side_effect=slow_validate):
            with self.assertRaises(COMFY_GEN.ComfyError) as cm_late:
                COMFY_GEN.download_images(
                    opener_late,
                    self.base_url,
                    [{"filename": "late.png", "subfolder": "", "type": "output"}],
                    str(late_dest),
                    time.monotonic() + 0.08,
                )
        self.assertIn("timed out", str(cm_late.exception).lower())
        self.assertEqual(late_dest.read_bytes(), b"SENTINEL-KEEP")
        self.assertEqual(list(late_dir.iterdir()), [late_dest])

        # 10) Fake-clock test: time advancing past deadline during temp write or os.link
        # retry must abort cleanly without replacing/publishing and clean up temp files.
        clk_dir = self.tmp_path / "clock-publish"
        clk_dir.mkdir()
        clk_dest = clk_dir / "target.png"
        clk_dest.write_bytes(b"SENTINEL-CLOCK")
        clk_fd = COMFY_GEN._mkdir_and_open_dir_fd(clk_dir)
        try:
            now = [100.0]

            def fake_mono() -> float:
                return now[0]

            real_create_tmp = COMFY_GEN._create_temp_in_dir_fd

            def slow_create_tmp(
                dir_fd: int,
                prefix: str,
                data: bytes,
                *,
                deadline: float | None = None,
            ) -> str:
                tmp_name = real_create_tmp(dir_fd, prefix, data, deadline=deadline)
                now[0] = 200.0
                return tmp_name

            with (
                mock.patch.object(COMFY_GEN.time, "monotonic", side_effect=fake_mono),
                mock.patch.object(COMFY_GEN, "_create_temp_in_dir_fd", side_effect=slow_create_tmp),
            ):
                with self.assertRaises(COMFY_GEN.ComfyError) as cm_rep:
                    COMFY_GEN._replace_in_dir(
                        clk_fd, clk_dir, clk_dest.name, make_png(b"LATE"), deadline=150.0
                    )
                self.assertIn("timed out", str(cm_rep.exception).lower())
                self.assertEqual(clk_dest.read_bytes(), b"SENTINEL-CLOCK")
                self.assertEqual(list(clk_dir.iterdir()), [clk_dest])

                now[0] = 100.0
                with self.assertRaises(COMFY_GEN.ComfyError) as cm_pub:
                    COMFY_GEN._publish_no_clobber_in_dir(
                        clk_fd, clk_dir, "new.png", make_png(b"LATE"), deadline=150.0
                    )
                self.assertIn("timed out", str(cm_pub.exception).lower())
                self.assertEqual(list(clk_dir.iterdir()), [clk_dest])

            # Advance clock during os.link FileExistsError collision retry
            now[0] = 100.0
            real_link = os.link

            def colliding_link(src: str, dst: str, **kwargs: Any) -> None:
                now[0] = 200.0
                raise FileExistsError(dst)

            with (
                mock.patch.object(COMFY_GEN.time, "monotonic", side_effect=fake_mono),
                mock.patch.object(COMFY_GEN.os, "link", side_effect=colliding_link),
            ):
                with self.assertRaises(COMFY_GEN.ComfyError) as cm_retry:
                    COMFY_GEN._publish_no_clobber_in_dir(
                        clk_fd, clk_dir, "retry.png", make_png(b"LATE"), deadline=150.0
                    )
                self.assertIn("timed out", str(cm_retry.exception).lower())
                self.assertEqual(list(clk_dir.iterdir()), [clk_dest])

            # 11) Slow final os.replace / os.link finishing past deadline must raise a distinct
            # timeout error stating the file was already written (never silently succeed).
            real_replace = os.replace

            def slow_commit_replace(src: str, dst: str, **kwargs: Any) -> None:
                real_replace(src, dst, **kwargs)
                now[0] = 200.0

            now[0] = 100.0
            with (
                mock.patch.object(COMFY_GEN.time, "monotonic", side_effect=fake_mono),
                mock.patch.object(COMFY_GEN.os, "replace", side_effect=slow_commit_replace),
            ):
                with self.assertRaises(COMFY_GEN.ComfyError) as cm_post_rep:
                    COMFY_GEN._replace_in_dir(
                        clk_fd, clk_dir, clk_dest.name, make_png(b"COMMITTED"), deadline=150.0
                    )
                self.assertIn("already written", str(cm_post_rep.exception).lower())
                self.assertIn(str(clk_dest), str(cm_post_rep.exception))
                self.assertEqual(clk_dest.read_bytes(), make_png(b"COMMITTED"))

            def slow_commit_link(src: str, dst: str, **kwargs: Any) -> None:
                real_link(src, dst, **kwargs)
                now[0] = 200.0

            now[0] = 100.0
            with (
                mock.patch.object(COMFY_GEN.time, "monotonic", side_effect=fake_mono),
                mock.patch.object(COMFY_GEN.os, "link", side_effect=slow_commit_link),
            ):
                with self.assertRaises(COMFY_GEN.ComfyError) as cm_post_link:
                    COMFY_GEN._publish_no_clobber_in_dir(
                        clk_fd, clk_dir, "committed_link.png", make_png(b"LINKED"), deadline=150.0
                    )
                self.assertIn("already written", str(cm_post_link.exception).lower())
                self.assertIn("committed_link.png", str(cm_post_link.exception))
                self.assertTrue((clk_dir / "committed_link.png").exists())
                # Temp file must still have been cleaned up
                self.assertEqual(sorted(p.name for p in clk_dir.iterdir()), ["committed_link.png", "target.png"])
        finally:
            os.close(clk_fd)

        # 12) Late history extraction finishing past deadline must raise timeout before returning
        hist_now = [100.0]

        def hist_mono() -> float:
            return hist_now[0]

        real_extract = COMFY_GEN.extract_output_images

        def slow_extract(entry: dict[str, Any]) -> list[dict[str, str]]:
            imgs = real_extract(entry)
            hist_now[0] = 200.0
            return imgs

        hist_payload = json.dumps(
            {
                "pid-late-hist": {
                    "outputs": {
                        "9": {"images": [{"filename": "a.png", "subfolder": "", "type": "output"}]}
                    },
                    "status": {"status_str": "success", "completed": True, "messages": []},
                }
            }
        ).encode("utf-8")
        with (
            mock.patch.object(COMFY_GEN.time, "monotonic", side_effect=hist_mono),
            mock.patch.object(COMFY_GEN, "http_request", return_value=(hist_payload, {})),
            mock.patch.object(COMFY_GEN, "extract_output_images", side_effect=slow_extract),
        ):
            with self.assertRaises(COMFY_GEN.ComfyError) as cm_hist_late:
                COMFY_GEN.wait_for_completion(
                    mock.Mock(), self.base_url, "pid-late-hist", 150.0, 0.01
                )
            self.assertIn("timed out", str(cm_hist_late.exception).lower())

        # 13) Large compressed indexed PNG (~4-9 KiB, 2048x2048):
        # - With Pillow available: validates cleanly well within a short budget (C-speed getextrema).
        # - On stdlib-only scanline loop: aborts promptly at a 20ms deadline instead of hanging.
        large_idx_png = make_large_indexed_png(2048, 2048)
        self.assertLess(len(large_idx_png), 16384)
        if COMFY_GEN._PILImage is not None:
            t_pil = time.monotonic()
            COMFY_GEN.validate_downloaded_image(
                large_idx_png,
                {"content-type": "image/png"},
                f"{self.base_url}/view?filename=big.png",
                deadline=t_pil + 0.5,
            )
            self.assertLess(time.monotonic() - t_pil, 0.15)
        with mock.patch.object(COMFY_GEN, "_PILImage", None):
            t_std = time.monotonic()
            with self.assertRaises(COMFY_GEN.ComfyError) as cm_std_dl:
                COMFY_GEN.validate_downloaded_image(
                    large_idx_png,
                    {"content-type": "image/png"},
                    f"{self.base_url}/view?filename=big.png",
                    deadline=t_std + 0.02,
                )
            elapsed_std = time.monotonic() - t_std
            self.assertIn("timed out", str(cm_std_dl.exception).lower())
            self.assertLess(elapsed_std, 0.2)

            # Wide single-row indexed PNG (2,000,000x1) must also abort promptly inside the
            # per-slice unfilter / palette-index loop under a short 10ms deadline.
            wide_idx_png = make_large_indexed_png(2_000_000, 1)
            t_wide = time.monotonic()
            with self.assertRaises(COMFY_GEN.ComfyError) as cm_wide_dl:
                COMFY_GEN.validate_downloaded_image(
                    wide_idx_png,
                    {"content-type": "image/png"},
                    f"{self.base_url}/view?filename=wide.png",
                    deadline=t_wide + 0.01,
                )
            elapsed_wide = time.monotonic() - t_wide
            self.assertIn("timed out", str(cm_wide_dl.exception).lower())
            self.assertLess(elapsed_wide, 0.1)

        # 14) Monotonic deadline enforced inside WebP RIFF / ANMF subchunk loop
        anmf_vp8x = b"VP8X" + struct.pack("<I", 10) + bytes([0x02, 0, 0, 0, 7, 0, 0, 7, 0, 0])
        anmf_anim = b"ANIM" + struct.pack("<I", 6) + b"\x00" * 6
        anmf_sub = b"VP8 " + struct.pack("<I", 10) + b"\x00\x00\x00\x9d\x01\x2a" + struct.pack("<HH", 8, 8)
        anmf_hdr = (
            (0).to_bytes(3, "little")
            + (0).to_bytes(3, "little")
            + (8 - 1).to_bytes(3, "little")
            + (8 - 1).to_bytes(3, "little")
            + (100).to_bytes(3, "little")
            + b"\x00"
        )
        anmf_chunk = b"ANMF" + struct.pack("<I", len(anmf_hdr) + len(anmf_sub)) + anmf_hdr + anmf_sub
        valid_anim_riff = b"RIFF" + struct.pack("<I", 4 + len(anmf_vp8x) + len(anmf_anim) + len(anmf_chunk)) + b"WEBP" + anmf_vp8x + anmf_anim + anmf_chunk
        self.assertTrue(COMFY_GEN._is_valid_webp_riff_structure(valid_anim_riff))
        ticks = iter([10.0, 10.0, 10.0, 200.0])  # expires on ANMF subchunk loop
        with mock.patch.object(COMFY_GEN.time, "monotonic", side_effect=lambda: next(ticks, 200.0)):
            with self.assertRaises(TimeoutError):
                COMFY_GEN._is_valid_webp_riff_structure(valid_anim_riff, deadline=100.0)

        # 15) Chunked PNG zlib decompression checks deadline across 32 KiB compressed slices
        # and 1 MiB inflated steps without replacing the destination file.
        big_z_raw = b"\x00" * (2048 * 2048 + 2048)
        big_z_idat = zlib.compress(big_z_raw, level=1)
        z_ticks = iter([10.0, 10.0, 10.0, 200.0])  # expires mid-inflation step
        with mock.patch.object(COMFY_GEN.time, "monotonic", side_effect=lambda: next(z_ticks, 200.0)):
            with self.assertRaises(TimeoutError):
                COMFY_GEN._verify_png_zlib_frame(
                    [big_z_idat], 2048, 2048, 1, 8, 0, deadline=100.0
                )

        # 16) Blocking Pillow decode must abort promptly at deadline via daemon thread join
        # without replacing destination sentinel.
        pil_dir = self.tmp_path / "pil-block"
        pil_dir.mkdir()
        pil_dest = pil_dir / "keep.png"
        pil_dest.write_bytes(b"SENTINEL-PIL")
        pil_block_evt = threading.Event()

        def blocking_pillow_sync(*args: Any, **kwargs: Any) -> bool:
            pil_block_evt.wait(timeout=0.5)
            return True

        self.state.reset()
        self.state.view_files[("slow_pil.png", "", "output")] = make_png(b"NEW-PIL")
        opener_pil = COMFY_GEN.build_opener(self.base_url)
        pil_patches = [
            mock.patch.object(COMFY_GEN, "_decode_with_pillow_sync", side_effect=blocking_pillow_sync),
        ]
        if COMFY_GEN._PILImage is None:
            pil_patches.append(mock.patch.object(COMFY_GEN, "_PILImage", object()))
            pil_patches.append(mock.patch.object(COMFY_GEN, "_PILImageFile", object()))
        with contextlib.ExitStack() as stack:
            for p in pil_patches:
                stack.enter_context(p)
            t_pil_blk = time.monotonic()
            with self.assertRaises(COMFY_GEN.ComfyError) as cm_pil_blk:
                COMFY_GEN.download_images(
                    opener_pil,
                    self.base_url,
                    [{"filename": "slow_pil.png", "subfolder": "", "type": "output"}],
                    str(pil_dest),
                    t_pil_blk + 0.05,
                )
            elapsed_pil_blk = time.monotonic() - t_pil_blk
        pil_block_evt.set()
        self.assertIn("timed out", str(cm_pil_blk.exception).lower())
        self.assertLess(elapsed_pil_blk, 0.3)
        self.assertEqual(pil_dest.read_bytes(), b"SENTINEL-PIL")
        self.assertEqual(list(pil_dir.iterdir()), [pil_dest])

        # 17) Chunked temp file writes check deadline per 64 KiB chunk, abort early,
        # clean up temp files, and leave existing destination sentinel untouched.
        wr_dir = self.tmp_path / "chunk-write"
        wr_dir.mkdir()
        wr_dest = wr_dir / "keep.png"
        wr_dest.write_bytes(b"SENTINEL-WRITE")
        wr_fd = COMFY_GEN._mkdir_and_open_dir_fd(wr_dir)
        try:
            wr_now = [100.0]
            wr_chunks = [0]
            real_fdopen = os.fdopen

            class _SlowChunkWriter:
                def __init__(self, inner: Any) -> None:
                    self._inner = inner

                def write(self, chunk: Any) -> int:
                    wr_chunks[0] += 1
                    n = self._inner.write(chunk)
                    if wr_chunks[0] == 1:
                        wr_now[0] = 200.0
                    return n

                def flush(self) -> None:
                    self._inner.flush()

                def __enter__(self) -> Any:
                    self._inner.__enter__()
                    return self

                def __exit__(self, *exc_info: Any) -> Any:
                    return self._inner.__exit__(*exc_info)

            with (
                mock.patch.object(COMFY_GEN.time, "monotonic", side_effect=lambda: wr_now[0]),
                mock.patch.object(
                    COMFY_GEN.os,
                    "fdopen",
                    side_effect=lambda fd, mode="wb": _SlowChunkWriter(real_fdopen(fd, mode)),
                ),
            ):
                with self.assertRaises(COMFY_GEN.ComfyError) as cm_wr:
                    COMFY_GEN._replace_in_dir(
                        wr_fd, wr_dir, wr_dest.name, b"Z" * (256 * 1024), deadline=150.0
                    )
            self.assertIn("timed out", str(cm_wr.exception).lower())
            self.assertEqual(wr_chunks[0], 1)
            self.assertEqual(wr_dest.read_bytes(), b"SENTINEL-WRITE")
            self.assertEqual(list(wr_dir.iterdir()), [wr_dest])
        finally:
            os.close(wr_fd)

        # 18) Delayed HTTP/HTTPS proxy CONNECT tunnel must enforce remaining deadline
        # before and after _tunnel() and abort promptly without starting TLS handshake.
        proxy_srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        proxy_srv.bind(("127.0.0.1", 0))
        proxy_port = proxy_srv.getsockname()[1]
        proxy_srv.listen(2)
        proxy_stop = threading.Event()

        def serve_slow_proxy() -> None:
            try:
                for _ in range(2):
                    proxy_srv.settimeout(2.0)
                    try:
                        conn, _ = proxy_srv.accept()
                    except OSError:
                        break
                    try:
                        conn.settimeout(1.0)
                        try:
                            conn.recv(4096)
                        except OSError:
                            pass
                        proxy_stop.wait(timeout=0.6)
                        try:
                            conn.sendall(b"HTTP/1.1 200 Connection Established\r\n\r\n")
                        except OSError:
                            pass
                    finally:
                        conn.close()
            finally:
                proxy_srv.close()

        proxy_thread = threading.Thread(target=serve_slow_proxy, daemon=True)
        proxy_thread.start()
        try:
            for conn_cls in (COMFY_GEN._DeadlineHTTPConnection, COMFY_GEN._DeadlineHTTPSConnection):
                cfg = COMFY_GEN._DeadlineConfig()
                t_px = time.monotonic()
                cfg.deadline = t_px + 0.08
                cfg.max_timeout = 30.0
                c = conn_cls("127.0.0.1", proxy_port, deadline_config=cfg)
                c.set_tunnel("remote.invalid", 443)
                with self.assertRaises(TimeoutError):
                    c.connect()
                self.assertLess(time.monotonic() - t_px, 0.35)
                c.close()
        finally:
            proxy_stop.set()
            proxy_thread.join(timeout=2)

        # Fake-clock check: deadline expiring before or during _tunnel() closes sock and aborts
        for expire_before in (True, False):
            cfg2 = COMFY_GEN._DeadlineConfig()
            cfg2.deadline = 150.0
            cfg2.max_timeout = 30.0
            fake_sock = mock.Mock()
            clk = [200.0 if expire_before else 100.0]

            def _fake_tunnel() -> None:
                clk[0] = 200.0

            c2 = COMFY_GEN._DeadlineHTTPSConnection("127.0.0.1", 8080, deadline_config=cfg2)
            c2.set_tunnel("remote.invalid", 443)
            with (
                mock.patch.object(COMFY_GEN.time, "monotonic", side_effect=lambda: clk[0]),
                mock.patch.object(COMFY_GEN, "_create_connection_with_deadline", return_value=fake_sock),
                mock.patch.object(c2, "_tunnel", side_effect=_fake_tunnel) as mock_tun,
                mock.patch.object(c2._context, "wrap_socket") as mock_wrap,
            ):
                with self.assertRaises(TimeoutError):
                    c2.connect()
                if expire_before:
                    mock_tun.assert_not_called()
                else:
                    mock_tun.assert_called_once()
                    fake_sock.settimeout.assert_called_with(30.0)
                mock_wrap.assert_not_called()
                fake_sock.close.assert_called_once()


if __name__ == "__main__":
    unittest.main()
