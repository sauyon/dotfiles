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
import tempfile
import threading
import time
import unittest
import urllib.parse
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from typing import Any
from unittest import mock

PNG_HEADER = b"\x89PNG\r\n\x1a\n"
JPEG_HEADER = b"\xff\xd8\xff\xe0"
WEBP_HEADER = b"RIFF\x24\x00\x00\x00WEBP"
GIF_HEADER = b"GIF89a\x01\x00"


def make_png(tag: bytes = b"test") -> bytes:
    ihdr_data = struct.pack(">IIBBBBB", 1, 1, 8, 2, 0, 0, 0)
    ihdr = struct.pack(">I", len(ihdr_data)) + b"IHDR" + ihdr_data + b"\x00\x00\x00\x00"
    text = struct.pack(">I", len(tag)) + b"tEXt" + tag + b"\x00\x00\x00\x00"
    iend = b"\x00\x00\x00\x00IEND\xaeB\x60\x82"
    return PNG_HEADER + ihdr + text + iend


def make_jpeg(tag: bytes = b"test") -> bytes:
    return JPEG_HEADER + tag + b"\xff\xd9"


def make_webp(tag: bytes = b"test") -> bytes:
    body = b"WEBP" + tag
    return b"RIFF" + struct.pack("<I", len(body)) + body


def make_gif(tag: bytes = b"test") -> bytes:
    # 6-byte header + 7-byte logical screen descriptor + tag + 0x3b trailer
    return b"GIF89a" + b"\x01\x00\x01\x00\x00\x00\x00" + tag + b"\x3b"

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
        if self.path != "/prompt":
            self._send_json(404, {"error": "not found"})
            return
        length = int(self.headers.get("Content-Length", "0"))
        body = self.rfile.read(length)
        self.state.prompt_requests.append(json.loads(body.decode("utf-8")))
        if self.state.prompt_delay > 0:
            time.sleep(self.state.prompt_delay)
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

        bad_cases = [
            (b"", "image/png", "empty", None),
            (b"<html><body>502 Bad Gateway</body></html>", "text/html; charset=utf-8", "non-image", None),
            (b"not valid image bytes", "image/png", "valid image", None),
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
            self.assertEqual(dest.read_bytes(), sentinel)
            self.assertEqual(list(dest.parent.iterdir()), [dest])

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

        # Valid complete JPEG, WebP, and GIF responses are accepted
        self.state.view_declared_lengths.clear()
        for idx, (magic, ctype) in enumerate(
            [(make_jpeg(b"data"), "image/jpeg"), (make_webp(b"data"), "image/webp"), (make_gif(b"data"), "image/gif")],
            start=1,
        ):
            self.state.history_poll_count = 0
            self.state.view_files[("bad.png", "", "output")] = magic
            self.state.view_content_types[("bad.png", "", "output")] = ctype
            out_file = self.tmp_path / f"valid_{idx}.img"
            res = self.run_cli(["--url", self.base_url, "-o", str(out_file), "test"])
            self.assertEqual(res.returncode, 0, res.stderr)
            self.assertEqual(out_file.read_bytes(), magic)

    def test_path_traversal_and_symlink_escape_rejected(self) -> None:
        bad_pairs = [
            ("../secret.png", ""),
            ("sub/file.png", ""),
            ("/etc/passwd", ""),
            ("ok.png", "../../etc"),
            ("ok.png", "/etc"),
            ("ok.png", "a/../b"),
            ("ok.png", r"a\b"),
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
        self.state.view_files[("leak.png", "", "output")] = PNG_HEADER + b"OVERWRITE-ATTEMPT"
        sym_dir = self.tmp_path / "sym-target-dir"
        sym_dir.mkdir()
        (sym_dir / "leak.png").symlink_to(victim)

        res_sym = self.run_cli(["--url", self.base_url, "-o", str(sym_dir), "test"])
        self.assertNotEqual(res_sym.returncode, 0)
        self.assertIn("refusing", res_sym.stderr.lower())
        self.assertEqual(victim.read_bytes(), b"KEEP-ME")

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

    def test_failed_and_interrupted_atomic_write_cleans_up_temp_files(self) -> None:
        dest = self.tmp_path / "atomic" / "out.png"
        dest.parent.mkdir(parents=True)
        dest.write_bytes(b"ORIGINAL")

        with mock.patch.object(COMFY_GEN.os, "replace", side_effect=KeyboardInterrupt):
            with self.assertRaises(KeyboardInterrupt):
                COMFY_GEN.write_bytes_atomic(dest, PNG_HEADER + b"NEW")
        self.assertEqual(dest.read_bytes(), b"ORIGINAL")
        self.assertEqual(list(dest.parent.iterdir()), [dest])

        with mock.patch.object(COMFY_GEN.os, "replace", side_effect=OSError("disk full")):
            with self.assertRaises(OSError):
                COMFY_GEN.write_bytes_atomic(dest, PNG_HEADER + b"NEW")
        self.assertEqual(dest.read_bytes(), b"ORIGINAL")
        self.assertEqual(list(dest.parent.iterdir()), [dest])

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
        self.assertIn("unused.safetensors", r_nowait.stderr)

        r_wait = self.run_cli(["--url", self.base_url, "test"])
        self.assertEqual(r_wait.returncode, 0, r_wait.stderr)
        self.assertEqual(r_wait.stdout.strip(), str(partial_file.resolve()))
        self.assertIn("warning", r_wait.stderr.lower())

        # HTTP 200 with node_errors and NO prompt_id must fail immediately
        self.state.prompt_response = {
            "node_errors": {
                "2": {
                    "class_type": "CLIPLoader",
                    "errors": [{"message": "Missing file", "details": "bad.safetensors"}],
                }
            }
        }
        r_missing_pid = self.run_cli(["--url", self.base_url, "test"])
        self.assertNotEqual(r_missing_pid.returncode, 0)
        self.assertIn("CLIPLoader", r_missing_pid.stderr)
        self.assertIn("bad.safetensors", r_missing_pid.stderr)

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
                "details": "",
            },
            "node_errors": {
                "1": {
                    "class_type": "UNETLoader",
                    "errors": [
                        {
                            "type": "value_not_in_list",
                            "message": "Value not in list",
                            "details": "unet_name: 'missing.safetensors'",
                        }
                    ],
                }
            },
        }
        res = self.run_cli(["--url", self.base_url, "test"])
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("HTTP 400", res.stderr)
        self.assertIn("UNETLoader", res.stderr)
        self.assertIn("missing.safetensors", res.stderr)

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


if __name__ == "__main__":
    unittest.main()
