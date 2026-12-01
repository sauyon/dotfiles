#!/usr/bin/env bash
# Cases for the Kolide localserver buffered loopback relay
# (nix/kolide-localserver-relay.py + orca.nix systemd.user.services.kolide-localserver-relay).
#
# Kolide Launcher listens on 127.0.0.1:12519 with a hardcoded 50 ms HTTP read
# timeout. When Orca's paired remote browser routes a client-hosted tab back to
# a work host over a >50 ms RTT link, the SOCKS5 tunnel opens the loopback
# connection on CONNECT and the HTTP request arrives one RTT later — after
# Kolide has already closed the socket. Listening on Kolide's first fallback
# port (40978) and buffering the full HTTP request before connecting to 12519
# fixes paired remote tabs without changing local browsing on 12519.
#
#   ./tests/kolide-localserver-relay.sh
set -u

cd "$(dirname "${BASH_SOURCE[0]}")/.." || exit 1

fails=0; n=0
ok() { n=$((n+1)); printf 'ok   %s\n' "$1"; }
no() { n=$((n+1)); fails=$((fails+1)); printf 'FAIL %s\n     %s\n' "$1" "$2"; }
die() { printf '%s\n' "$*" >&2; exit 1; }

# ── 1. Behavioral tests against a mock 50 ms-timeout upstream ─────────────────
if out=$(python3 - <<'PY'
import asyncio
import importlib.util
import socket
import sys
import time
from pathlib import Path

spec = importlib.util.spec_from_file_location("relay", Path("nix/kolide-localserver-relay.py"))
relay = importlib.util.module_from_spec(spec)
spec.loader.exec_module(relay)


def free_port() -> int:
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
        s.bind(("127.0.0.1", 0))
        return s.getsockname()[1]


async def run_tests():
    upstream_hits = []

    async def strict_upstream(reader: asyncio.StreamReader, writer: asyncio.StreamWriter):
        """Mimic Kolide Launcher's 50 ms read timeout."""
        try:
            head = await asyncio.wait_for(reader.readuntil(b"\r\n\r\n"), timeout=0.05)
            lines = head[:-4].split(b"\r\n")
            headers = {}
            for h in lines[1:]:
                k, _, v = h.partition(b":")
                headers[k.strip().lower()] = v.strip()
            cl = int(headers.get(b"content-length", b"0"))
            body = await asyncio.wait_for(reader.readexactly(cl), timeout=0.05) if cl > 0 else b""
            upstream_hits.append((lines[0], headers, body))
            resp_body = b"OK:" + lines[0] + b"|" + body
            resp = (
                b"HTTP/1.1 200 OK\r\n"
                b"Content-Type: text/plain\r\n"
                b"Connection: close\r\n"
                + f"Content-Length: {len(resp_body)}\r\n\r\n".encode()
                + resp_body
            )
            writer.write(resp)
            await writer.drain()
        except TimeoutError:
            pass
        finally:
            writer.close()
            try:
                await writer.wait_closed()
            except OSError:
                pass

    up_port = free_port()
    relay_port = free_port()
    dead_port = free_port()

    up_srv = await asyncio.start_server(strict_upstream, "127.0.0.1", up_port)
    relay_task = asyncio.create_task(relay.run_server(relay_port, "127.0.0.1", up_port))

    # Wait for relay socket to come up
    for _ in range(50):
        try:
            r, w = await asyncio.open_connection("127.0.0.1", relay_port)
            w.close()
            await w.wait_closed()
            break
        except OSError:
            await asyncio.sleep(0.02)
    else:
        raise RuntimeError("relay failed to start")

    try:
        # Case A: direct slow client (140 ms RTT) fails on 50 ms upstream
        r, w = await asyncio.open_connection("127.0.0.1", up_port)
        await asyncio.sleep(0.14)
        w.write(b"GET /direct HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n")
        try:
            await w.drain()
        except OSError:
            pass
        direct_resp = await r.read()
        w.close()
        assert direct_resp == b"", f"expected direct slow client to fail, got {direct_resp!r}"

        # Case B: slow + fragmented GET through relay succeeds and rewrites Connection: close
        r, w = await asyncio.open_connection("127.0.0.1", relay_port)
        await asyncio.sleep(0.14)
        w.write(b"GET /v1/cmd?box=abc HTTP/1.1\r\nHost: 127.0.0.1:40978\r\n")
        await w.drain()
        await asyncio.sleep(0.08)
        w.write(b"Connection: keep-alive\r\nOrigin: https://auth.kolide.com\r\n\r\n")
        await w.drain()
        relayed_resp = await r.read()
        w.close()
        assert b"HTTP/1.1 200 OK" in relayed_resp, f"expected 200 OK, got {relayed_resp!r}"
        assert b"OK:GET /v1/cmd?box=abc HTTP/1.1|" in relayed_resp
        assert len(upstream_hits) == 1
        assert upstream_hits[-1][1].get(b"connection") == b"close", f"expected Connection: close, got {upstream_hits[-1][1]!r}"

        # Case C: slow POST with Content-Length body split across chunks
        r, w = await asyncio.open_connection("127.0.0.1", relay_port)
        await asyncio.sleep(0.08)
        w.write(b"POST /v1/cmd HTTP/1.1\r\nHost: 127.0.0.1:40978\r\nContent-Length: 11\r\n\r\nhello ")
        await w.drain()
        await asyncio.sleep(0.08)
        w.write(b"world")
        await w.drain()
        post_resp = await r.read()
        w.close()
        assert b"OK:POST /v1/cmd HTTP/1.1|hello world" in post_resp, f"unexpected POST resp: {post_resp!r}"

        # Case D: oversized Content-Length rejected before touching upstream
        hits_before = len(upstream_hits)
        r, w = await asyncio.open_connection("127.0.0.1", relay_port)
        w.write(b"POST /v1/cmd HTTP/1.1\r\nHost: 127.0.0.1\r\nContent-Length: 99999999\r\n\r\n")
        await w.drain()
        bad_resp = await r.read()
        w.close()
        assert bad_resp == b"", f"expected EOF on oversized body, got {bad_resp!r}"
        assert len(upstream_hits) == hits_before, "oversized request should not connect upstream"

        # Case E: upstream unreachable closes client cleanly without killing relay
        dead_relay_port = free_port()
        dead_task = asyncio.create_task(relay.run_server(dead_relay_port, "127.0.0.1", dead_port))
        for _ in range(50):
            try:
                r, w = await asyncio.open_connection("127.0.0.1", dead_relay_port)
                w.close()
                await w.wait_closed()
                break
            except OSError:
                await asyncio.sleep(0.02)
        try:
            r, w = await asyncio.open_connection("127.0.0.1", dead_relay_port)
            w.write(b"GET /v1/cmd HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n")
            await w.drain()
            eof_resp = await r.read()
            w.close()
            assert eof_resp == b"", f"expected clean EOF when upstream down, got {eof_resp!r}"
        finally:
            dead_task.cancel()
            try:
                await dead_task
            except asyncio.CancelledError:
                pass
    finally:
        relay_task.cancel()
        try:
            await relay_task
        except asyncio.CancelledError:
            pass
        up_srv.close()
        await up_srv.wait_closed()


asyncio.run(run_tests())
print("behavioral-ok")
PY
); then
  ok "relay buffers slow/fragmented requests past 50ms upstream timeout and enforces Connection: close + limits"
else
  no "relay behavioral tests failed" "$out"
fi

# ── 2. Flake evaluation & host gating ───────────────────────────────────────
has_unit() {
  local out
  out=$(nix eval --json \
    ".#homeConfigurations.$1.config.systemd.user.services" \
    --apply 'ss: ss ? kolide-localserver-relay') || return 1
  case "$out" in
    true|false) printf '%s\n' "$out" ;;
    *) printf 'unexpected eval result for %s: %s\n' "$1" "$out" >&2; return 1 ;;
  esac
}

for host in utsuho; do
  got=$(has_unit "$host") || die "nix eval failed for $host"
  if [ "$got" = "true" ]; then
    ok "$host defines systemd.user.services.kolide-localserver-relay"
  else
    no "$host defines systemd.user.services.kolide-localserver-relay" "got $got"
  fi
done

for host in shiori fujiwara chiyari kyuusaku; do
  got=$(has_unit "$host") || die "nix eval failed for $host"
  if [ "$got" = "false" ]; then
    ok "$host does not define kolide-localserver-relay"
  else
    no "$host does not define kolide-localserver-relay" "got $got"
  fi
done

# mari is darwin (no systemd.user.services option); confirm darwin config evaluates
if nix eval --raw ".#darwinConfigurations.mari.system.drvPath" >/dev/null 2>&1 || \
   nix eval --json ".#homeConfigurations.mari.config.home.username" >/dev/null 2>&1; then
  ok "mari evaluates cleanly"
else
  no "mari evaluates cleanly" "nix eval failed"
fi

unit=$(nix eval --json \
  ".#homeConfigurations.utsuho.config.systemd.user.services.kolide-localserver-relay") \
  || die "nix eval failed for utsuho unit"

check_jq() {
  local label="$1" expr="$2" want="$3"
  local got
  got=$(printf '%s' "$unit" | jq -r "$expr")
  if [ "$got" = "$want" ]; then
    ok "$label"
  else
    no "$label" "want: $want | got: $got"
  fi
}

check_jq "ConditionPathExists guards on Kolide launcher binary" \
  '.Unit.ConditionPathExists' '/usr/local/kolide-k2/bin/launcher'
check_jq "Service.Type is simple" '.Service.Type' 'simple'
check_jq "Service.Restart is on-failure" '.Service.Restart' 'on-failure'
check_jq "Service.RestartSec is 5" '.Service.RestartSec | tostring' '5'
check_jq "Install.WantedBy is default.target" '.Install.WantedBy | join(",")' 'default.target'

exec_start=$(printf '%s' "$unit" | jq -r '.Service.ExecStart | if type == "array" and length == 1 then .[0] elif type == "string" then . else "UNEXPECTED:" + tostring end')
case "$exec_start" in
  /nix/store/*python3*/bin/python3\ /nix/store/*kolide-localserver-relay.py)
    ok "Service.ExecStart runs store python3 on kolide-localserver-relay.py"
    ;;
  *)
    no "Service.ExecStart runs store python3 on kolide-localserver-relay.py" "got: $exec_start"
    ;;
esac

printf '\n%d checks, %d failed\n' "$n" "$fails"
[ "$fails" -eq 0 ]
