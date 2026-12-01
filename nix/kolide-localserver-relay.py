#!/usr/bin/env python3
"""Buffered loopback relay for Kolide Launcher's local HTTP server.

Kolide Launcher (`launcher.kolide-k2.service`) listens on 127.0.0.1:12519 with
a hardcoded 50 ms HTTP read timeout. When Orca's paired remote browser routes
a client-hosted tab back to this host over a high-RTT link (>50 ms), the
SOCKS5 tunnel opens the loopback TCP connection on CONNECT and the HTTP
request bytes arrive one RTT later — after Kolide has already closed the idle
socket.

Because `auth.kolide.com` probes [12519, 40978, 52115, 22287, 60685, 22322] in
order, listening on the first fallback port (40978) lets local browsers keep
using 12519 directly while paired remote browsers fall back to 40978, where
this relay buffers the full HTTP request before opening 127.0.0.1:12519 and
writing it over loopback in <1 ms.
"""

import argparse
import asyncio
import signal
import socket
import sys

MAX_HEADER_BYTES = 65536
MAX_BODY_BYTES = 1048576
CLIENT_READ_TIMEOUT = 10.0
UPSTREAM_CONNECT_TIMEOUT = 5.0
UPSTREAM_READ_TIMEOUT = 10.0
MAX_CONCURRENCY = 64


async def read_http_request(reader: asyncio.StreamReader) -> bytes | None:
    """Read a complete HTTP/1.x request head (and Content-Length body) and force Connection: close."""
    try:
        head = await asyncio.wait_for(
            reader.readuntil(b"\r\n\r\n"), timeout=CLIENT_READ_TIMEOUT
        )
    except (asyncio.IncompleteReadError, asyncio.LimitOverrunError, TimeoutError, OSError):
        return None

    lines = head[:-4].split(b"\r\n")
    if not lines or len(lines[0].split(b" ")) < 3:
        return None

    content_length = 0
    out_headers = [lines[0]]
    for line in lines[1:]:
        name, sep, value = line.partition(b":")
        if not sep:
            return None
        lower = name.strip().lower()
        if lower == b"connection":
            continue
        if lower == b"content-length":
            try:
                content_length = int(value.strip())
            except ValueError:
                return None
            if content_length < 0 or content_length > MAX_BODY_BYTES:
                return None
        out_headers.append(line)

    out_headers.append(b"Connection: close")

    body = b""
    if content_length > 0:
        try:
            body = await asyncio.wait_for(
                reader.readexactly(content_length), timeout=CLIENT_READ_TIMEOUT
            )
        except (asyncio.IncompleteReadError, TimeoutError, OSError):
            return None

    return b"\r\n".join(out_headers) + b"\r\n\r\n" + body


async def handle_client(
    reader: asyncio.StreamReader,
    writer: asyncio.StreamWriter,
    upstream_host: str,
    upstream_port: int,
    sem: asyncio.Semaphore,
) -> None:
    async with sem:
        try:
            payload = await read_http_request(reader)
            if payload is None:
                return

            try:
                u_reader, u_writer = await asyncio.wait_for(
                    asyncio.open_connection(upstream_host, upstream_port),
                    timeout=UPSTREAM_CONNECT_TIMEOUT,
                )
            except (TimeoutError, OSError):
                return

            try:
                u_writer.write(payload)
                await asyncio.wait_for(u_writer.drain(), timeout=UPSTREAM_CONNECT_TIMEOUT)
                while True:
                    chunk = await asyncio.wait_for(
                        u_reader.read(16384), timeout=UPSTREAM_READ_TIMEOUT
                    )
                    if not chunk:
                        break
                    writer.write(chunk)
                    await asyncio.wait_for(writer.drain(), timeout=UPSTREAM_READ_TIMEOUT)
            except (TimeoutError, OSError):
                pass
            finally:
                u_writer.close()
                try:
                    await u_writer.wait_closed()
                except OSError:
                    pass
        finally:
            writer.close()
            try:
                await writer.wait_closed()
            except OSError:
                pass


def make_loopback_socket(family: int, addr: str, port: int) -> socket.socket:
    sock = socket.socket(family, socket.SOCK_STREAM)
    sock.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    if family == socket.AF_INET6:
        sock.setsockopt(socket.IPPROTO_IPV6, socket.IPV6_V6ONLY, 1)
    sock.bind((addr, port))
    sock.listen(128)
    sock.setblocking(False)
    return sock


async def run_server(listen_port: int, upstream_host: str, upstream_port: int) -> None:
    sem = asyncio.Semaphore(MAX_CONCURRENCY)

    def on_connect(r: asyncio.StreamReader, w: asyncio.StreamWriter) -> asyncio.Task:
        return asyncio.create_task(
            handle_client(r, w, upstream_host, upstream_port, sem)
        )

    servers: list[asyncio.Server] = []
    v4_sock = make_loopback_socket(socket.AF_INET, "127.0.0.1", listen_port)
    servers.append(await asyncio.start_server(on_connect, sock=v4_sock, limit=MAX_HEADER_BYTES))

    try:
        v6_sock = make_loopback_socket(socket.AF_INET6, "::1", listen_port)
    except OSError:
        v6_sock = None
    if v6_sock is not None:
        servers.append(await asyncio.start_server(on_connect, sock=v6_sock, limit=MAX_HEADER_BYTES))

    stop = asyncio.Event()
    loop = asyncio.get_running_loop()
    for sig in (signal.SIGINT, signal.SIGTERM):
        try:
            loop.add_signal_handler(sig, stop.set)
        except NotImplementedError:
            pass

    await stop.wait()
    for srv in servers:
        srv.close()
    await asyncio.gather(*(srv.wait_closed() for srv in servers), return_exceptions=True)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description="Buffered loopback relay for Kolide localserver")
    parser.add_argument("--listen-port", type=int, default=40978)
    parser.add_argument("--upstream-host", default="127.0.0.1")
    parser.add_argument("--upstream-port", type=int, default=12519)
    args = parser.parse_args(argv)
    asyncio.run(run_server(args.listen_port, args.upstream_host, args.upstream_port))
    return 0


if __name__ == "__main__":
    sys.exit(main())
