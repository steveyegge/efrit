#!/usr/bin/env python3
"""A tiny RFC 6455 server for efrit-websocket's tests.  Standard library only.

Behaviour, driven by the text it receives:
  "echo:TEXT"        -> one text frame "TEXT"
  "frag:TEXT"        -> "TEXT" as three continuation frames
  "big:N"            -> a text frame of N "x" (exercises 16/64-bit lengths)
  "ping:P"           -> a ping with payload P; the client's pong is checked and
                        answered with the text "pong-ok" or "pong-bad"
  "close:CODE:WHY"   -> the server starts the close handshake
  "bad-mask"         -> a masked frame from the server (a protocol violation)
  "bad-utf8"         -> a text frame with invalid UTF-8
  anything else      -> echoed as is
Binary frames are echoed as binary.  The port is printed on stdout once
listening.  Accepts one connection at a time, forever, until killed.
"""
import base64
import hashlib
import os
import socket
import struct
import sys

GUID = b"258EAFA5-E914-47DA-95CA-C5AB0DC85B11"


def recv_exact(conn, n):
    buf = b""
    while len(buf) < n:
        chunk = conn.recv(n - len(buf))
        if not chunk:
            raise ConnectionError("peer closed")
        buf += chunk
    return buf


def read_frame(conn):
    b0, b1 = recv_exact(conn, 2)
    fin = bool(b0 & 0x80)
    opcode = b0 & 0x0F
    masked = bool(b1 & 0x80)
    length = b1 & 0x7F
    if length == 126:
        (length,) = struct.unpack("!H", recv_exact(conn, 2))
    elif length == 127:
        (length,) = struct.unpack("!Q", recv_exact(conn, 8))
    mask = recv_exact(conn, 4) if masked else None
    payload = recv_exact(conn, length)
    if mask:
        payload = bytes(b ^ mask[i % 4] for i, b in enumerate(payload))
    if not masked:
        raise ConnectionError("client frame not masked")
    return fin, opcode, payload


def send_frame(conn, opcode, payload, fin=True, mask=False):
    b0 = (0x80 if fin else 0) | opcode
    length = len(payload)
    if length < 126:
        header = bytes([b0, (0x80 if mask else 0) | length])
    elif length < 65536:
        header = bytes([b0, (0x80 if mask else 0) | 126]) + struct.pack("!H", length)
    else:
        header = bytes([b0, (0x80 if mask else 0) | 127]) + struct.pack("!Q", length)
    if mask:
        key = os.urandom(4)
        payload = bytes(b ^ key[i % 4] for i, b in enumerate(payload))
        header += key
    conn.sendall(header + payload)


def handshake(conn):
    data = b""
    while b"\r\n\r\n" not in data:
        chunk = conn.recv(4096)
        if not chunk:
            raise ConnectionError("eof in handshake")
        data += chunk
    head, _, rest = data.partition(b"\r\n\r\n")
    lines = head.decode("latin-1").split("\r\n")
    headers = {}
    for line in lines[1:]:
        k, _, v = line.partition(":")
        headers[k.strip().lower()] = v.strip()
    key = headers["sec-websocket-key"]
    accept = base64.b64encode(hashlib.sha1(key.encode() + GUID).digest()).decode()
    extra = ""
    if "x-efrit-test" in headers:
        extra = "X-Efrit-Echo: " + headers["x-efrit-test"] + "\r\n"
    conn.sendall(
        (
            "HTTP/1.1 101 Switching Protocols\r\n"
            "Upgrade: websocket\r\nConnection: Upgrade\r\n"
            f"Sec-WebSocket-Accept: {accept}\r\n" + extra + "\r\n"
        ).encode()
    )
    return rest


def serve_connection(conn):
    handshake(conn)
    fragments = []
    frag_opcode = None
    expect_pong = None
    while True:
        fin, opcode, payload = read_frame(conn)
        if opcode == 0:
            fragments.append(payload)
            if not fin:
                continue
            payload = b"".join(fragments)
            opcode = frag_opcode
            fragments, frag_opcode = [], None
        elif not fin:
            fragments, frag_opcode = [payload], opcode
            continue
        if opcode == 8:
            send_frame(conn, 8, payload[:2])
            return
        if opcode == 9:
            send_frame(conn, 10, payload)
            continue
        if opcode == 10:
            send_frame(conn, 1, b"pong-ok" if payload == expect_pong else b"pong-bad")
            continue
        if opcode == 2:
            send_frame(conn, 2, payload)
            continue
        text = payload.decode("utf-8")
        if text.startswith("echo:"):
            send_frame(conn, 1, text[5:].encode())
        elif text.startswith("frag:"):
            body = text[5:].encode()
            third = max(1, len(body) // 3)
            send_frame(conn, 1, body[:third], fin=False)
            send_frame(conn, 0, body[third : 2 * third], fin=False)
            send_frame(conn, 0, body[2 * third :], fin=True)
        elif text.startswith("big:"):
            send_frame(conn, 1, b"x" * int(text[4:]))
        elif text.startswith("ping:"):
            expect_pong = text[5:].encode()
            send_frame(conn, 9, expect_pong)
        elif text.startswith("close:"):
            _, code, why = text.split(":", 2)
            send_frame(conn, 8, struct.pack("!H", int(code)) + why.encode())
            try:
                read_frame(conn)  # the client's close echo
            except ConnectionError:
                pass
            return
        elif text == "bad-mask":
            send_frame(conn, 1, b"oops", mask=True)
        elif text == "bad-utf8":
            send_frame(conn, 1, b"\xff\xfe\xfd")
        else:
            send_frame(conn, 1, payload)


def main():
    srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    srv.bind(("127.0.0.1", 0))
    srv.listen(5)
    print(srv.getsockname()[1], flush=True)
    while True:
        conn, _ = srv.accept()
        try:
            serve_connection(conn)
        except (ConnectionError, OSError, UnicodeDecodeError):
            pass
        finally:
            try:
                conn.close()
            except OSError:
                pass


if __name__ == "__main__":
    main()
