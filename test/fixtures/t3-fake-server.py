#!/usr/bin/env python3
"""A fake T3 Code environment for efrit-t3's tests.  Standard library only.

HTTP (same port):
  POST /oauth/token                 form body; subject_token "GOODPAIR" → Bearer token
                                    "T3TOKEN", scope "orchestration:read orchestration:operate";
                                    anything else → 401 JSON error
  POST /api/auth/websocket-ticket/rpc   Authorization: Bearer T3TOKEN → {"ticket":"TICKET1",…};
                                    otherwise 401
  GET  /ws?wsTicket=TICKET1&orchestrationProtocol=2   WebSocket upgrade; a wrong ticket is 401,
                                    a missing/other protocol is 426

RPC over the socket, one JSON object per text frame:
  Request orchestration.subscribeShell    → Chunk snapshot (two threads), then on command
                                             a Chunk thread.updated; Exit on Interrupt
  Request orchestration.subscribeThread   → Chunk snapshot (projection with one pending
                                             approval), Chunk synchronized; later events
  Request orchestration.dispatchCommand   → records the command; Exit Success {sequence};
                                             runtime-request.respond also sends a
                                             runtime-request.updated event (resolved) and a
                                             thread.updated to shell subscribers;
                                             message.dispatch sends a user_message turn-item
                                             event and a run.created; an unknown type → Exit
                                             Failure with an error cause
  Request orchestration.getThreadTitles   → Exit Success {id: title}
  Request anything else                   → Exit Failure
  Every Chunk expects an Ack (counted; the server stops sending after 8 unacked and
  resumes on Ack).  Pong every 2 s.  A text frame "__dump__" answers with a JSON
  summary of what the server saw (commands, acks) — for the tests only.
The port is printed on stdout once listening.
"""
import base64
import hashlib
import json
import os
import socket
import struct
import sys
import threading
import time
import urllib.parse

GUID = b"258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
TOKEN = "T3TOKEN"
TICKET = "TICKET1"

THREAD_A = "thread-a"
THREAD_B = "thread-b"

shell_snapshot = {
    "schemaVersion": 1,
    "snapshotSequence": 10,
    "projects": [{"id": "proj-1", "title": "demo project", "workspaceRoot": "/srv/demo"}],
    "threads": [
        {
            "id": THREAD_A,
            "projectId": "proj-1",
            "title": "Fix the flaky test",
            "status": "waiting",
            "activeRunId": "run-1",
            "latestRunId": "run-1",
            "pendingRuntimeRequest": {"id": "req-1", "kind": "command", "createdAt": "2026-11-29T20:00:00Z", "blocking": True},
        },
        {
            "id": THREAD_B,
            "projectId": "proj-1",
            "title": "Write release notes",
            "status": "idle",
            "activeRunId": None,
            "latestRunId": "run-0",
            "pendingRuntimeRequest": None,
        },
    ],
    "archivedThreads": [],
}

projection_a = {
    "thread": {"id": THREAD_A, "projectId": "proj-1", "title": "Fix the flaky test", "runtimeMode": "approval-required", "interactionMode": "default", "branch": "main"},
    "runs": [{"id": "run-1", "threadId": THREAD_A, "ordinal": 1, "userMessageId": "msg-1", "status": "waiting"}],
    "runtimeRequests": [
        {"id": "req-1", "nodeId": "node-1", "providerTurnId": "pt-1", "kind": "command", "status": "pending",
         "responseCapability": {"type": "live"}, "createdAt": "2026-11-29T20:00:00Z"}
    ],
    "messages": [],
    "turnItems": [],
    "visibleTurnItems": [
        {"position": 0, "visibility": "local", "sourceThreadId": THREAD_A, "sourceItemId": "ti-1",
         "item": {"type": "user_message", "id": "ti-1", "threadId": THREAD_A, "runId": "run-1", "ordinal": 0,
                  "status": "completed", "messageId": "msg-1", "text": "please fix test_foo"}},
        {"position": 1, "visibility": "local", "sourceThreadId": THREAD_A, "sourceItemId": "ti-2",
         "item": {"type": "assistant_message", "id": "ti-2", "threadId": THREAD_A, "runId": "run-1", "ordinal": 1,
                  "status": "completed", "messageId": "msg-2", "text": "I will run the suite first.", "streaming": False}},
        {"position": 2, "visibility": "local", "sourceThreadId": THREAD_A, "sourceItemId": "ti-3",
         "item": {"type": "command_execution", "id": "ti-3", "threadId": THREAD_A, "runId": "run-1", "ordinal": 2,
                  "status": "completed", "title": "pytest -x", "input": "pytest -x", "output": "1 failed", "exitCode": 1}},
        {"position": 3, "visibility": "local", "sourceThreadId": THREAD_A, "sourceItemId": "ti-4",
         "item": {"type": "approval_request", "id": "ti-4", "threadId": THREAD_A, "runId": "run-1", "ordinal": 3,
                  "status": "waiting", "requestId": "req-1", "requestKind": "command",
                  "prompt": "Run `rm -rf build && make`?", "reason": "rebuild from scratch",
                  "options": [{"decision": "accept", "label": "Allow once"},
                              {"decision": "acceptForSession", "label": "Allow for this session"},
                              {"decision": "decline", "label": "Deny"}]}},
    ],
    "updatedAt": "2026-11-29T20:00:01Z",
}

state = {"commands": [], "acks": 0, "shell_subs": [], "thread_subs": {}, "seq": 100}
lock = threading.Lock()


# ---------- WebSocket plumbing ----------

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
    return fin, opcode, payload


def send_frame(conn, opcode, payload):
    b0 = 0x80 | opcode
    length = len(payload)
    if length < 126:
        header = bytes([b0, length])
    elif length < 65536:
        header = bytes([b0, 126]) + struct.pack("!H", length)
    else:
        header = bytes([b0, 127]) + struct.pack("!Q", length)
    with lock:
        conn.sendall(header + payload)


def send_json(conn, obj):
    send_frame(conn, 1, json.dumps(obj).encode())


# ---------- HTTP ----------

def read_http(conn):
    data = b""
    while b"\r\n\r\n" not in data:
        chunk = conn.recv(65536)
        if not chunk:
            raise ConnectionError("eof")
        data += chunk
    head, _, body = data.partition(b"\r\n\r\n")
    lines = head.decode("latin-1").split("\r\n")
    method, target, _ = lines[0].split(" ", 2)
    headers = {}
    for line in lines[1:]:
        k, _, v = line.partition(":")
        headers[k.strip().lower()] = v.strip()
    n = int(headers.get("content-length", "0"))
    while len(body) < n:
        chunk = conn.recv(n - len(body))
        if not chunk:
            break
        body += chunk
    return method, target, headers, body


def respond(conn, status, obj, extra=""):
    body = json.dumps(obj).encode()
    conn.sendall(
        (f"HTTP/1.1 {status}\r\nContent-Type: application/json\r\nContent-Length: {len(body)}\r\n" + extra + "Connection: close\r\n\r\n").encode()
        + body
    )


# ---------- RPC ----------

def rpc_session(conn):
    acked = threading.Event()
    acked.set()
    pending_unacked = {"n": 0}

    def chunk(request_id, values):
        # window of 8: stall when full until an Ack comes
        while pending_unacked["n"] >= 8:
            acked.clear()
            acked.wait(5)
        pending_unacked["n"] += 1
        send_json(conn, {"_tag": "Chunk", "requestId": request_id, "values": values})

    def exit_ok(request_id, value):
        send_json(conn, {"_tag": "Exit", "requestId": request_id, "exit": {"_tag": "Success", "value": value}})

    def exit_fail(request_id, message, tag="OrchestrationV2DispatchCommandError"):
        send_json(conn, {"_tag": "Exit", "requestId": request_id,
                         "exit": {"_tag": "Failure", "cause": [{"_tag": "Fail", "error": {"_tag": tag, "message": message}}]}})

    stop = threading.Event()

    def heartbeat():
        while not stop.is_set():
            time.sleep(2)
            try:
                send_json(conn, {"_tag": "Pong"})
            except OSError:
                return

    threading.Thread(target=heartbeat, daemon=True).start()
    try:
        while True:
            fin, opcode, payload = read_frame(conn)
            if opcode == 8:
                send_frame(conn, 8, payload[:2])
                return
            if opcode == 9:
                send_frame(conn, 10, payload)
                continue
            if opcode != 1:
                continue
            text = payload.decode("utf-8")
            if text == "__dump__":
                send_json(conn, {"_tag": "Dump", "commands": state["commands"], "acks": state["acks"]})
                continue
            msg = json.loads(text)
            tag = msg.get("_tag")
            if tag == "Ack":
                state["acks"] += 1
                pending_unacked["n"] = max(0, pending_unacked["n"] - 1)
                acked.set()
                continue
            if tag == "Interrupt":
                rid = msg["requestId"]
                if rid in state["shell_subs"]:
                    state["shell_subs"].remove(rid)
                state["thread_subs"].pop(rid, None)
                send_json(conn, {"_tag": "Exit", "requestId": rid, "exit": {"_tag": "Failure", "cause": [{"_tag": "Interrupt", "fiberId": None}]}})
                continue
            if tag != "Request":
                continue
            rid = msg["id"]
            method = msg["tag"]
            p = msg.get("payload") or {}
            if method == "orchestration.subscribeShell":
                state["shell_subs"].append(rid)
                chunk(rid, [{"kind": "snapshot", "snapshot": shell_snapshot}, {"kind": "synchronized"}])
            elif method == "orchestration.subscribeThread":
                tid = p.get("threadId")
                if tid != THREAD_A:
                    exit_fail(rid, f"no thread {tid}", "OrchestrationV2ThreadNotFound")
                    continue
                state["thread_subs"][rid] = tid
                after = p.get("afterSequence")
                if after:
                    # a resume: no snapshot, events only
                    chunk(rid, [{"kind": "synchronized"}])
                else:
                    chunk(rid, [{"kind": "snapshot", "snapshotSequence": 100, "projection": projection_a}, {"kind": "synchronized"}])
            elif method == "orchestration.getThreadTitles":
                exit_ok(rid, {THREAD_A: "Fix the flaky test", THREAD_B: "Write release notes"})
            elif method == "orchestration.dispatchCommand":
                state["commands"].append(p)
                ctype = p.get("type")
                state["seq"] += 1
                seq = state["seq"]
                if ctype == "runtime-request.respond":
                    exit_ok(rid, {"sequence": seq})
                    ev = {"id": f"ev-{seq}", "threadId": p["threadId"], "occurredAt": "2026-11-29T20:01:00Z",
                          "type": "runtime-request.updated",
                          "payload": {"id": p["requestId"], "nodeId": "node-1", "providerTurnId": "pt-1", "kind": "command",
                                      "status": "resolved", "decision": p.get("decision"), "responseCapability": {"type": "live"},
                                      "createdAt": "2026-11-29T20:00:00Z", "resolvedAt": "2026-11-29T20:01:00Z"}}
                    for sub in list(state["thread_subs"]):
                        chunk(sub, [{"kind": "event", "sequence": seq, "event": ev}])
                    for sub in list(state["shell_subs"]):
                        t = dict(shell_snapshot["threads"][0])
                        t["status"] = "running"
                        t["pendingRuntimeRequest"] = None
                        chunk(sub, [{"kind": "thread.updated", "sequence": seq, "location": "active", "thread": t}])
                elif ctype == "message.dispatch":
                    exit_ok(rid, {"sequence": seq})
                    ev = {"id": f"ev-{seq}", "threadId": p["threadId"], "occurredAt": "2026-11-29T20:02:00Z",
                          "type": "turn-item.updated",
                          "payload": {"type": "user_message", "id": f"ti-m-{seq}", "threadId": p["threadId"], "runId": "run-2",
                                      "ordinal": 10, "status": "completed", "messageId": p["messageId"], "text": p["text"]}}
                    for sub in list(state["thread_subs"]):
                        chunk(sub, [{"kind": "event", "sequence": seq, "event": ev}])
                elif ctype == "run.interrupt":
                    exit_ok(rid, {"sequence": seq})
                    ev = {"id": f"ev-{seq}", "threadId": p["threadId"], "occurredAt": "2026-11-29T20:03:00Z",
                          "type": "run.updated",
                          "payload": {"id": p["runId"], "threadId": p["threadId"], "ordinal": 1, "userMessageId": "msg-1", "status": "interrupted"}}
                    for sub in list(state["thread_subs"]):
                        chunk(sub, [{"kind": "event", "sequence": seq, "event": ev}])
                else:
                    exit_fail(rid, f"unknown command {ctype}")
            else:
                exit_fail(rid, f"unknown method {method}", "RpcMethodNotFound")
    finally:
        stop.set()


# ---------- connection dispatch ----------

def handle(conn):
    try:
        method, target, headers, body = read_http(conn)
        path, _, query = target.partition("?")
        params = urllib.parse.parse_qs(query)
        if path == "/oauth/token" and method == "POST":
            form = urllib.parse.parse_qs(body.decode())
            if (headers.get("content-type", "").startswith("application/x-www-form-urlencoded")
                    and form.get("grant_type") == ["urn:ietf:params:oauth:grant-type:token-exchange"]
                    and form.get("subject_token") == ["GOODPAIR"]):
                respond(conn, "200 OK", {"access_token": TOKEN, "issued_token_type": "urn:ietf:params:oauth:token-type:access_token",
                                         "token_type": "Bearer", "expires_in": 3600,
                                         "scope": "orchestration:read orchestration:operate"})
            else:
                respond(conn, "401 Unauthorized", {"error": "invalid_grant"})
            return
        if path in ("/api/auth/websocket-ticket/rpc", "/api/auth/websocket-ticket") and method == "POST":
            if headers.get("authorization") == f"Bearer {TOKEN}":
                respond(conn, "200 OK", {"ticket": TICKET, "expiresAt": "2026-11-29T20:10:00Z"})
            else:
                respond(conn, "401 Unauthorized", {"error": "unauthenticated"})
            return
        if path == "/ws":
            if params.get("orchestrationProtocol") != ["2"]:
                respond(conn, "426 Upgrade Required", {"code": "orchestration_protocol_incompatible"})
                return
            if params.get("wsTicket") != [TICKET]:
                respond(conn, "401 Unauthorized", {"error": "bad_ticket"})
                return
            key = headers["sec-websocket-key"]
            accept = base64.b64encode(hashlib.sha1(key.encode() + GUID).digest()).decode()
            conn.sendall(("HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
                          f"Sec-WebSocket-Accept: {accept}\r\n\r\n").encode())
            rpc_session(conn)
            return
        respond(conn, "404 Not Found", {"error": "no such route"})
    except (ConnectionError, OSError, KeyError, ValueError, UnicodeDecodeError):
        pass
    finally:
        try:
            conn.close()
        except OSError:
            pass


def main():
    srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    srv.bind(("127.0.0.1", 0))
    srv.listen(8)
    print(srv.getsockname()[1], flush=True)
    while True:
        conn, _ = srv.accept()
        threading.Thread(target=handle, args=(conn,), daemon=True).start()


if __name__ == "__main__":
    main()
