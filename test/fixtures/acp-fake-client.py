#!/usr/bin/env python3
"""A tiny ACP client (what T3 Code is to a provider) for efrit-acp's tests.

Usage: acp-fake-client.py SHIM [SHIM-ARGS...] -- SCRIPT-FILE

Starts SHIM as a subprocess (newline-delimited JSON-RPC on stdio) and
runs the steps in SCRIPT-FILE, a JSON list:
  {"call": METHOD, "params": {...}}       request, wait for the result; the
                                           result is appended to the log
  {"notify": METHOD, "params": {...}}     a notification
  {"wait": "UPDATE-KIND", "timeout": N}  wait until a session/update of that
                                           sessionUpdate kind arrived
  {"wait-request": "METHOD"}              wait until the agent sent a request
                                           of METHOD (permission, elicitation)
  {"answer": METHOD, "result": {...}}    answer the agent's last request of
                                           METHOD with RESULT
  {"sleep": SECONDS}
Placeholders: "$SESSION" in params becomes the last sessionId returned.

Everything received from the agent is written as JSON lines to the file
named by ACP_FAKE_LOG (one object per line, with "dir": "in"/"out"), so
the test reads what happened.  Exit code 0 when the script ran through,
2 on a timeout.
"""
import json
import os
import queue
import subprocess
import sys
import threading
import time


def main():
    argv = sys.argv[1:]
    sep = argv.index("--")
    shim_cmd, script_file = argv[:sep], argv[sep + 1]
    with open(script_file, encoding="utf-8") as f:
        script = json.load(f)
    log_path = os.environ.get("ACP_FAKE_LOG")
    log_file = open(log_path, "a", encoding="utf-8") if log_path else None

    def log(direction, obj):
        if log_file:
            log_file.write(json.dumps({"dir": direction, **obj}, ensure_ascii=False) + "\n")
            log_file.flush()

    proc = subprocess.Popen(shim_cmd, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=sys.stderr, text=True)
    incoming = queue.Queue()
    results = {}
    agent_requests = []      # (id, method, params) from the agent
    updates = []

    def reader():
        for line in proc.stdout:
            line = line.strip()
            if not line:
                continue
            try:
                msg = json.loads(line)
            except ValueError:
                sys.stderr.write("fake-client: bad line from agent: %r\n" % line[:200])
                continue
            log("in", msg)
            if "method" in msg:
                if msg["method"] == "session/update":
                    updates.append(msg["params"])
                if "id" in msg:
                    agent_requests.append((msg["id"], msg["method"], msg.get("params")))
            elif "id" in msg:
                results[msg["id"]] = msg
            incoming.put(msg)

    threading.Thread(target=reader, daemon=True).start()

    def send(obj):
        log("out", obj)
        proc.stdin.write(json.dumps(obj) + "\n")
        proc.stdin.flush()

    nid = 0
    session = None

    def fill(v):
        if isinstance(v, dict):
            return {k: fill(x) for k, x in v.items()}
        if isinstance(v, list):
            return [fill(x) for x in v]
        if v == "$SESSION":
            return session
        return v

    def wait_until(pred, timeout):
        deadline = time.time() + timeout
        while time.time() < deadline:
            if pred():
                return True
            try:
                incoming.get(timeout=0.1)
            except queue.Empty:
                pass
        return False

    for step in script:
        if "call" in step:
            nid += 1
            rid = nid
            send({"jsonrpc": "2.0", "id": rid, "method": step["call"], "params": fill(step.get("params") or {})})
            if not wait_until(lambda: rid in results, step.get("timeout", 30)):
                sys.stderr.write("fake-client: no result for %s\n" % step["call"])
                proc.kill()
                return 2
            res = results[rid].get("result") or {}
            if isinstance(res, dict) and "sessionId" in res:
                session = res["sessionId"]
        elif "notify" in step:
            send({"jsonrpc": "2.0", "method": step["notify"], "params": fill(step.get("params") or {})})
        elif "wait" in step:
            kind = step["wait"]
            if not wait_until(lambda: any(u.get("update", {}).get("sessionUpdate") == kind for u in updates),
                              step.get("timeout", 30)):
                sys.stderr.write("fake-client: no %s update\n" % kind)
                proc.kill()
                return 2
        elif "wait-request" in step:
            m = step["wait-request"]
            if not wait_until(lambda: any(r[1] == m for r in agent_requests), step.get("timeout", 30)):
                sys.stderr.write("fake-client: no %s request from the agent\n" % m)
                proc.kill()
                return 2
        elif "answer" in step:
            m = step["answer"]
            req = [r for r in agent_requests if r[1] == m][-1]
            send({"jsonrpc": "2.0", "id": req[0], "result": step["result"]})
        elif "sleep" in step:
            time.sleep(step["sleep"])
    proc.stdin.close()
    try:
        proc.wait(timeout=10)
    except subprocess.TimeoutExpired:
        proc.kill()
    return 0


if __name__ == "__main__":
    sys.exit(main())
