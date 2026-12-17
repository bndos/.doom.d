"""Deterministic ACP peer for workflow, load, and fault regressions."""

import argparse
import json
import os
import pathlib
import signal
import subprocess
import sys
import time
import urllib.parse
import urllib.request

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--markers", type=pathlib.Path)
parser.add_argument("--gate-start", action="store_true")
parser.add_argument("--unknown-selection", action="store_true")
parser.add_argument("--grandchild", action="store_true")
parser.add_argument("--reap-with", type=pathlib.Path, metavar="PS")
options = parser.parse_args()

if options.reap_with:
    peer = str(pathlib.Path(__file__).resolve())
    marker_arg = f" --markers {options.markers}"
    entries = subprocess.check_output([str(options.reap_with), "-ax", "-o", "pid=,args="],
                                      text=True, timeout=5)
    for line in entries.splitlines():
        pid, args = line.strip().split(maxsplit=1)
        if f" {peer} " in args and marker_arg in args and " --reap-with " not in args:
            try:
                os.kill(int(pid), signal.SIGKILL)
            except ProcessLookupError:
                pass
    sys.exit(0)

# A last-resort bound even if the daemon under test fails to reap a process.
FAILSAFE = 45
if options.grandchild:
    time.sleep(FAILSAFE)
    sys.exit(0)

session = os.environ.get("SCINDO_SESSION_ID", "catalog")
conversation = "stress-" + session
workspace = pathlib.Path.cwd()
ignore_eof = False


def mark(stage, **fields):
    if options.markers and session != "catalog":
        marker = options.markers / f"{session}.{stage}"
        temporary = marker.with_suffix(".tmp")
        temporary.write_text(json.dumps({"pid": os.getpid(), **fields}))
        temporary.replace(marker)


def send(**fields):
    print(json.dumps(dict(jsonrpc="2.0", **fields)), flush=True)


def reply(request, **result):
    send(id=request["id"], result=result)


def update(update_type, *, identity=conversation, **fields):
    send(method="session/update", params={
        "sessionId": identity,
        "update": {"sessionUpdate": update_type, **fields},
    })


def say(text):
    update("agent_message_chunk", content={"type": "text", "text": text})


def permission():
    send(id="stress-permission", method="session/request_permission", params={
        "sessionId": conversation,
        "toolCall": {"toolCallId": "stress-edit", "title": "Edit test.txt",
                     "kind": "edit", "status": "pending"},
        "options": [{"optionId": "yes", "name": "Allow", "kind": "allow_once"},
                    {"optionId": "no", "name": "Deny", "kind": "reject_once"}],
    })


def canvas(tool, component):
    endpoint = os.environ["SCINDO_CANVAS_URL"]
    address = urllib.parse.urlsplit(endpoint)
    if address.scheme != "http" or address.hostname != "127.0.0.1" or address.port == 7358:
        raise RuntimeError("The mock requires a private loopback canvas")
    req = urllib.request.Request(
        endpoint + "/mcp",
        data=json.dumps({"jsonrpc": "2.0", "id": 1, "method": "tools/call",
                         "params": {"name": tool, "arguments": {"component": component}}}).encode(),
        headers={"Authorization": "Bearer " + os.environ["SCINDO_CANVAS_TOKEN"],
                 "Content-Type": "application/json"},
    )
    with urllib.request.urlopen(req, timeout=8) as response:
        result = json.load(response)
        if "error" in result or result.get("result", {}).get("isError"):
            raise RuntimeError("Canvas request failed")


def progress(completed, total):
    canvas("canvas_show", {"id": "progress", "title": "Worker progress",
                           "content": {"kind": "progress", "completed": completed,
                                       "total": total, "detail": "Processing fixture updates"}})


def fault(name, request):
    global ignore_eof
    if name == "ignore-eof":
        ignore_eof = True
        say("Ignoring stdin closure after this turn")
    elif name == "grandchild":
        # Inherit stdout deliberately. EOF alone cannot detect the parent exit.
        child = subprocess.Popen([sys.executable, __file__, "--grandchild",
                                  "--markers", str(options.markers)], stdin=subprocess.DEVNULL)
        mark("grandchild", child=child.pid)
        os._exit(17)
    elif name == "crash":
        say("Partial turn before the crash")
        os._exit(37)
    elif name == "hang":
        time.sleep(FAILSAFE)
        return
    elif name == "malformed":
        print('{"jsonrpc":"2.0","result":', flush=True)
        return
    elif name == "out-of-order":
        send(id=request["id"] - 1, error={"code": -32000, "message": "Stale response"})
        update("agent_message_chunk", identity="another-session",
               content={"type": "text", "text": "Wrong session"})
        say("Correct response follows")
    elif name == "large-output":
        for _ in range(32):
            say("x" * 32768)
        say("Large output finished")
    elif name == "oversized-output":
        say("x" * (4 * 1024 * 1024))
    elif name in ("large-tool-call", "oversized-tool-call"):
        length = 512 * 1024 if name == "large-tool-call" else 4 * 1024 * 1024
        update("tool_call", toolCallId="large-tool", title="Large tool call",
               kind="read", status="completed", rawInput={"preview": "x" * length})
    elif name == "permission-exit":
        progress(1, 2)
        canvas("canvas_ask", {"id": "orphan", "title": "Orphaned confirmation",
                              "content": {"kind": "confirm", "prompt": "Continue?"}})
        permission()
        os._exit(38)
    else:
        raise ValueError(f"Unknown fixture fault: {name}")
    reply(request, stopReason="end_turn")


def prompt(request):
    text = request["params"]["prompt"][0]["text"].rsplit("\n\nUser prompt:\n", 1)[-1]
    if text.startswith("fault:"):
        name = text.removeprefix("fault:")
        mark("turn", fault=name)
        fault(name, request)
        return
    if text == "stress-daily":
        say("Waiting for permission to edit the fixture.\n")
        permission()
        answer = json.loads(sys.stdin.readline())
        if answer.get("result", {}).get("outcome", {}).get("optionId") == "yes":
            (workspace / "test.txt").write_text("changed\n")
            progress(1, 2)
            canvas("canvas_ask", {"id": "continue", "title": "Review fixture",
                                  "content": {"kind": "confirm", "prompt": "Continue checking test.txt?"}})
            say("Fixture edited.\n")
    elif text.startswith("stress-stream "):
        total = int(text.split()[1])
        for index in range(total):
            say(f"Update {index + 1} of {total}\n")
            progress(index + 1, total)
            time.sleep(0.35)
    else:
        say("Echo: " + text)
    reply(request, stopReason="end_turn")


for line in sys.stdin:
    request = json.loads(line)
    method = request.get("method")
    if method == "initialize":
        mark("initialize")
        if options.gate_start and session != "catalog":
            gate = options.markers / f"{session}.start"
            deadline = time.monotonic() + FAILSAFE
            while not gate.exists():
                if time.monotonic() >= deadline:
                    sys.exit("fixture startup gate was not released")
                time.sleep(0.02)
        reply(request, protocolVersion=1, agentCapabilities={"loadSession": True})
    elif method in ("session/new", "session/load"):
        reply(request, sessionId=request["params"].get("sessionId", conversation),
              models={"currentModelId": "unlisted-model" if options.unknown_selection else "stress",
                      "availableModels": [{"modelId": name, "name": name.title()}
                                          for name in ("stress", "alternate")]},
              modes={"currentModeId": "unlisted-mode" if options.unknown_selection else "normal",
                     "availableModes": [{"id": "normal", "name": "Normal"}]})
    elif method == "session/prompt":
        prompt(request)
    elif "id" in request:
        reply(request)

if ignore_eof:
    mark("eof")
    time.sleep(FAILSAFE)
