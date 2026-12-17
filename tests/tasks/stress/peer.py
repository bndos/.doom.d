"""ACP peer for GUI workflow and sustained output/canvas load."""

import json
import os
import pathlib
import sys
import time
import urllib.request

session = os.environ.get("SCINDO_SESSION_ID", "catalog")
conversation = "stress-" + session
workspace = pathlib.Path.cwd()


def send(**fields):
    print(json.dumps(dict(jsonrpc="2.0", **fields)), flush=True)


def reply(request, **result):
    send(id=request["id"], result=result)


def say(text):
    send(method="session/update", params={
        "sessionId": conversation,
        "update": {"sessionUpdate": "agent_message_chunk",
                   "content": {"type": "text", "text": text}},
    })


def canvas(tool, component):
    req = urllib.request.Request(
        os.environ["SCINDO_CANVAS_URL"] + "/mcp",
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


def prompt(request):
    text = request["params"]["prompt"][0]["text"].rsplit("\n\nUser prompt:\n", 1)[-1]
    if text == "stress-daily":
        say("Waiting for permission to edit the fixture.\n")
        send(id="stress-permission", method="session/request_permission", params={
            "sessionId": conversation,
            "toolCall": {"toolCallId": "stress-edit", "title": "Edit test.txt",
                         "kind": "edit", "status": "pending"},
            "options": [{"optionId": "yes", "name": "Allow", "kind": "allow_once"},
                        {"optionId": "no", "name": "Deny", "kind": "reject_once"}],
        })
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
        reply(request, protocolVersion=1, agentCapabilities={"loadSession": True})
    elif method in ("session/new", "session/load"):
        reply(request, sessionId=conversation, models={"currentModelId": "stress",
              "availableModels": [{"modelId": name, "name": name.title()}
                                  for name in ("stress", "alternate")]})
    elif method == "session/prompt":
        prompt(request)
    elif "id" in request:
        reply(request)
