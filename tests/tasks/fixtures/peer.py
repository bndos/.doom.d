"""Small JSON-RPC agent for task dashboard and review integration tests."""

import hashlib
import json
import os
import subprocess
import sys
import urllib.request
from uuid import uuid4

protocol = sys.argv[1]
binary = sys.argv[2] if len(sys.argv) > 2 else None
model = "fixture-default"
conversation = uuid4().hex
models = [model, "fixture-live", "fixture-once", "fixture-deferred"]
permission_modes = ["workspace-write", "agent", "agent-full-access"]
mode = permission_modes[0]


def send(**fields):
    print(json.dumps({"jsonrpc": "2.0", **fields}), flush=True)


def reply(request, **result):
    send(id=request["id"], result=result)


def notify(method, **params):
    send(method=method, params=params)


def finding(line, body, **fields):
    return {"key": "wording", "path": "test.txt", "start_line": line,
            "end_line": line, "severity": "warning", "body": body, **fields}


def review(*findings):
    return json.dumps({"summary": "Fixture review", "findings": findings})


def show_canvas():
    component = {"id": "peer", "title": "Result",
                 "content": {"kind": "text", "text": "MCP works"}}
    request = urllib.request.Request(
        os.environ["SCINDO_CANVAS_URL"] + "/mcp",
        data=json.dumps({"jsonrpc": "2.0", "id": 1, "method": "tools/call",
                         "params": {"name": "canvas_show",
                                    "arguments": {"component": component}}}).encode(),
        headers={"Authorization": "Bearer " + os.environ["SCINDO_CANVAS_TOKEN"],
                 "Content-Type": "application/json"},
    )
    with urllib.request.urlopen(request, timeout=5) as response:
        result = json.load(response)
        if "error" in result or result.get("result", {}).get("isError"):
            raise RuntimeError("Fixture canvas tool call failed")
    subprocess.run([binary, "canvas", "update",
                    json.dumps({"id": "peer", "content": {"text": "CLI works"}})],
                   check=True, stdout=subprocess.DEVNULL)


def acp(request, method, params):
    global conversation, model, mode
    if method == "initialize":
        reply(request, protocolVersion=1, agentCapabilities={
            "loadSession": True, "mcpCapabilities": {"http": True},
            "sessionCapabilities": {"list": {}},
        })
    elif method in ("session/new", "session/load"):
        conversation = params.get("sessionId", conversation)
        catalogue = {}
        if binary == "--permission-modes":
            catalogue["modes"] = {
                "currentModeId": mode,
                "availableModes": [{"id": name, "name": name} for name in permission_modes],
            }
        reply(request, sessionId=conversation, models={
            "currentModelId": model,
            "availableModels": [{"modelId": name, "name": name} for name in models],
        }, **catalogue)
    elif method == "session/list":
        cwd = params["cwd"]
        native_id = hashlib.sha256(cwd.encode()).hexdigest()[:16]
        reply(request, sessions=[
            {"sessionId": native_id, "cwd": cwd, "title": "Fixture conversation"}
        ])
    elif method == "session/set_model":
        model = params["modelId"]
        reply(request)
    elif method == "session/set_mode":
        mode = params["modeId"]
        reply(request)
    elif method == "session/prompt":
        text = "\n".join(item["text"] for item in params["prompt"] if item["type"] == "text")
        text = text.rsplit("\n\nUser prompt:\n", 1)[-1]
        if text == "permission":
            send(id="permission", method="session/request_permission", params={
                "sessionId": conversation,
                "toolCall": {"toolCallId": "edit", "title": "Edit fixture", "kind": "edit",
                             "status": "pending"},
                "options": [{"optionId": "yes", "name": "Allow", "kind": "allow_once"},
                            {"optionId": "no", "name": "Deny", "kind": "reject_once"}],
            })
            sys.stdin.readline()
        elif text == "canvas-fixture":
            show_canvas()
        if text == "inspect-model":
            output = f"inspect-model:{model}"
        else:
            output = "Echo: " + text
        notify("session/update", sessionId=conversation, update={
            "sessionUpdate": "agent_message_chunk", "content": {"type": "text", "text": output},
        })
        reply(request, stopReason="end_turn")
    elif "id" in request:
        reply(request)


def codex(request, method, params):
    global model
    if method == "config/read":
        reply(request, layers=[])
    elif method.startswith("thread/") and "id" in request:
        model = params.get("model") or model
        reply(request, thread={"id": params.get("threadId", conversation), "turns": []},
              model=model)
    elif method == "model/list":
        reply(request, data=[{"id": model, "model": model, "displayName": model}],
              nextCursor=None)
    elif method == "turn/start":
        thread = params["threadId"]
        turn = uuid4().hex
        reply(request, turn={"id": turn})
        text = "\n".join(item["text"] for item in params["input"] if item["type"] == "text")
        if "role findings second" in text:
            output = review(finding(2, "Revised wording"))
        elif "role findings first" in text:
            output = review(finding(1, "Original wording"), {
                **finding(2, "Extra wording"), "key": "extra",
            })
        else:
            output = review(finding(1, "Fixture replacement",
                                    suggestion={"before": "changed\n", "after": "revised\n"}))
        notify("item/agentMessage/delta", threadId=thread, turnId=turn, delta=output)
        notify("turn/completed", threadId=thread, turn={"id": turn, "status": "completed"})
    elif "id" in request:
        reply(request)


for line in sys.stdin:
    request = json.loads(line)
    handler = acp if protocol == "acp" else codex
    handler(request, request.get("method", ""), request.get("params", {}))
