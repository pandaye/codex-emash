"""Local ACP v1 test peer for the Emacs integration."""

import json
import sys
import time
from pathlib import Path


MODE_OPTION = {
    "id": "mode", "name": "Mode", "category": "mode", "type": "select",
    "currentValue": "read-only",
    "options": [{"group": "presets", "name": "Presets", "options": [
        {"value": "read-only", "name": "Read Only"},
        {"value": "workspace-write", "name": "Workspace Write"},
    ]}],
}
MODEL_OPTION = {
    "id": "model", "name": "Model", "category": "model", "type": "select",
    "currentValue": "test-model",
    "options": [{"value": "test-model", "name": "Test GPT"}],
}
EFFORT_OPTION = {
    "id": "reasoning_effort", "name": "Reasoning effort",
    "category": "thought_level", "type": "select", "currentValue": "medium",
    "options": [{"value": "medium", "name": "Medium"}, {"value": "high", "name": "High"}],
}


def send(**fields):
    print(json.dumps({"jsonrpc": "2.0", **fields}), flush=True)


def update(session_id, update_kind, **fields):
    send(method="session/update", params={
        "sessionId": session_id,
        "update": {"sessionUpdate": update_kind, **fields},
    })


def chunk(session_id, speaker, text):
    update(session_id, f"{speaker}_message_chunk", content={"type": "text", "text": text})


for line in sys.stdin:
    request = json.loads(line)
    method = request.get("method")
    params = request.get("params", {})
    if method == "initialized":
        initialized = True
        continue
    request_id = request["id"]
    if method == "initialize" and "protocolVersion" not in params:
        assert params["clientInfo"]["name"] == "codex-emash"
        initialized = False
        result = {"userAgent": "test-app-server", "codexHome": str(Path.cwd()),
                  "platformFamily": "unix", "platformOs": "linux"}
    elif method == "account/rateLimits/read":
        assert initialized
        snapshot = {
            "limitId": "codex", "limitName": "Codex",
            "primary": {"usedPercent": 25, "windowDurationMins": 300, "resetsAt": 1800000000},
            "secondary": {"usedPercent": 0, "windowDurationMins": 10080, "resetsAt": None},
            "credits": None,
        }
        result = {"rateLimits": snapshot, "rateLimitsByLimitId": {"codex": snapshot}}
    elif method == "initialize":
        assert params["protocolVersion"] == 1
        result = {"protocolVersion": 1, "agentCapabilities": {
            "loadSession": True, "sessionCapabilities": {"list": {}},
        }}
    elif method == "session/list":
        result = {"sessions": [{"sessionId": "saved-sid", "title": "Saved session",
                                "cwd": str(Path.cwd()), "updatedAt": None}]}
    elif method == "session/load":
        assert params["sessionId"] == "saved-sid"
        assert Path(params["cwd"]) == Path.cwd()
        assert params["mcpServers"] == []
        chunk("saved-sid", "user", "Past question")
        update("saved-sid", "available_commands_update",
               availableCommands=[{"name": "replay-check", "description": "Loading"}])
        time.sleep(0.2)
        chunk("saved-sid", "agent", "Past reply")
        result = {"configOptions": [MODE_OPTION, MODEL_OPTION, EFFORT_OPTION]}
    elif method == "session/close":
        assert params["sessionId"] == "saved-sid"
        result = {}
    elif method == "session/new":
        assert Path(params["cwd"]) == Path.cwd()
        assert params["mcpServers"] == []
        result = {"sessionId": "new-sid"}
    elif method == "session/set_config_option":
        assert params == {"sessionId": "saved-sid", "configId": "mode",
                          "value": "workspace-write"}
        mode = {**MODE_OPTION, "currentValue": "workspace-write"}
        result = {"configOptions": [mode, MODEL_OPTION, EFFORT_OPTION]}
        update("saved-sid", "agent_message_chunk",
               content={"type": "text", "text": "Mode selected"})
    elif method == "session/prompt":
        assert params["sessionId"] == "saved-sid"
        assert params["prompt"] == [{"type": "text", "text": "Hello Codex"}]
        chunk("saved-sid", "user", "Hello Codex")
        update("saved-sid", "session_info_update", title="Updated Codex title")
        send(id="permission-1", method="session/request_permission", params={
            "sessionId": "saved-sid",
            "toolCall": {"toolCallId": "tool-1", "title": "Test action", "kind": "execute"},
            "options": [
                {"optionId": "allow", "name": "Allow", "kind": "allow_once"},
                {"optionId": "reject", "name": "Reject", "kind": "reject_once"},
            ],
        })
        reply = json.loads(next(sys.stdin))
        assert reply["id"] == "permission-1"
        assert reply["result"]["outcome"] == {"outcome": "selected", "optionId": "reject"}
        update("saved-sid", "tool_call", toolCallId="tool-1", title="Test action",
               kind="execute", status="pending")
        update("saved-sid", "tool_call_update", toolCallId="tool-1", status="failed",
               content=[{"type": "content", "content": {"type": "text", "text": "Tool denied"}}])
        update("saved-sid", "tool_call", toolCallId="tool-2", kind="execute",
               title="Run a quiet command", status="in_progress",
               rawInput={"command": "true", "cwd": str(Path.cwd())}, locations=[],
               content=[{"type": "terminal", "terminalId": "tool-2"}])
        update("saved-sid", "tool_call_update", toolCallId="tool-2", status="completed",
               rawOutput={"exit_code": 0})
        update("saved-sid", "tool_call", toolCallId="tool-3", kind="read",
               title="Read notes.txt", status="in_progress",
               locations=[{"path": "notes.txt"}])
        update("saved-sid", "tool_call_update", toolCallId="tool-3", status="completed")
        chunk("saved-sid", "agent", "Denied, ")
        chunk("saved-sid", "agent", "continuing.")
        result = {"stopReason": "end_turn"}
    else:
        raise AssertionError(method)
    send(id=request_id, result=result)
    if method == "session/set_config_option":
        update("saved-sid", "config_option_update",
               configOptions=[mode, MODEL_OPTION, {**EFFORT_OPTION, "currentValue": "high"}])
