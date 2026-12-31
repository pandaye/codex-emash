"""Local JSONL Codex App Server peer."""

import json
import os
from pathlib import Path
import sys
import time


def send(**fields):
    print(json.dumps(fields), flush=True)


def notify(method, **params):
    send(method=method, params={"threadId": "saved-sid", **params})


def item(identity, kind, **fields):
    return {"id": identity, "type": kind, **fields}


thread = {"id": "saved-sid", "name": "Saved session", "cwd": str(Path.cwd()),
          "updatedAt": 1800000000, "historyMode": "paginated", "model": "recorded-model",
          "modelProvider": "openai", "reasoningEffort": "medium"}
history = [{"id": "past", "status": "completed", "items": [
    item("question", "userMessage", content=[{"type": "text", "text": "Past question"}]),
    item("reply", "agentMessage", text="Past reply"),
]}]

for line in sys.stdin:
    request = json.loads(line)
    method = request["method"]
    params = request["params"]
    assert "jsonrpc" not in request
    if method == "initialized":
        initialized = True
        continue
    if method == "initialize":
        assert params["clientInfo"]["name"] == "codex-emash"
        initialized = False
        result = {"userAgent": "test-app-server"}
    else:
        assert initialized
        if method == "account/rateLimits/read":
            snapshot = {
                "limitId": "codex", "limitName": "Codex",
                "primary": {"usedPercent": 25, "windowDurationMins": 300,
                            "resetsAt": 1800000000},
                "secondary": {"usedPercent": 0, "windowDurationMins": 10080},
            }
            result = {"rateLimits": snapshot, "rateLimitsByLimitId": {"codex": snapshot}}
        elif method == "thread/list":
            result = {"data": [thread, {**thread, "id": "old", "name": " ",
                                        "preview": "Review\n" + "任务" * 1000}]}
        elif method == "thread/read":
            assert params["threadId"] == thread["id"]
            assert not params.get("includeTurns")
            result = {"thread": {**thread, "turns": []}}
        elif method == "thread/turns/list":
            assert params["sortDirection"] == "asc"
            assert params["itemsView"] == "full"
            if params.get("cursor") == "page-2":
                result = {"data": history, "nextCursor": None}
            else:
                time.sleep(0.2)
                result = {"data": [], "nextCursor": "page-2"}
        elif method == "thread/resume":
            assert params["threadId"] == thread["id"]
            assert params["excludeTurns"] is True
            if os.environ.get("CODEX_EMASH_TEST_ACTIVE_WRITER"):
                send(id=request["id"], error={
                    "code": -32600, "message": f"thread {thread['id']} already has an active writer",
                })
                continue
            result = {
                "thread": thread,
                "model": params.get("model", "default-model"),
                "reasoningEffort": params.get("config", {}).get("model_reasoning_effort", "low"),
            }
        elif method == "config/read":
            result = {"config": {"mcp_servers": {"example": {}, "emash": {}}}}
        elif method == "mcpServerStatus/list":
            raise AssertionError("mcpServerStatus/list must not be called")
        elif method == "thread/start" and "sandbox" in params:
            assert params["sandbox"] == "read-only" and params["approvalPolicy"] == "never"
            assert params["config"]["mcp_servers"] == {"emash": {"enabled": False}}
            assert "multi_agent" not in params["config"].get("features", {})
            result = {"thread": thread, "model": params["model"], "approvalPolicy": "never",
                      "sandbox": {"type": "readOnly", "networkAccess": False}}
        elif method == "turn/start" and params.get("approvalPolicy") == "never":
            assert params["sandboxPolicy"] == {"type": "readOnly", "networkAccess": False}
            assert params["model"] == "recorded-model" and params["effort"] == "high"
            raw_text = params["input"][0]["text"]
            key = raw_text.split("</emash-delegation>\n\n", 1)[-1]
            if key in ("one", "fail", "disconnect"):
                assert raw_text.startswith("<emash-delegation ")
            send(id=request["id"], result={"turn": {"id": key}})
            if key in ("one", "fail", "disconnect"):
                rename = json.loads(next(sys.stdin))
                assert rename["method"] == "thread/name/set"
                assert rename["params"] == {"threadId": thread["id"],
                                            "name": "Review docs" if key == "one" else "review"}
                send(id=rename["id"], result={})
            if key == "disconnect":
                break
            if key == "fail":
                notify("turn/completed", turn={"id": key, "status": "failed",
                                               "error": {"message": "private error"}})
                continue
            if key == "hold":
                continue
            notify("turn/completed", turn={"id": "old", "status": "completed"})
            send(id="deny", method="item/fileChange/requestApproval",
                 params={"threadId": thread["id"], "turnId": key})
            assert json.loads(next(sys.stdin))["result"]["decision"] == "decline"
            notify("item/completed", turnId=key, item=item(key, "agentMessage", text=key))
            notify("turn/completed", turn={"id": key, "status": "completed"})
            continue
        elif method == "turn/interrupt":
            send(id=request["id"], result={})
            notify("turn/completed", turn={"id": params["turnId"], "status": "interrupted"})
            continue
        elif method == "thread/start":
            result = {"thread": {"id": "new-sid", "cwd": params["cwd"]},
                      "model": "default-model", "reasoningEffort": "low"}
        elif method == "model/list":
            result = {"data": [{"model": "recorded-model", "defaultReasoningEffort": "medium",
                                "supportedReasoningEfforts": [{"reasoningEffort": "medium"},
                                                              {"reasoningEffort": "high"}]}]}
        elif method == "turn/start":
            assert params["threadId"] == thread["id"]
            assert params["input"][0]["text"] == "Hello Codex"
            assert params["model"] == "recorded-model"
            assert params["effort"] == "high"
            assert params["approvalPolicy"] == "on-request"
            assert params["sandboxPolicy"] == {"type": "readOnly"}
            turn_id = "new-turn"
            turn = {"id": turn_id, "status": "inProgress"}
            send(id=request["id"], result={"turn": turn})
            notify("turn/started", turn=turn)
            notify("thread/name/updated", threadName="Updated Codex title")
            notify("thread/tokenUsage/updated", turnId=turn_id,
                   tokenUsage={"last": {"totalTokens": 25000}, "total": {"totalTokens": 3000000},
                               "modelContextWindow": 100000})
            for tool_id, command in [("tool-1", "Read notes.txt"), ("tool-2", "true")]:
                tool = item(tool_id, "commandExecution", command=command, status="inProgress")
                notify("item/started", turnId=turn_id, item=tool)
                if tool_id == "tool-1":
                    send(id="permission-1", method="item/commandExecution/requestApproval",
                         params={"threadId": thread["id"], "turnId": turn_id,
                                 "itemId": tool_id, "command": command})
                    reply = json.loads(next(sys.stdin))
                    assert reply == {"id": "permission-1", "result": {"decision": "decline"}}
                    tool.update(status="declined", aggregatedOutput="Tool denied")
                else:
                    tool.update(status="completed")
                notify("item/completed", turnId=turn_id, item=tool)
            for delta in ("Denied, ", "continuing."):
                notify("item/agentMessage/delta", turnId=turn_id, itemId="reply-2", delta=delta)
            notify("item/completed", turnId=turn_id,
                   item=item("reply-2", "agentMessage", text="Denied, continuing."))
            notify("turn/completed", turn={"id": turn_id, "status": "completed"})
            continue
        else:
            raise AssertionError(f"Unexpected method {method}")
    send(id=request["id"], result=result)
