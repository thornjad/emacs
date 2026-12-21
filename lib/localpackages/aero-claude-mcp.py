#!/usr/bin/env python3
"""Minimal stdio MCP server for Claude Code sessions launched by aero-claude.

Exposes one tool, set_session_title, which tells the running Emacs (via
emacsclient) to title the session whose id is in CLAUDE_EMACS_ID. Standard
library only.

Run as `aero-claude-mcp.py rebind` it is instead the SessionStart hook that
aero-claude installs for /clear. /clear starts a new session id inside the same
process, so the hook reads the new session_id from stdin and calls
`aero/claude-rebind` to repoint the Emacs buffer at it. If Emacs answers with
a naming prompt (the session was launched without one), the hook returns it as
additional context so Claude titles the new session. It never fails loudly: a
hook error would only add noise to the session.
"""
import json
import os
import subprocess
import sys

TOOL = {
    "name": "set_session_title",
    "description": (
        "Set the title of this Claude Code session, shown in Emacs. Call it "
        "after the first reply, and again only when the session's task has "
        "clearly changed."
    ),
    "inputSchema": {
        "type": "object",
        "properties": {
            "title": {
                "type": "string",
                "description": "3 to 6 words naming the task, no trailing punctuation.",
            }
        },
        "required": ["title"],
    },
}


def send(obj):
    sys.stdout.write(json.dumps(obj) + "\n")
    sys.stdout.flush()


def elisp_string(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def set_title(title):
    session_id = os.environ.get("CLAUDE_EMACS_ID")
    if not session_id:
        return False, "CLAUDE_EMACS_ID is not set; this session was not launched from Emacs"
    title = " ".join(str(title).split())[:80]
    if not title:
        return False, "title is empty"
    expr = "(aero/claude-set-title %s %s)" % (elisp_string(session_id), elisp_string(title))
    try:
        proc = subprocess.run(
            ["emacsclient", "-e", expr], capture_output=True, text=True, timeout=10
        )
    except (OSError, subprocess.TimeoutExpired) as err:
        return False, "emacsclient failed: %s" % err
    if proc.returncode != 0:
        return False, "emacsclient error: %s" % (proc.stderr.strip() or proc.stdout.strip())
    return True, "Session titled: %s" % title


def handle(msg):
    method = msg.get("method")
    msg_id = msg.get("id")
    if method == "initialize":
        version = (msg.get("params") or {}).get("protocolVersion", "2025-03-26")
        send({
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": {
                "protocolVersion": version,
                "capabilities": {"tools": {}},
                "serverInfo": {"name": "aero", "version": "1.0.0"},
            },
        })
    elif method == "tools/list":
        send({"jsonrpc": "2.0", "id": msg_id, "result": {"tools": [TOOL]}})
    elif method == "tools/call":
        params = msg.get("params") or {}
        if params.get("name") != TOOL["name"]:
            send({"jsonrpc": "2.0", "id": msg_id,
                  "error": {"code": -32602, "message": "unknown tool"}})
            return
        ok, text = set_title((params.get("arguments") or {}).get("title", ""))
        send({
            "jsonrpc": "2.0",
            "id": msg_id,
            "result": {"content": [{"type": "text", "text": text}], "isError": not ok},
        })
    elif method == "ping":
        send({"jsonrpc": "2.0", "id": msg_id, "result": {}})
    elif msg_id is not None:
        send({"jsonrpc": "2.0", "id": msg_id,
              "error": {"code": -32601, "message": "method not found"}})


def rebind():
    """SessionStart hook for /clear: repoint the Emacs buffer at the new session."""
    try:
        payload = json.load(sys.stdin)
    except (json.JSONDecodeError, ValueError):
        return
    launch_id = os.environ.get("CLAUDE_EMACS_ID")
    new_id = payload.get("session_id")
    if payload.get("source") != "clear" or not launch_id or not new_id:
        return
    expr = "(aero/claude-rebind %s %s)" % (elisp_string(launch_id), elisp_string(new_id))
    try:
        proc = subprocess.run(
            ["emacsclient", "-e", expr], capture_output=True, text=True, timeout=10
        )
    except (OSError, subprocess.TimeoutExpired):
        return
    out = proc.stdout.strip()
    if proc.returncode != 0 or not out.startswith('"'):
        return
    try:
        prompt = json.loads(out)
    except ValueError:
        return
    send({"hookSpecificOutput": {"hookEventName": "SessionStart",
                                 "additionalContext": prompt}})


def prompt():
    """UserPromptSubmit hook: give an untitled session a title from its prompt."""
    try:
        payload = json.load(sys.stdin)
    except (json.JSONDecodeError, ValueError):
        return
    launch_id = os.environ.get("CLAUDE_EMACS_ID")
    text = payload.get("prompt")
    if not launch_id or not isinstance(text, str) or not text.strip():
        return
    expr = "(aero/claude-prompt-title %s %s)" % (elisp_string(launch_id), elisp_string(text[:400]))
    try:
        subprocess.run(["emacsclient", "-e", expr], capture_output=True, timeout=10)
    except (OSError, subprocess.TimeoutExpired):
        pass


def main():
    if sys.argv[1:] == ["rebind"]:
        rebind()
        return
    if sys.argv[1:] == ["prompt"]:
        prompt()
        return
    for line in sys.stdin:
        line = line.strip()
        if not line:
            continue
        try:
            handle(json.loads(line))
        except json.JSONDecodeError:
            continue


if __name__ == "__main__":
    main()
