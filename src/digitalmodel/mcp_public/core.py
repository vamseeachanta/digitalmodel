"""Tool registry, refusal handling and the response envelope.

No MCP SDK import here: the core runs and is tested with digitalmodel alone.
Behaviour follows aceengineer-website mcp-server/server.js so
golden cases and clients see the same results during migration.
"""

from __future__ import annotations

import hashlib
import json
import math
import os
import re
from decimal import Decimal
from typing import Any

from digitalmodel.mcp_public.tools import TOOLS
from digitalmodel.mcp_public.tools._common import RefusedInput
from digitalmodel.mcp_public.validate import validate

NOTICE = "Screening result. Verify with a qualified engineer before use."
SERVER_NAME = "aceengineer"
SERVER_TITLE = "AceEngineer engineering tools"
SERVER_VERSION = "2.0.0a1"
WEBSITE_URL = "https://www.aceengineer.com/mcp/"
REPO = "https://github.com/vamseeachanta/digitalmodel"
UNCOMPLETED = "The calculation could not be completed for these inputs."
INSTRUCTIONS = (
    "Read-only engineering screening tools from AceEngineer, calculated by the digitalmodel "
    "library. Ask the user for a missing input. Do not guess it. Report the warnings, "
    "assumptions and method references with the numbers. "
    f'Show this notice word for word: "{NOTICE}"'
)

TOOL_BY_NAME = {tool.SPEC["name"]: tool for tool in TOOLS}


# ---------------------------------------------------------------------------
# Input hash: sha256 of canonical JSON, byte-identical to the Node server
# (sorted keys, no spaces, numbers formatted as JavaScript Number#toString).
# ---------------------------------------------------------------------------


def _js_number(value: float | int) -> str:
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, int):
        value = float(value) if abs(value) >= 2**53 else value
        if isinstance(value, int):
            return str(value)
    if value == 0:
        return "0"
    sign, digits, exponent = Decimal(repr(value)).normalize().as_tuple()
    s = "".join(map(str, digits))
    k = len(s)
    n = exponent + k  # value = 0.s * 10**n
    if k <= n <= 21:
        out = s + "0" * (n - k)
    elif 0 < n <= 21:
        out = s[:n] + "." + s[n:]
    elif -6 < n <= 0:
        out = "0." + "0" * (-n) + s
    else:
        e = n - 1
        mant = s[0] + ("." + s[1:] if k > 1 else "")
        out = f"{mant}e{'+' if e >= 0 else '-'}{abs(e)}"
    return ("-" if sign else "") + out


def canonical_json(value: Any) -> str:
    if isinstance(value, list):
        return "[" + ",".join(canonical_json(v) for v in value) + "]"
    if isinstance(value, dict):
        # JavaScript sorts keys by UTF-16 code units; identical to Python for BMP keys.
        return (
            "{"
            + ",".join(
                f"{json.dumps(k, ensure_ascii=False)}:{canonical_json(value[k])}"
                for k in sorted(value)
            )
            + "}"
        )
    if isinstance(value, (int, float)) and not isinstance(value, bool):
        return _js_number(value)
    return json.dumps(value, ensure_ascii=False)


def input_hash(tool: str, args: Any) -> str:
    return hashlib.sha256(canonical_json([tool, args]).encode("utf-8")).hexdigest()


# ---------------------------------------------------------------------------
# Tool calls
# ---------------------------------------------------------------------------


def _commit() -> str | None:
    sha = os.environ.get("GIT_COMMIT_SHA") or os.environ.get("VERCEL_GIT_COMMIT_SHA")
    return sha if sha and re.fullmatch(r"[0-9a-f]{7,40}", sha) else None


def _all_finite(value: Any) -> bool:
    if isinstance(value, float):
        return math.isfinite(value)
    if isinstance(value, list):
        return all(_all_finite(v) for v in value)
    if isinstance(value, dict):
        return all(_all_finite(v) for v in value.values())
    return True


def list_tools() -> list[dict]:
    """tools/list entries in wire form (camelCase), as the Node server publishes."""
    out = []
    for tool in TOOLS:
        spec = tool.SPEC
        out.append(
            {
                "name": spec["name"],
                "title": spec["title"],
                "description": spec["description"],
                "inputSchema": spec["inputSchema"],
                "annotations": {
                    "title": spec["title"],
                    "readOnlyHint": True,
                    "destructiveHint": False,
                    "idempotentHint": True,
                    "openWorldHint": False,
                },
            }
        )
    return out


def envelope(tool, args: dict, outcome: dict) -> dict:
    spec = tool.SPEC
    commit = _commit()
    method = {"description": spec["method"], "references": spec["references"]}
    if spec.get("citations"):
        method["citations"] = spec["citations"]
    return {
        "notice": NOTICE,
        "tool": spec["name"],
        "result": outcome["result"],
        "warnings": outcome["warnings"],
        "method": method,
        "assumptions": spec["assumptions"],
        "validity_range": spec["validity_range"],
        "inputs": args,
        "input_hash": f"sha256:{input_hash(spec['name'], args)}",
        "code": {
            "server": f"{SERVER_NAME} {SERVER_VERSION}",
            "commit": commit,
            "source": f"{REPO}/blob/{commit or 'main'}/src/digitalmodel/mcp_public/tools/{tool.__name__.rsplit('.', 1)[1]}.py",
            "calls": {"package": "digitalmodel", "functions": spec["portedFrom"]},
        },
        "links": {**spec["links"], "server_page": WEBSITE_URL},
    }


class UnknownTool(LookupError):
    """Name not in tools/list; reported as JSON-RPC invalid params."""


def call_tool(name: Any, args: Any) -> tuple[bool, dict | str]:
    """Return (is_error, envelope or refusal text)."""
    tool = TOOL_BY_NAME.get(name) if isinstance(name, str) else None
    if tool is None:
        raise UnknownTool("Unknown tool: use a name from tools/list")
    args = {} if args is None else args
    try:
        invalid = validate(tool.SPEC["inputSchema"], args)
        if invalid:
            return True, invalid
        cross = tool.cross_check(args)
        if cross:
            return True, f"Input refused. {cross}"
        env = envelope(tool, args, tool.compute(args))
        if not _all_finite(env):
            raise ValueError("non-finite result")
        return False, env
    except RefusedInput as exc:
        return True, f"Input refused. {exc}"
    except Exception:  # noqa: BLE001 - never echo a message that may repeat an input value
        return True, UNCOMPLETED
