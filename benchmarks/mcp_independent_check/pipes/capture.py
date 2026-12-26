"""Capture the pipe-tool responses from a local copy of the MCP server.

The public server runs the Node tools of aceengineer-website. Its stdio mode
(``mcp-server/local.js``) runs the same handler with no network access. Run it
from a checkout of the commit that the public server reports in ``code.commit``:

    python -B benchmarks/mcp_independent_check/pipes/capture.py \
        --server <website checkout>/mcp-server/local.js --commit <sha>

This writes ``observations.json`` beside this file. ``check.py`` replays it
offline. Only the arguments, result, warnings and any refusal text are kept.
Besides the cases, the capture sends raw JSON with ``NaN`` and ``1e400``
(read as infinity) to see how the transport and the input checks treat them.
"""

from __future__ import annotations

import argparse
import json
import subprocess
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))

from cases import CASES  # noqa: E402

OUT = HERE / "observations.json"

# Raw request bodies that a JSON encoder would not normally produce.
RAW_PROBES = {
    (
        "thermal_growth",
        "raw_nan",
    ): '{"length_m": NaN, "expansion_coefficient_per_c": 1.17e-5, '
    '"temperature_change_c": 60}',
    (
        "thermal_growth",
        "raw_overflow",
    ): '{"length_m": 1e400, "expansion_coefficient_per_c": '
    '1.17e-5, "temperature_change_c": 60}',
    (
        "pipe_burst",
        "raw_overflow",
    ): '{"outside_diameter_m": 0.3239, "wall_thickness_m": 0.0159, '
    '"smys_mpa": 1e400, "smts_mpa": 535}',
    ("seabed_pressure", "raw_nan"): '{"density_kg_m3": 1025, "height_m": NaN, '
    '"gravity_m_s2": 9.81, "surface_pressure_pa": 0}',
}


def request(i, name, arguments_json):
    return (
        '{"jsonrpc":"2.0","id":%d,"method":"tools/call","params":{"name":%s,"arguments":%s}}'
        % (i, json.dumps(name), arguments_json)
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--server", required=True, help="path to mcp-server/local.js")
    parser.add_argument(
        "--commit", required=True, help="website commit of that checkout"
    )
    parser.add_argument("--node", default="node")
    args = parser.parse_args()

    lines = [
        '{"jsonrpc":"2.0","id":0,"method":"initialize","params":{"protocolVersion":"2025-06-18",'
        '"capabilities":{},"clientInfo":{"name":"independent-check","version":"1"}}}'
    ]
    keys = {}
    for i, c in enumerate(CASES, start=1):
        keys[i] = (c["tool"], c["case"], c["args"])
        lines.append(request(i, c["tool"], json.dumps(c["args"], allow_nan=False)))
    raw_ids = {}
    for j, ((tool, label), body) in enumerate(RAW_PROBES.items(), start=len(CASES) + 1):
        raw_ids[j] = (tool, label, body)
        lines.append(request(j, tool, body))
    proc = subprocess.run(
        [args.node, args.server],
        input="\n".join(lines) + "\n",
        capture_output=True,
        text=True,
        encoding="utf-8",
        timeout=600,
        check=True,
    )
    replies, unaddressed = {}, []
    for line in proc.stdout.splitlines():
        if line.strip():
            msg = json.loads(line)
            if msg.get("id") is None:
                unaddressed.append(msg)  # a parse error cannot name the request id
            else:
                replies[msg["id"]] = msg

    observations = {}
    for i, (tool, label, arguments) in keys.items():
        observations.setdefault(tool, {})[label] = item(replies.get(i), arguments)
    probes = {}
    for j, (tool, label, body) in raw_ids.items():
        msg = replies.get(j)
        if msg is None and unaddressed:
            # Requests are answered in order, so the unaddressed replies are the parse errors.
            msg = unaddressed.pop(0)
        probes.setdefault(tool, {})[label] = item(msg, body)
    source = next(
        (
            ln.split()[1]
            for ln in proc.stderr.splitlines()
            if ln.startswith("source sha256:")
        ),
        None,
    )
    capture = dict(
        meta=dict(
            server="aceengineer-website mcp-server/local.js (stdio, same handler as the public server)",
            website_commit=args.commit,
            source_digest=source,
            cases=len(CASES),
        ),
        observations=observations,
        raw_probes=probes,
    )
    text = json.dumps(capture, indent=1, sort_keys=True, ensure_ascii=False) + "\n"
    OUT.write_text(text, encoding="utf-8", newline="\n")
    print(f"{len(CASES)} cases and {len(RAW_PROBES)} raw probes written to {OUT.name}")


# Text with which the tool handler opens a rejection of the supplied input. Any other
# tool error (a handler fault) is kept apart, so that it cannot pass a refusal case.
INPUT_REFUSAL = "Input refused."


def item(msg, arguments):
    """One observation; ``response`` records what kind of reply came back.

    ``result``: a result; ``refused``: the tool rejected the input; ``tool_error``: any
    other tool error; ``rpc_error``: a JSON-RPC error (transport, parse, internal);
    ``no_reply``: nothing came back. Only ``refused`` passes a refusal case.
    """
    if msg is None:
        return dict(args=arguments, response="no_reply", error="no reply")
    if "error" in msg:
        return dict(
            args=arguments,
            response="rpc_error",
            error=f"JSON-RPC {msg['error'].get('code')}: {msg['error'].get('message')}",
        )
    reply = msg["result"]
    text = reply["content"][0]["text"]
    if not isinstance(reply.get("isError", False), bool):
        return dict(args=arguments, response="tool_error", error="invalid isError flag")
    if reply.get("isError"):
        kind = "refused" if text.startswith(INPUT_REFUSAL) else "tool_error"
        return dict(args=arguments, response=kind, error=text)
    obj = reply.get("structuredContent") or json.loads(text)
    return dict(
        args=arguments,
        response="result",
        result=obj["result"],
        warnings=obj.get("warnings", []),
        commit=obj["code"]["commit"],
    )


if __name__ == "__main__":
    main()
