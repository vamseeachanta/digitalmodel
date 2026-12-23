"""Group C independent check: geotechnical, corrosion, fatigue, wells and economics tools.

Each case file in cases/ holds the tool arguments, an expected value worked out
without the tool (published worked example or closed form, shown in the note),
its unit and a tolerance. The check compares two channels against it:

* mcp: the live Deckhand reply, captured in capture/<tool>.json (``--live URL`` refreshes it);
* direct: the digitalmodel (or worldenergydata) function the tool is ported from,
  called in this process through the case file's ``direct`` adapter.

Offline (no arguments) the check replays the capture, runs the direct channel
where the package imports, and confirms results.csv reproduces. ``--write``
rewrites results.csv. ``--strict`` also fails on findings.
"""

import argparse
import csv
import importlib.util
import io
import json
import math
import os
import sys
import time
from pathlib import Path
from urllib.request import Request, urlopen

HERE = Path(__file__).resolve().parent
CASE_DIR = HERE / "cases"
CAPTURE = HERE / "capture"  # one JSON file per tool
TABLE = HERE / "results.csv"
PAUSE_S = float(os.environ.get("MCP_PAUSE_S", "0.4"))  # raise it when several runs share the limit
NOTICE = "Screening result. Verify with a qualified engineer before use."

TOOLS = [
    "pile_axial_capacity_clay",
    "mudmat_bearing_capacity",
    "cathodic_protection_anode_design",
    "corrosion_capacity",
    "sn_fatigue_life",
    "casing_kick_tolerance",
    "cash_flow_value",
    "cost_escalation_factor",
    "cost_scope_crosscheck",
    "decline_and_eur",
    "wind_lcoe",
]
KINDS = ("typical", "limit", "nonlinear", "unusual")
PASSING = ("match", "refused", "raised", "not run")


def load(tool):
    path = CASE_DIR / f"{tool}.py"
    spec = importlib.util.spec_from_file_location(f"group_c_{tool}", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    assert module.TOOL == tool, path
    ids = [c["id"] for c in module.CASES]
    assert len(ids) == len(set(ids)) >= 6, f"{tool}: need 6 or more unique cases"
    for c in module.CASES:
        assert c["kind"] in KINDS, (tool, c["id"])
        assert c["status"] in ("confirmed", "assumed"), (tool, c["id"])
        assert c["source"] and c["note"], (tool, c["id"])
        assert set(c.get("channels", ("mcp", "direct"))) <= {"mcp", "direct"}
    return module


def rpc(url, request_id, method, params):
    body = dict(jsonrpc="2.0", id=request_id, method=method, params=params)
    request = Request(
        url,
        data=json.dumps(body, allow_nan=False).encode(),
        headers={
            "Content-Type": "application/json",
            "Accept": "application/json, text/event-stream",
        },
    )
    time.sleep(PAUSE_S)  # At most 150 POSTs per minute.
    with urlopen(request, timeout=60) as response:
        if response.headers.get_content_type() == "text/event-stream":
            data = []
            for line in response:
                if line.startswith(b"data:"):
                    data.append(line[5:].strip())
                elif not line.strip() and data:
                    msg = json.loads(b"\n".join(data))
                    if msg.get("id") == request_id:
                        break
                    data = []
            else:
                raise ValueError("No matching JSON-RPC response")
        else:
            msg = json.load(response)
    if msg.get("id") != request_id or "error" in msg:
        raise ValueError(f"RPC {request_id} failed: {msg.get('error')}")
    return msg["result"]


def collect(url, modules):
    listed = {t["name"]: t for t in rpc(url, 1, "tools/list", {})["tools"]}
    capture = {"schemas": {}, "replies": {}}
    i = 1
    for tool, module in modules.items():
        if tool not in listed:
            raise SystemExit(f"{tool} is not listed by {url}")
        capture["schemas"][tool] = listed[tool]["inputSchema"]
        capture["replies"][tool] = {}
        for case in module.CASES:
            if "mcp" not in case.get("channels", ("mcp", "direct")):
                continue
            i += 1
            reply = rpc(url, i, "tools/call", dict(name=tool, arguments=case["args"]))
            item = {"args": case["args"]}
            if reply.get("isError"):
                item["error"] = reply["content"][0]["text"]
            else:
                obj = reply.get("structuredContent") or json.loads(
                    reply["content"][0]["text"]
                )
                if obj["tool"] != tool:
                    raise ValueError("Unexpected tool in response")
                item.update(
                    commit=obj["code"]["commit"],
                    result=obj["result"],
                    warnings=obj.get("warnings", []),
                )
            capture["replies"][tool][case["id"]] = item
    return capture


def lookup(obj, path):
    for key in path.split("."):
        if isinstance(obj, list) and key.isdigit() and int(key) < len(obj):
            obj = obj[int(key)]
        elif isinstance(obj, dict) and key in obj:
            obj = obj[key]
        else:
            return "absent"
    return obj


def show(x):
    if x is None:
        return "null"
    if isinstance(x, float):
        return repr(x)
    return x


def compare(expected, actual, tol):
    """Return (relative difference text, verdict)."""
    if expected is None or isinstance(expected, (bool, str)):
        ok = type(actual) is type(expected) and actual == expected
        return "", "match" if ok else "wrong value"
    if isinstance(actual, bool) or not isinstance(actual, (int, float)):
        return "", "missing number"
    if not math.isfinite(actual):
        return "", "missing number"
    rel = f"{(actual - expected) / expected:.3e}" if expected else ""
    ok = math.isclose(
        actual, expected, rel_tol=tol.get("rel", 0.0), abs_tol=tol.get("abs", 0.0)
    )
    return rel, "match" if ok else "wrong value"


def tol_text(tol):
    return " ".join(f"{k}={v:g}" for k, v in sorted(tol.items()))


def mcp_rows(case, item):
    expected = case["expected"]
    tol = case.get("tol", {"rel": 1e-6})
    if expected.get("refused"):
        error = item.get("error", "")
        ok = error.startswith("Input refused")
        return [("refusal", "refused", error or json.dumps(item.get("result")), "", "",
                 "refused" if ok else "missed refusal")]
    if "error" in item:
        return [("result", json.dumps(expected), item["error"], "", "", "wrong refusal")]
    rows = []
    for field, x in expected.items():
        y = lookup(item["result"], field)
        rel, verdict = compare(x, y, case.get("field_tol", {}).get(field, tol))
        rows.append((field, show(x), show(y), rel,
                     tol_text(case.get("field_tol", {}).get(field, tol)), verdict))
    return rows


def direct_rows(module, case):
    expected = case.get("direct_expected", case["expected"])
    fields = getattr(module, "DIRECT_FIELDS", None)  # fields the ported function returns
    if fields is not None and "direct_expected" not in case:
        expected = {k: v for k, v in expected.items() if k in fields or k in ("refused", "raises")}
    tol = case.get("tol", {"rel": 1e-6})
    args = case.get("direct_args", case["args"])
    try:
        if callable(args):  # numpy inputs are built only when the channel runs
            args = args()
        got = module.direct(args)
    except ImportError as exc:
        return [("import", "", f"{type(exc).__name__}: {exc}", "", "", "not run")]
    except Exception as exc:  # noqa: BLE001 - every raise is a result here
        text = f"{type(exc).__name__}: {exc}"
        if expected.get("raises") and type(exc).__name__ == expected["raises"]:
            return [("raises", expected["raises"], text, "", "", "raised")]
        if expected.get("refused") and "direct_expected" not in case:
            return [("refusal", "refused", text, "", "", "raised")]
        return [("result", json.dumps(expected, default=str), text, "", "", "unexpected raise")]
    if expected.get("raises"):
        return [("raises", expected["raises"], json.dumps(got, default=str), "", "", "missed raise")]
    if expected.get("refused"):
        # The tool's schema limits are not in the ported function: no direct expectation.
        return [("refusal", "tool limit only", "computed", "", "", "not run")]
    rows = []
    for field, x in expected.items():
        y = lookup(got, field)
        ftol = case.get("field_tol", {}).get(field, tol)
        rel, verdict = compare(x, y, ftol)
        rows.append((field, show(x), show(y), rel, tol_text(ftol), verdict))
    return rows


def report(modules, capture):
    stream = io.StringIO()
    writer = csv.writer(stream, lineterminator="\n")
    writer.writerow(["tool", "case", "kind", "channel", "field", "expected", "returned",
                     "rel_difference", "tolerance", "verdict", "status"])  # sources: cases/<tool>.py
    outcome = {}
    for tool, module in modules.items():
        for case in module.CASES:
            channels = case.get("channels", ("mcp", "direct"))
            rows = []
            if "mcp" in channels:
                item = capture["replies"].get(tool, {}).get(case["id"])
                if item is None:
                    rows += [("mcp", "capture", "", "absent", "", "", "not captured")]
                else:
                    if item["args"] != case["args"]:
                        raise SystemExit(f"Inputs changed for {tool} {case['id']}: rerun --live")
                    rows += [("mcp",) + r for r in mcp_rows(case, item)]
            if "direct" in channels:
                rows += [("direct",) + r for r in direct_rows(module, case)]
            for r in rows:
                writer.writerow([tool, case["id"], case["kind"], *r, case["status"]])
            outcome[tool, case["id"]] = all(r[-1] in PASSING for r in rows)
    return stream.getvalue(), outcome


def summary(outcome):
    passed = sum(outcome.values())
    print(f"{passed} of {len(outcome)} cases pass", file=sys.stderr)
    for (tool, case), ok in outcome.items():
        if not ok:
            print(f"  finding: {tool} {case}", file=sys.stderr)
    print(NOTICE, file=sys.stderr)
    return passed


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--live", metavar="URL", help="refresh capture.json from a live endpoint")
    parser.add_argument("--write", action="store_true", help="rewrite results.csv")
    parser.add_argument("--strict", action="store_true", help="fail on findings too")
    parser.add_argument("--tool", action="append", help="limit to these tools")
    args = parser.parse_args()
    modules = {t: load(t) for t in (args.tool or TOOLS)}
    if args.live:
        fresh = collect(args.live, modules)
        commits = {i.get("commit") for r in fresh["replies"].values() for i in r.values()} - {None}
        print("Revisions", sorted(commits), file=sys.stderr)
        CAPTURE.mkdir(exist_ok=True)
        for tool in modules:
            one = {"schema": fresh["schemas"][tool], "replies": fresh["replies"][tool]}
            (CAPTURE / f"{tool}.json").write_text(
                json.dumps(one, indent=1, sort_keys=True) + "\n", encoding="utf-8", newline="\n"
            )
    capture = {"replies": {}}
    for tool in modules:
        path = CAPTURE / f"{tool}.json"
        if path.exists():
            capture["replies"][tool] = json.loads(path.read_text(encoding="utf-8"))["replies"]
    table, outcome = report(modules, capture)
    summary(outcome)
    if args.write or args.live:
        if not args.tool:
            TABLE.write_text(table, encoding="utf-8", newline="\n")
        else:
            sys.stdout.write(table)
        return int(args.strict and not all(outcome.values()))
    if args.tool:
        sys.stdout.write(table)
    elif table != TABLE.read_text(encoding="utf-8"):
        raise SystemExit("Replay differs from results.csv")
    return int(args.strict and not all(outcome.values()))


if __name__ == "__main__":
    sys.exit(main())
