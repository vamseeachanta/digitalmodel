"""Check the marine Deckhand MCP tools against the independent cases in cases.py.

Offline (default): replay capture.json, rebuild the case table and require it to equal
results.csv. ``--live URL`` calls the Streamable HTTP endpoint, rewrites capture.json and
results.csv. ``--strict`` also fails on known findings. ``--markdown`` prints the table.
Standard library only.
"""

import argparse
import csv
import io
import json
import math
import re
import sys
import time
from pathlib import Path
from urllib.error import HTTPError
from urllib.request import Request, urlopen

from cases import CASES, REFUSAL_PREFIX, REFUSE, ZERO_ABS

ROOT = Path(__file__).resolve().parent
CAPTURE = ROOT / "capture.json"
TABLE = ROOT / "results.csv"
NOTICE = "Screening result. Verify with a qualified engineer before use."


class Infrastructure(Exception):
    """HTTP, JSON-RPC or listing failure: the tool never judged the input."""


def rpc(url, request_id, method, params):
    body = dict(jsonrpc="2.0", id=request_id, method=method, params=params)
    request = Request(url, data=json.dumps(body, allow_nan=False).encode(), headers={
        "Content-Type": "application/json", "Accept": "application/json, text/event-stream"})
    time.sleep(0.4)  # at most 150 requests a minute
    try:
        with urlopen(request, timeout=60) as response:
            raw = response.read()
            kind = response.headers.get_content_type()
    except HTTPError as error:
        raise Infrastructure(f"HTTP {error.code}: {error.read().decode(errors='replace')[:300]}")
    if kind == "text/event-stream":
        data = [line[5:].strip() for line in raw.splitlines() if line.startswith(b"data:")]
        msg = json.loads(data[-1])
    else:
        msg = json.loads(raw)
    if "error" in msg:
        raise Infrastructure("JSON-RPC " + json.dumps(msg["error"])[:300])
    return msg["result"]


def collect(url):
    listed = {t["name"] for t in rpc(url, 1, "tools/list", {})["tools"]}
    capture = {}
    missing = sorted({c["tool"] for c in CASES} - listed)
    if missing:
        raise SystemExit(f"aborted, nothing written: tools not listed {missing}")
    for i, c in enumerate(CASES, start=2):
        item = {"args": c["args"]}
        try:
            reply = rpc(url, i, "tools/call", dict(name=c["tool"], arguments=c["args"]))
        except Infrastructure as error:
            raise SystemExit(f"aborted, nothing written: {c['tool']} {c['case']}: {error}")
        if reply.get("isError"):
            item["error"] = reply["content"][0]["text"][:300]
        else:
            obj = reply.get("structuredContent") or json.loads(reply["content"][0]["text"])
            item |= dict(result=obj["result"], warnings=obj["warnings"],
                         commit=obj["code"]["commit"])
        capture.setdefault(c["tool"], {})[c["case"]] = item
    return capture


def refused_as_intended(error, names):
    """The tool's own refusal, naming every input the case makes invalid."""
    return (isinstance(error, str) and error.startswith(REFUSAL_PREFIX)
            and all(re.search(rf"\b{re.escape(name)}\b", error) for name in names))


def value(result, field):
    for key in field.split("."):
        if isinstance(result, list) and key.isdigit() and int(key) < len(result):
            result = result[int(key)]
        elif isinstance(result, dict) and key in result:
            result = result[key]
        else:
            return "absent"
    return result


def compare(expected, actual, rel):
    if expected is None or isinstance(expected, (bool, str)):
        return "", type(actual) is type(expected) and actual == expected
    if isinstance(actual, bool) or not isinstance(actual, (int, float)):
        return "", False
    try:
        if not math.isfinite(actual):
            return "", False
    except OverflowError:
        return "", False
    # Relative to a nonzero reference, absolute (ZERO_ABS) for a zero one; never both.
    d = (actual - expected) / expected if expected else actual - expected
    # Below 1e-12 the difference is the last bits of the platform's libm, not a result:
    # print 0 so the replay is the same on every platform. The smallest tolerance is 1e-9.
    diff = "0" if abs(d) < 1e-12 else f"{d:.3g}"
    return diff, abs(d) <= (rel if expected else ZERO_ABS)


def fmt(x):
    if x is None:
        return "null"
    if isinstance(x, float):
        return f"{x:.10g}"
    return x


def rows(capture):
    out = []
    for c in CASES:
        item = capture.get(c["tool"], {}).get(c["case"])
        # Python container equality treats False as 0 and True as 1, even in nested inputs.
        if item is None or json.dumps(item.get("args"), sort_keys=True) != json.dumps(c["args"], sort_keys=True):
            raise SystemExit(f"capture is missing or stale for {c['tool']} {c['case']}")
        base = [c["tool"], c["case"], c["kind"]]
        tol = f"{c['rel']:g}"
        if c["expected"] == REFUSE:
            ok = refused_as_intended(item.get("error"), c["refuses"])
            got = (item["error"][:120] if "error" in item
                   else "accepted: " + json.dumps(item.get("result"))[:100])
            out.append(base + ["refusal", "refuse " + " ".join(c["refuses"]), got, "", "",
                               "pass" if ok else "FAIL"])
            continue
        if "error" in item:
            out.append(base + ["result", "a result", item["error"][:120], "", tol, "FAIL"])
            continue
        if c["tool"] == "semisub_heave":
            grid = value(item["result"], "rao_table")
            if (not isinstance(grid, list) or len(grid) != 26
                    or any(value(row, "period_s") != t for t, row in enumerate(grid, 5))):
                out.append(base + ["rao_table.period_s", "5 to 30 by 1", "invalid grid", "", "", "FAIL"])
                continue
        for field, x in c["expected"].items():
            if field == "warning":
                text = " ".join(item["warnings"])
                ok = x.lower() in text.lower()
                out.append(base + ["warning", f"mentions {x}", text[:120] or "none", "", "",
                                   "pass" if ok else "FAIL"])
                continue
            y = value(item["result"], field)
            diff, ok = compare(x, y, c["rel"])
            limit = f"{ZERO_ABS:g}" if type(x) in (int, float) and x == 0 else tol
            out.append(base + [field, fmt(x), fmt(y), diff, limit, "pass" if ok else "FAIL"])
    return out


def table(capture):
    stream = io.StringIO()
    writer = csv.writer(stream, lineterminator="\n")
    writer.writerow(["tool", "case", "kind", "field", "expected", "returned",
                     "difference", "tolerance", "verdict"])
    writer.writerows(rows(capture))
    return stream.getvalue()


def summary(capture):
    verdicts = {}
    for tool, case, *_, verdict in rows(capture):
        verdicts.setdefault((tool, case), True)
        verdicts[tool, case] &= verdict == "pass"
    tools = sorted({t for t, _ in verdicts})
    per = {t: (sum(v for (u, _), v in verdicts.items() if u == t),
               sum(1 for u, _ in verdicts if u == t)) for t in tools}
    failed = sorted(k for k, v in verdicts.items() if not v)
    return sum(verdicts.values()), len(verdicts), per, failed


def markdown(capture):
    lines = ["| Tool | Case | Kind | Basis | Tolerance | Result |", "|---|---|---|---|---|---|"]
    status = {}
    for tool, case, *_, verdict in rows(capture):
        status[tool, case] = status.get((tool, case), True) and verdict == "pass"
    for c in CASES:
        tol = "refusal" if c["expected"] == REFUSE else f"{c['rel']:g} rel"
        lines.append(f"| `{c['tool']}` | {c['case']} | {c['kind']} | {c['basis']} | {tol} | "
                     f"{'pass' if status[c['tool'], c['case']] else '**FAIL**'} |")
    return "\n".join(lines) + "\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--live", metavar="URL", help="call the endpoint and rewrite the files")
    parser.add_argument("--strict", action="store_true", help="fail on known findings too")
    parser.add_argument("--markdown", action="store_true", help="print the case table")
    args = parser.parse_args()
    if args.live:
        capture = collect(args.live)
        CAPTURE.write_text(json.dumps(capture, indent=1, sort_keys=True) + "\n", encoding="utf-8",
                           newline="\n")
        TABLE.write_text(table(capture), encoding="utf-8", newline="\n")
    capture = json.loads(CAPTURE.read_text(encoding="utf-8"))
    if table(capture) != TABLE.read_text(encoding="utf-8"):
        raise SystemExit("Replay differs from results.csv")
    passed, total, per, failed = summary(capture)
    items = [i for t in capture.values() for i in t.values()]
    commits = sorted({i["commit"] for i in items if "commit" in i})
    print(f"{passed} of {total} cases pass on {len(per)} tools; {sum('commit' in i for i in items)} "
          f"results record revision {commits}, {sum('commit' not in i for i in items)} refusals "
          "record none", file=sys.stderr)
    for tool, case in failed:
        print(f"  FAIL {tool} {case}", file=sys.stderr)
    print(NOTICE, file=sys.stderr)
    if args.markdown:
        sys.stdout.write(markdown(capture))
    return int(args.strict and bool(failed))


if __name__ == "__main__":
    sys.exit(main())
