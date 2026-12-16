"""Drift check: live MCP server vs digitalmodel for each golden case.

Usage: python drift.py GOLDEN_JSON [tool ...]
Each adapters/<tool>.py exposes run(args) -> dict shaped like the JS `result`.
Numeric leaves present at the same path in both are compared (relative diff,
abs floor 1e-12). Live responses are cached in live_cache.json.
"""

import importlib
import json
import math
import sys
import time
import urllib.request
from pathlib import Path

HERE = Path(__file__).parent
sys.path.insert(0, str(HERE))
URL = "https://www.aceengineer.com/api/mcp"
CACHE = HERE / "results" / "live_cache.json"


def live(tool, args, cache):
    key = json.dumps([tool, args], sort_keys=True)
    if key not in cache:
        body = json.dumps(
            {
                "jsonrpc": "2.0",
                "id": 1,
                "method": "tools/call",
                "params": {"name": tool, "arguments": args},
            }
        ).encode()
        req = urllib.request.Request(
            URL,
            body,
            {
                "content-type": "application/json",
                "accept": "application/json, text/event-stream",
                "MCP-Protocol-Version": "2025-11-25",
            },
        )
        with urllib.request.urlopen(req, timeout=30) as r:
            cache[key] = json.load(r)["result"]
        time.sleep(0.25)
    return cache[key]


def leaves(obj, path=""):
    if isinstance(obj, bool) or obj is None or isinstance(obj, str):
        yield path, obj
    elif isinstance(obj, (int, float)):
        yield path, float(obj)
    elif isinstance(obj, dict):
        for k, v in obj.items():
            yield from leaves(v, f"{path}.{k}" if path else k)
    elif isinstance(obj, (list, tuple)):
        for i, v in enumerate(obj):
            yield from leaves(v, f"{path}[{i}]")
    else:
        try:
            yield path, float(obj)
        except Exception:
            yield path, str(obj)


def rel(a, b):
    if a == b:
        return 0.0
    if any(map(math.isinf, (a, b))) or any(map(math.isnan, (a, b))):
        return math.inf
    return abs(a - b) / max(abs(a), abs(b), 1e-12)


def main():
    golden = json.load(open(sys.argv[1]))
    only = set(sys.argv[2:])
    cache = json.loads(CACHE.read_text()) if CACHE.exists() else {}
    rows = []
    for c in golden["cases"]:
        tool = c["tool"]
        if only and tool not in only:
            continue
        res = live(tool, c["arguments"], cache)
        CACHE.write_text(json.dumps(cache))
        lv = res.get("structuredContent")
        if c.get("refused"):
            rows.append(
                dict(
                    tool=tool,
                    label=c["label"],
                    kind="refused",
                    live_refused=res.get("isError"),
                    note="",
                )
            )
            continue
        try:
            mod = importlib.import_module(f"adapters.{tool}")
            py = mod.run(c["arguments"])
        except Exception as e:
            rows.append(
                dict(
                    tool=tool,
                    label=c["label"],
                    kind="error",
                    note=f"{type(e).__name__}: {e}"[:300],
                )
            )
            continue
        L = dict(leaves(lv["result"]))
        P = dict(leaves(py))
        common = [k for k in L if k in P]
        worst, wkey, mism = 0.0, "", []
        for k in common:
            a, b = L[k], P[k]
            if isinstance(a, float) and isinstance(b, float):
                r = rel(a, b)
                if r > worst:
                    worst, wkey = r, k
            elif a != b:
                mism.append(f"{k}: live={a!r} py={b!r}")
        rows.append(
            dict(
                tool=tool,
                label=c["label"],
                kind="ok",
                compared=len(common),
                live_only=len(L) - len(common),
                max_rel=worst,
                worst_key=wkey,
                mismatches=mism,
                live_worst=L.get(wkey),
                py_worst=P.get(wkey),
            )
        )
    out = (
        HERE
        / "results"
        / ("drift_rows_" + ("_".join(sorted(only)) if only else "all") + ".json")
    )
    out.write_text(json.dumps(rows, indent=1, default=str))
    for r in rows:
        if r["kind"] == "ok":
            flag = "DRIFT" if r["max_rel"] > 1e-3 or r["mismatches"] else ""
            print(
                f"{r['tool']:34s} {r['label'][:48]:48s} n={r['compared']:3d} max_rel={r['max_rel']:.2e} {r['worst_key']} {flag} {'; '.join(r['mismatches'])[:200]}"
            )
        else:
            print(
                f"{r['tool']:34s} {r['label'][:48]:48s} {r['kind']} {r.get('live_refused', '')} {r.get('note', '')}"
            )


if __name__ == "__main__":
    main()
