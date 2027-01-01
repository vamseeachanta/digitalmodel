"""Compare the captured pipe-tool responses with the independent cases.

    python -B benchmarks/mcp_independent_check/pipes/check.py           # replay, verify results.csv
    python -B benchmarks/mcp_independent_check/pipes/check.py --write   # rewrite results.csv

The replay makes no network call and needs only the standard library. A case
passes when every expected field matches: numbers within the case's relative
tolerance, strings, booleans and absent fields exactly, and ``REFUSED`` when
the tool refused the input. Only an input rejection passes a refusal case
(``response`` = ``refused``); a missing reply, a JSON-RPC error, any other tool
error or an adapter exception fails it. In the function replay a field that the
function does not return is listed as ``not returned`` and not judged; a case
with no judged field is an error. The exit code is 0 when the table reproduces
and every failing case is a recorded gap with an issue, else 1.
"""

from __future__ import annotations

import argparse
import csv
import io
import json
import math
import numbers
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))

from capture import INPUT_REFUSAL  # noqa: E402
from cases import ABSENT, CASES, REFUSED  # noqa: E402

CAPTURE = HERE / "observations.json"
TABLE = HERE / "results.csv"
ENGINE_TABLE = HERE / "engine_results.csv"
LIVE = HERE / "live_spot_check.json"
NOTICE = "Screening result. Verify with a qualified engineer before use."

UNIT_SUFFIX = (
    ("_n_per_m", "N/m"),
    ("_kn_m", "kN/m"),
    ("_kg_per_m", "kg/m"),
    ("_mpa", "MPa"),
    ("_pa", "Pa"),
    ("_bar", "bar"),
    ("_psi", "psi"),
    ("_kn", "kN"),
    ("_mm", "mm"),
    ("_percent", "%"),
    ("_m", "m"),
)


# Only these tool fields have no counterpart in the adapter result.
TOOL_ONLY = {
    "pipe_burst": {"form", "d_over_t"},
    "pipe_collapse": {"yield_pressure_mpa"},
    "pipe_combined_loading": {"combined_load_ratio"},
    "propagating_buckle": {
        "depth_exceeds_arrestor_limit",
        "depth_exceeds_transition",
        "external_to_arrestor_limit_ratio",
        "external_to_propagating_ratio",
    },
    "pipe_pressure_containment_dnv": {
        "t1_m",
        "f_cb_mpa",
        "design_pressure_within_maop",
    },
    "ovality_collapse": {
        "elastic_collapse_pressure_mpa",
        "plastic_collapse_pressure_mpa",
    },
    "submerged_pipe_weight": {
        "coated_diameter_m",
        "steel_mass_kg_per_m",
        "displaced_water_mass_kg_per_m",
    },
    "thermal_growth": {"thermal_strain"},
}
_MISSING = object()


def unit(field):
    for suffix, name in UNIT_SUFFIX:
        if field.endswith(suffix):
            return name
    return "-"


def lookup(result, field):
    node = result
    for key in field.split("."):
        if isinstance(node, dict) and key in node:
            node = node[key]
        else:
            return _MISSING
    return node


def is_number(x):
    return isinstance(x, numbers.Real) and not isinstance(x, bool)


def compare(expected, actual, tol):
    """Return (verdict, relative difference). Accepts NumPy scalars on either side."""
    if not is_number(tol) or not 0 <= tol < 1:
        raise ValueError("relative tolerance must be in [0, 1)")
    if isinstance(expected, str) or isinstance(expected, bool) or expected is None:
        same = type(actual) is type(expected) or (
            isinstance(expected, bool) and isinstance(actual, bool)
        )
        return ("match" if same and actual == expected else "wrong"), ""
    if not is_number(expected):
        raise TypeError(f"unsupported expected value {expected!r}")
    expected = float(expected)
    if not math.isfinite(expected):
        raise ValueError("expected values must be finite")
    try:
        actual = float(actual) if is_number(actual) else math.nan
    except OverflowError:
        return "missing number", ""
    if not math.isfinite(actual):
        return "missing number", ""
    if expected == 0:
        ok = abs(actual) <= 1e-12
        return ("match" if ok else "wrong"), ""
    rel = (actual - expected) / abs(expected)
    # Below 1e-12 the difference is last-digit rounding, which can differ between
    # platform maths libraries; report it as 0 so the table is the same everywhere.
    shown = "0" if abs(rel) < 1e-12 else f"{rel:.3e}"
    return ("match" if abs(rel) <= tol else "wrong"), shown


def engine_items():
    """Run every case through the ported digitalmodel function (needs digitalmodel)."""
    import engine

    out = {}
    for c in CASES:
        out.setdefault(c["tool"], {})[c["case"]] = dict(args=c["args"], **engine.run(c))
    return out


def evaluate(capture, engine_mode=False, selected=None):
    rows, outcomes = [], {}
    obs = capture["observations"]
    for c in CASES if selected is None else selected:
        item = obs.get(c["tool"], {}).get(c["case"])
        if item is None or json.dumps(item["args"], sort_keys=True) != json.dumps(
            c["args"], sort_keys=True
        ):
            raise SystemExit(
                f"capture out of date for {c['tool']} {c['case']}: run capture.py"
            )
        key = (c["tool"], c["case"])
        if engine_mode and c.get("interface_only"):
            continue
        if c["expected"] == REFUSED:
            prefix = ("ValueError: ", "TypeError: ") if engine_mode else INPUT_REFUSAL
            error = item.get("error")
            ok = (
                item.get("response") == "refused"
                and "result" not in item
                and isinstance(error, str)
                and error.startswith(prefix)
            )
            if "error" not in item:
                returned = "accepted: " + json.dumps(item.get("result"))[:120]
            elif ok:
                returned = item["error"]
            else:
                returned = f"{item.get('response', 'unclassified')}: {item['error']}"
            rows.append(
                [
                    *key,
                    c["kind"],
                    "outcome",
                    "",
                    REFUSED,
                    returned[:160],
                    "",
                    "",
                    "match" if ok else "wrong",
                ]
            )
            outcomes[key] = ok
            continue
        if (
            "error" in item
            or item.get("response") != "result"
            or not isinstance(item.get("result"), dict)
        ):
            rows.append(
                [
                    *key,
                    c["kind"],
                    "outcome",
                    "",
                    "result",
                    str(item.get("error", item.get("response")))[:160],
                    "",
                    "",
                    "wrong refusal",
                ]
            )
            outcomes[key] = False
            continue
        ok, judged = True, 0
        extra = (c.get("engine_expected") or {}) if engine_mode else {}
        expected = c["expected"] | extra
        for field, x in expected.items():
            y = lookup(item["result"], field)
            missing = y is _MISSING
            if missing:
                y = ABSENT  # CSV display only
            if engine_mode and missing and field in TOOL_ONLY.get(c["tool"], ()):
                # The function does not return this tool field: list it, do not judge it.
                rows.append(
                    [
                        *key,
                        c["kind"],
                        field,
                        unit(field),
                        x,
                        ABSENT,
                        "",
                        "",
                        "not returned",
                    ]
                )
                continue
            judged += 1
            if x == ABSENT:
                verdict, rel = ("match" if missing else "wrong"), ""
            else:
                verdict, rel = compare(x, y, c["tol"])
            ok &= verdict == "match"
            rows.append(
                [*key, c["kind"], field, unit(field), x, y, rel, c["tol"], verdict]
            )
        if not judged:
            raise SystemExit(
                f"{c['tool']} {c['case']}: no expected field is returned, so nothing is "
                "judged; add engine_expected or mark the case interface_only"
            )
        outcomes[key] = ok
    return rows, outcomes


def live_differences(capture):
    """Fields of the live spot check that differ from the local capture (exact match)."""
    live = json.loads(LIVE.read_text(encoding="utf-8"))
    if live["commit"] != capture["meta"]["website_commit"]:
        return [f"live commit {live['commit']} is not the captured commit"]
    out = []
    for key, fields in live["cases"].items():
        tool, name = key.split("/")
        result = capture["observations"][tool][name].get("result", {})
        out += [
            f"{key} {f}: live {v!r}, local {result.get(f)!r}"
            for f, v in fields.items()
            if result.get(f, _MISSING) != v
            or isinstance(result.get(f), bool) != isinstance(v, bool)
        ]
    return out


def markdown(tool_rows, tool_out, engine_out):
    """One line per case: kind, fields judged, largest relative difference, both verdicts."""
    worst = {}
    for r in tool_rows:
        key = (r[0], r[1])
        rel = abs(float(r[7])) if r[7] else 0.0
        worst[key] = max(worst.get(key, 0.0), rel)
    lines = [
        "| tool | case | kind | expected (unit) | tool | function | largest rel. diff. | source |",
        "|---|---|---|---|---|---|---|---|",
    ]
    by_key = {(c["tool"], c["case"]): c for c in CASES}
    first = {}
    for r in tool_rows:
        first.setdefault((r[0], r[1]), r)
    for key, c in by_key.items():
        r = first[key]
        shown = (
            "refuse" if r[3] == "outcome" else f"{r[3]} = {_short(r[5])} {r[4]}".strip()
        )
        # Tool faults are filed where the tool code lives, the website repository.
        t = "pass" if tool_out[key] else f"FAIL aceengineer-website#{c['gap']}"
        e = (
            "n/a"
            if key not in engine_out
            else "pass"
            if engine_out[key]
            else f"FAIL #{c['engine_gap']}"
        )
        lines.append(
            f"| {key[0]} | {key[1]} | {c['kind']} | {shown} | {t} | {e} | "
            f"{worst[key]:.1e} | {c['source']} |"
        )
    return "\n".join(lines)


def _short(x):
    return f"{x:.6g}" if is_number(x) else str(x)


def table(rows):
    stream = io.StringIO()
    writer = csv.writer(stream, lineterminator="\n")
    writer.writerow(
        [
            "tool",
            "case",
            "kind",
            "field",
            "unit",
            "expected",
            "returned",
            "relative_difference",
            "tolerance",
            "verdict",
        ]
    )
    # 12 significant figures: enough to show any tolerance used here, and free of the
    # last-bit differences between platform maths libraries.
    writer.writerows([[_fixed(v) for v in r] for r in rows])
    return stream.getvalue()


def _fixed(v):
    return f"{float(v):.12g}" if is_number(v) and not isinstance(v, int) else v


def summary(outcomes):
    tools = {}
    for (tool, _), ok in outcomes.items():
        n, p = tools.get(tool, (0, 0))
        tools[tool] = (n + 1, p + ok)
    return tools


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument(
        "--write", action="store_true", help="rewrite the results table"
    )
    parser.add_argument(
        "--engine",
        action="store_true",
        help="judge the ported digitalmodel functions instead (engine_results.csv)",
    )
    parser.add_argument(
        "--markdown",
        action="store_true",
        help="print the case table of README.md (needs digitalmodel)",
    )
    args = parser.parse_args(argv)
    capture = json.loads(CAPTURE.read_text(encoding="utf-8"))
    if args.markdown:
        rows, tool_out = evaluate(capture)
        _, engine_out = evaluate(dict(observations=engine_items()), engine_mode=True)
        print(markdown(rows, tool_out, engine_out))
        return 0
    path, gap_key = TABLE, "gap"
    if args.engine:
        capture = dict(meta=capture["meta"], observations=engine_items())
        path, gap_key = ENGINE_TABLE, "engine_gap"
    rows, outcomes = evaluate(capture, engine_mode=args.engine)
    text = table(rows)
    if args.write:
        path.write_text(text, encoding="utf-8", newline="\n")
    elif text != path.read_text(encoding="utf-8"):
        print(f"Replay differs from {path.name}", file=sys.stderr)
        return 1
    tools = summary(outcomes)
    for tool, (n, p) in sorted(tools.items()):
        print(f"{tool:34s} {p:2d} of {n:2d} pass")
    passed = sum(outcomes.values())
    subject = (
        "digitalmodel functions"
        if args.engine
        else f"tools (website commit {capture['meta']['website_commit'][:7]})"
    )
    print(f"{passed} of {len(outcomes)} cases pass on {len(tools)} {subject}.")
    print(NOTICE)
    gaps = {(c["tool"], c["case"]): c.get(gap_key) for c in CASES}
    unexplained = [k for k, ok in outcomes.items() if not ok and not gaps[k]]
    stale = [k for k, ok in outcomes.items() if ok and gaps[k]]
    for k in unexplained:
        print("FAIL without an issue:", *k, file=sys.stderr)
    for k in stale:
        print("recorded gap now passes:", *k, file=sys.stderr)
    live = [] if args.engine else live_differences(capture)
    for line in live:
        print("live differs:", line, file=sys.stderr)
    return int(bool(unexplained or stale or live))


if __name__ == "__main__":
    sys.exit(main())
