"""Replay captured MCP results offline, or explicitly check a Streamable HTTP endpoint."""

import argparse
import csv
import io
import json
import math
import re
import sys
import time
from pathlib import Path
from urllib.request import Request, urlopen

# Import computes every reference before even the tools/list call.
from cases import CASES, UNIT_FIELDS
from corrections import CORRECTIONS

ROOT = Path(__file__).resolve().parent
TABLE = ROOT / "results.csv"
CAPTURE = ROOT / "observations.json"
NOTICE = "Screening result. Verify with a qualified engineer before use."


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
    time.sleep(0.4)  # At most 150 POSTs per minute, including discovery.
    with urlopen(request, timeout=30) as response:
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


def collect(url, corrected=False):
    schemas = {
        t["name"]: t["inputSchema"].get("properties", {})
        for t in rpc(url, 1, "tools/list", {})["tools"]
    }
    available = set(schemas)
    suite = CORRECTIONS if corrected else live_suite(schemas)
    extra = set() if corrected else available - CASES.keys()
    if extra:
        print("No cases for", sorted(extra), file=sys.stderr)
    samples = {}
    i = 1
    revisions = set()
    for name in sorted(available & suite.keys()):
        samples[name] = {}
        for case, (args, _) in suite[name].items():
            i += 1
            reply = rpc(url, i, "tools/call", dict(name=name, arguments=args))
            item = {"args": args}
            if reply.get("isError"):
                item["error"] = reply["content"][0]["text"]
            else:
                obj = reply.get("structuredContent") or json.loads(
                    reply["content"][0]["text"]
                )
                if obj["tool"] != name:
                    raise ValueError("Unexpected tool in response")
                revisions.add(obj["code"]["commit"])
                item.update(result=obj["result"], warnings=obj["warnings"])
                if (name, case) == ("cost_escalation_factor", "scale"):
                    item["assumptions"] = obj["assumptions"]
            samples[name][case] = item
    print("Revisions", sorted(revisions), file=sys.stderr)
    return samples, suite, bool(extra or len(revisions) != 1)


def value(result, field):
    for key in field.split("."):
        if isinstance(result, list) and key.isdigit() and int(key) < len(result):
            result = result[int(key)]
            continue
        if not isinstance(result, dict) or key not in result:
            return "absent"
        result = result[key]
    return result


def compare(tool, case, key, expected, actual):
    if expected is None or type(expected) in (bool, str):
        ok = type(actual) is type(expected) and actual == expected
        return "", "match" if ok else "wrong decision"
    if type(actual) not in (int, float) or not math.isfinite(actual):
        return "", "missing number"
    pct = f"{100 * (actual - expected) / expected:.9g}" if expected else ""
    discrete = tool == "bsee_production_lookup" or key in (
        "number_of_anodes",
        "number_of_windows_long_enough",
    )
    if actual == expected or (
        not discrete and math.isclose(actual, expected, rel_tol=1e-8, abs_tol=1e-10)
    ):
        return pct, "match"
    if key == "required_total_net_anode_mass_kg" and abs(actual - expected) <= 0.005:
        return pct, "rounded kg"
    if tool == "sn_fatigue_life" and case == "limit":
        # Independently reconcile the rounded intercept with continuity at N=1e7.
        # Keep the original tabular prediction and its discrepancy in the CSV.
        intercept = 7 + 5 * (12.164 - 7) / 3
        ratio = 10 ** (intercept - 15.606)
        if key == "miner_damage_over_design_life":
            ratio = 1 / ratio
        if math.isclose(actual, expected * ratio, rel_tol=1e-8):
            return pct, "continuous knee"
    return pct, "wrong value"


# Show the consequence for the intended physical quantity on accepted scale probes.
IMPACT = {
    ("stability_weight", "scale_horizontal"): ("limit", "required_weight_n_per_m"),
    ("stability_weight", "scale"): ("ordinary", "lateral_utilisation"),
    ("cost_escalation_factor", "scale"): ("ordinary", "amount_usd"),
    ("wave_number", "scale"): ("ordinary", "wavelength_m"),
    ("sling_tension", "scale"): ("ordinary", "tension_per_leg_kn"),
    ("mooring_catenary", "scale"): ("ordinary", "fairlead_tension_kn"),
}


def live_suite(schemas):
    """Keep the old capture reproducible across the scheduled interface changes."""
    suite = {name: cases.copy() for name, cases in CASES.items()}
    if "pressure_type" in schemas.get("pipe_burst", {}):
        # Same effective design limit 0.72 Pb, now stated as 0.80 x 0.90 Pb.
        for case, (args, expected) in CASES["pipe_burst"].items():
            suite["pipe_burst"][case] = (
                args | dict(burst_design_factor=0.9, pressure_type="design_pressure"),
                expected,
            )
    if "pipe_temperature_c" in schemas.get("corrosion_capacity", {}):
        for case, (args, expected) in CASES["corrosion_capacity"].items():
            suite["corrosion_capacity"][case] = (
                args | dict(pipe_temperature_c=20),
                expected,
            )
    if "bending_safety_factor" in schemas.get("slay_strain", {}):
        # A geometry-only call no longer has a default allowable strain.
        for case, (args, expected) in CASES["slay_strain"].items():
            if expected is not None:
                d = args["outside_diameter_m"]
                suite["slay_strain"][case] = (
                    args,
                    dict(
                        overbend_strain=d / (2 * args["overbend_radius_m"]),
                        sagbend_strain=d / (2 * args["sagbend_radius_m"]),
                        pass_fail="absent",
                    ),
                )
        for name, tests in CORRECTIONS.items():
            suite[name].update(tests)
    return suite


def unit_warnings(item):
    return [
        w
        for w in item.get("warnings", [])
        if re.search(r"check (?:the )?units?\b|check that it is in", w, re.I)
    ]


def validation(tool, case, item, cases):
    if case == "missing_reduction":
        fields = ["smts_reduction_psi"]
    else:
        base = {"scale_horizontal": "limit", "beyond": "equality"}.get(case, "ordinary")
        fields = [k for k, v in cases[base][0].items() if v != item["args"].get(k)]
    if not fields:
        raise ValueError(f"No mutation for {tool} {case}")
    if error := item.get("error"):
        clear = error.startswith("Input refused.") and any(k in error for k in fields)
        return error, "refused" if clear else "unclear refusal"
    if not case.startswith("scale"):
        return json.dumps(item["result"]), "missed refusal"
    warnings = unit_warnings(item)
    if any(k in w for k in fields for w in warnings):
        return " ".join(warnings), "unit warning"
    if tool == "cost_escalation_factor":
        assumption = " ".join(item.get("assumptions", []))
        if "43,672,500 whole US dollars" in assumption and "cents" in assumption:
            return assumption, "disclosure only"
    return " ".join(item["warnings"]), "missed warning"


def display(x):
    return "null" if x is None else x


def report(samples, suite=CASES):
    stream = io.StringIO()
    writer = csv.writer(stream, lineterminator="\n")
    writer.writerow(
        [
            "tool",
            "case",
            "field",
            "expected",
            "returned",
            "difference_percent",
            "verdict",
            "inputs",
        ]
    )
    failures = set()
    for name, cases in sorted(suite.items()):
        if name not in samples:
            writer.writerow(
                [name, "inventory", "", "listed", "unavailable", "", "missing tool", ""]
            )
            continue
        if samples[name].keys() != cases.keys():
            raise ValueError(f"Incomplete observations for {name}")
        for case, (args, expected) in cases.items():
            item = samples[name][case]
            if item["args"] != args:
                raise ValueError(f"Inputs changed for {name} {case}")

            def row(field, x, y, pct, verdict):
                if case.startswith("slip_") and verdict in (
                    "wrong decision",
                    "missed warning",
                ):
                    # Two units may both produce plausible numbers.
                    verdict = "unflagged unit risk"
                writer.writerow(
                    [
                        name,
                        case,
                        field,
                        display(x),
                        display(y),
                        pct,
                        verdict,
                        json.dumps(args, separators=(",", ":")),
                    ]
                )
                if verdict not in (
                    "match",
                    "rounded kg",
                    "continuous knee",
                    "unit impact",
                    "refused",
                    "unit warning",
                ):
                    failures.add(name)

            if expected is None:
                returned, verdict = validation(name, case, item, cases)
                rule = "refuse or warn" if case.startswith("scale") else "refuse"
                row("validation", rule, returned, "", verdict)
                if "error" in item:
                    continue
                if (name, case) in IMPACT:
                    intended, field = IMPACT[name, case]
                    x = cases[intended][1][field]
                    y = value(item["result"], field)
                    pct, _ = compare(name, case, field, x, y)
                    row(field, x, y, pct, "unit impact")
                if name != "stability_weight":
                    continue
                expected = dict(is_stable=None if case == "scale_horizontal" else False)
            elif "error" in item:
                row("result", json.dumps(expected), item["error"], "", "wrong refusal")
                continue
            elif case != "limit":
                # Some original limit probes deliberately leave ordinary ranges.
                field = UNIT_FIELDS.get((name, case))
                warnings = unit_warnings(item)
                if field:
                    verdict = (
                        "unit warning"
                        if any(field in w for w in warnings)
                        else "missed warning"
                    )
                else:
                    verdict = "unexpected warning" if warnings else "match"
                row(
                    "unit warning",
                    field or "none",
                    " ".join(warnings) or "none",
                    "",
                    verdict,
                )
            for field, x in expected.items():
                y = value(item["result"], field)
                pct, verdict = compare(name, case, field, x, y)
                row(field, x, y, pct, verdict)
    missing = suite.keys() - samples.keys()
    print(
        f"{len(samples) - len(failures)} tools clear, {len(failures)} with findings, "
        f"{len(missing)} unavailable.",
        file=sys.stderr,
    )
    print(NOTICE, file=sys.stderr)
    return stream.getvalue(), bool(failures or missing)


def references():
    stream = io.StringIO()
    writer = csv.writer(stream, lineterminator="\n")
    writer.writerow(["tool", "case", "inputs", "expected"])
    for name, cases in sorted(CORRECTIONS.items()):
        for case, (args, expected) in cases.items():
            writer.writerow(
                [
                    name,
                    case,
                    json.dumps(args),
                    json.dumps(expected)
                    if expected
                    else "refuse missing smts_reduction_psi",
                ]
            )
    return stream.getvalue()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--live", metavar="URL", help="explicit live run, CSV on stdout"
    )
    parser.add_argument(
        "--corrected",
        action="store_true",
        help="only the five revised interfaces, requires --live",
    )
    parser.add_argument(
        "--strict", action="store_true", help="fail replay on known findings too"
    )
    args = parser.parse_args()
    if args.live:
        samples, suite, invalid = collect(args.live, args.corrected)
        table, failed = report(samples, suite)
        sys.stdout.write(table)
        return int(failed or invalid)
    if args.corrected:
        parser.error("--corrected requires --live URL")
    samples = json.loads(CAPTURE.read_text())
    table, failed = report(samples)
    if table != TABLE.read_text():
        raise SystemExit("Replay differs from results.csv")
    if references() != (ROOT / "expected.csv").read_text():
        raise SystemExit("Revised interface references differ from expected.csv")
    return int(args.strict and failed)


if __name__ == "__main__":
    sys.exit(main())
