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
from cases import CASES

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


def collect(url):
    available = {t["name"] for t in rpc(url, 1, "tools/list", {})["tools"]}
    if extra := available - CASES.keys():
        print("No cases for", sorted(extra), file=sys.stderr)
    samples = {}
    i = 1
    revisions = set()
    for name in sorted(available & CASES.keys()):
        samples[name] = {}
        for case, (args, _) in CASES[name].items():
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
                if case == "ordinary":
                    print(
                        name,
                        "assumptions",
                        len(obj.get("assumptions", [])),
                        obj.get("method", {}).get("edition_basis", ""),
                        file=sys.stderr,
                    )
            samples[name][case] = item
    print("Revisions", sorted(revisions), file=sys.stderr)
    return samples, extra


def value(result, field):
    for key in field.split("."):
        if not isinstance(result, dict) or key not in result:
            return "absent"
        result = result[key]
    return result


def compare(tool, case, key, expected, actual):
    if tool == "bsee_production_lookup" and expected == 0 and actual is None:
        return "", "source discrepancy"
    if type(expected) in (bool, str):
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


def validation(tool, case, item):
    # Rejecting an unrelated field or returning a general disclaimer earns no credit.
    args = item["args"]
    base = CASES[tool]["limit" if case == "scale_horizontal" else "ordinary"][0]
    fields = [k for k in base if base[k] != args.get(k)]
    if not fields:
        raise ValueError(f"No mutation for {tool} {case}")
    error = item.get("error", "")
    if error:
        clear = error.startswith("Input refused.") and any(k in error for k in fields)
        return error, "refused" if clear else "unclear refusal"
    warning = " ".join(item["warnings"])
    specific = re.search(
        r"\b(units?|scale|millimetres?|kilonewtons?|cents|typed as)\b|check that it is in",
        warning,
        re.I,
    )
    if specific and case.startswith("scale"):
        return warning, "unit warning"
    keys = CASES[tool]["ordinary"][1]
    numbers = {k: value(item["result"], k) for k in keys}
    return json.dumps(numbers) + " " + warning, "missed warning"


def report(samples):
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
        ]
    )
    failures = set()
    uncertain = set()
    for name, cases in sorted(CASES.items()):
        if name not in samples:
            writer.writerow(
                [
                    name,
                    "inventory",
                    "",
                    "listed",
                    "unavailable",
                    "",
                    "not independently checked",
                ]
            )
            continue
        if samples[name].keys() != cases.keys():
            raise ValueError(f"Incomplete observations for {name}")
        for case, (args, expected) in cases.items():
            item = samples[name][case]
            if item["args"] != args:
                raise ValueError(f"Inputs changed for {name} {case}")
            if expected is None:
                returned, verdict = validation(name, case, item)
                writer.writerow(
                    [name, case, "validation", "refuse or warn", returned, "", verdict]
                )
                if "result" in item and (name, case) in IMPACT:
                    intended, field = IMPACT[name, case]
                    x = cases[intended][1][field]
                    y = value(item["result"], field)
                    pct, _ = compare(name, case, field, x, y)
                    writer.writerow([name, case, field, x, y, pct, "unit impact"])
                if verdict not in ("refused", "unit warning"):
                    failures.add(name)
            elif "error" in item:
                writer.writerow(
                    [
                        name,
                        case,
                        "result",
                        json.dumps(expected),
                        item["error"],
                        "",
                        "wrong refusal",
                    ]
                )
                failures.add(name)
            else:
                for field, x in expected.items():
                    y = value(item["result"], field)
                    pct, verdict = compare(name, case, field, x, y)
                    writer.writerow(
                        [name, case, field, x, "null" if y is None else y, pct, verdict]
                    )
                    if verdict == "source discrepancy":
                        uncertain.add(name)
                    elif verdict not in ("match", "rounded kg", "continuous knee"):
                        failures.add(name)
    uncertain -= failures
    print(
        f"{len(samples) - len(failures) - len(uncertain)} confirmed, {len(failures)} wrong, "
        f"{len(uncertain)} inconclusive. {len(CASES.keys() - samples.keys())} unavailable.",
        file=sys.stderr,
    )
    print(NOTICE, file=sys.stderr)
    return stream.getvalue(), bool(failures or uncertain)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--live", metavar="URL", help="explicit live run, CSV on stdout"
    )
    parser.add_argument(
        "--strict", action="store_true", help="fail replay on known findings too"
    )
    args = parser.parse_args()
    if args.live:
        samples, extra = collect(args.live)
        table, failed = report(samples)
        sys.stdout.write(table)
        missing = json.loads(CAPTURE.read_text()).keys() - samples.keys()
        return int(bool(failed or extra or missing))
    samples = json.loads(CAPTURE.read_text())
    table, failed = report(samples)
    if table != TABLE.read_text():
        raise SystemExit("Replay differs from results.csv")
    return int(args.strict and failed)


if __name__ == "__main__":
    sys.exit(main())
