"""Apply the CFD acceptance gate (#5909) to stored case records. No solver runs.

Cases:
- mesh_topology cavity, hex meshes (docs/api/cfd/cases/mesh_topology): the case with a GCI already.
- HT-01 tall cavity (scripts/cfd/heat_transfer/ht01_tall_cavity.py): a CFD driver's record.
- DC-07b cooler boundary (PR #5882): its eight runs, from the trimmed copy in
  docs/domains/cfd/acceptance-gate/dc07b_records.json. The gate must reject it.

usage: python scripts/cfd/apply_acceptance_gate.py   # rewrites verdicts.json and README.md tables
"""

from __future__ import annotations

import json
from pathlib import Path

import yaml

from digitalmodel.solvers.openfoam import acceptance_gate as ag

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "docs/domains/cfd/acceptance-gate"
MESH_TOPOLOGY = ROOT / "docs/api/cfd/cases/mesh_topology/results"
HT01 = ROOT / "docs/domains/cfd/runs/ht-01-tall-cavity"
LEVELS = ("fine", "medium", "coarse")

#: de Vahl Davis (1983), mean Nusselt number of the square air cavity, Pr 0.71: a public lookup table.
DVD_NUSSELT = [
    {"rayleigh": 1e3, "aspect_ratio": 1.0, "nusselt": 1.118},
    {"rayleigh": 1e4, "aspect_ratio": 1.0, "nusselt": 2.243},
    {"rayleigh": 1e5, "aspect_ratio": 1.0, "nusselt": 4.519},
    {"rayleigh": 1e6, "aspect_ratio": 1.0, "nusselt": 8.800},
]
#: de Vahl Davis (1983) values the mesh_topology study compares with (its report.py REF).
DVD_RA1E5 = {"Nu_avg": 4.519, "u_max": 34.73, "v_max": 68.59}
#: Local assumption: standard uncertainty of a benchmark value, 0.5 % of the value. The benchmark
#: is itself an extrapolated numerical solution; its error estimate is not rechecked here.
DVD_U_D_FRACTION = 0.005
#: Local choice: the table must agree with the solver at the same point within 1 %.
TABLE_TOLERANCE_PCT = 1.0


def dvd_guard() -> ag.RangeGuard:
    return ag.RangeGuard.from_training("de Vahl Davis (1983) square-cavity Nu table", DVD_NUSSELT,
                                       inputs=("rayleigh", "aspect_ratio"))


def mesh_topology_case() -> dict:
    rows = {lv: json.loads((MESH_TOPOLOGY / f"cavity/hex_{lv}.json").read_text(encoding="utf-8")) for lv in LEVELS}
    runs = [{"name": f"hex-{lv}", "inflow": rows[lv]["result"]["Nu_avg"], "outflow": rows[lv]["result"]["Nu_avg_cold"],
             "recorded_pct": rows[lv]["result"]["energy_balance_pct"]} for lv in LEVELS]
    # Celik eq. 1 in 2-D over the unit square (report.py DOMAIN_AREA["cavity"] = 1.0).
    h = [ag.representative_size(rows[lv]["mesh"]["cells"], 1.0, dims=2) for lv in LEVELS]
    grid = {q: {"h": h, "f": [rows[lv]["result"][q] for lv in LEVELS]} for q in DVD_RA1E5}
    validation = {q: {"D": d, "u_input": 0.0, "u_D": DVD_U_D_FRACTION * d,
                      "basis": "de Vahl Davis (1983), Ra 1e5; u_input 0 (benchmark inputs exact by definition); "
                               "u_D 0.5 % of D (local assumption)"} for q, d in DVD_RA1E5.items()}
    nu_table = next(r["nusselt"] for r in DVD_NUSSELT if r["rayleigh"] == 1e5)
    surrogate = {"guard": dvd_guard(), "query": {"rayleigh": 1e5, "aspect_ratio": 1.0}, "value": nu_table,
                 "solver_value": rows["fine"]["result"]["Nu_avg"], "baseline_kind": ag.STRONG_BASELINE,
                 "tolerance_pct": TABLE_TOLERANCE_PCT}
    rec = ag.gate("mesh_topology cavity (hex)", "natural_convection_cavity", runs, grid, validation, surrogate)
    rec["source"] = "docs/api/cfd/cases/mesh_topology/results/cavity/hex_{fine,medium,coarse}.json"
    return rec


def ht01_case() -> dict:
    res = json.loads((HT01 / "results.json").read_text(encoding="utf-8"))
    cfg = yaml.safe_load((HT01 / "case.yaml").read_text(encoding="utf-8"))
    geo = cfg["geometry_m"]
    volume = geo["width"] * geo["height"] * geo["depth"]
    g = res["grids"]
    runs = [{"name": lv, "inflow": g[lv]["heat_hot_w"], "outflow": -g[lv]["heat_cold_w"],
             "recorded_pct": g[lv]["heat_balance_pct"]} for lv in LEVELS]
    h = [ag.representative_size(g[lv]["manifest"]["cells"], volume, dims=3) for lv in LEVELS]
    grid = {"nusselt": {"h": h, "f": [g[lv]["nusselt"] for lv in LEVELS]}}
    validation = {"nusselt": {"D": res["nusselt_reference"], "u_input": None, "u_D": None,
                              "basis": "ERCOFTAC UFR 4-10 mean Nu 5.85 (case.yaml); u_input and u_D not stated "
                                       "in the source and must be stated before a comparison"}}
    rec = ag.gate("HT-01 tall cavity", "natural_convection_cavity", runs, grid, validation, surrogate=None)
    rec["source"] = "docs/domains/cfd/runs/ht-01-tall-cavity/results.json (driver ht01_tall_cavity.py)"
    return rec


def dc07b_case() -> dict:
    d = json.loads((OUT / "dc07b_records.json").read_text(encoding="utf-8"))
    runs = [{"name": r["name"], "inflow": r["server_heat_w"], "outflow": r["cooler_heat_w"],
             "recorded_pct": r["recorded_heat_balance_pct"]} for r in d["runs"]]
    rec = ag.gate("DC-07b cooler boundary", "room_airflow", runs, grid=None, validation=None, surrogate=None)
    rec["source"] = (f"PR #{d['source']['pull_request']} at {d['source']['commit'][:9]}, "
                     f"{d['source']['record']} (trimmed copy: dc07b_records.json)")
    return rec


def lookup_demo() -> dict:
    """The square-cavity table asked about HT-01: its Rayleigh number is inside the table, its shape is not."""
    guard = dvd_guard()
    cfg = yaml.safe_load((HT01 / "case.yaml").read_text(encoding="utf-8"))
    res = json.loads((HT01 / "results.json").read_text(encoding="utf-8"))
    aspect = cfg["geometry_m"]["height"] / cfg["geometry_m"]["width"]
    return {"inside": guard.check({"rayleigh": 1e5, "aspect_ratio": 1.0}),
            "ht01": guard.check({"rayleigh": res["rayleigh_cfd"], "aspect_ratio": aspect}),
            "above_table": guard.check({"rayleigh": 1e7, "aspect_ratio": 1.0})}


def all_cases() -> dict:
    return {"mesh_topology_cavity_hex": mesh_topology_case(), "ht01_tall_cavity": ht01_case(),
            "dc07b_cooler_boundary": dc07b_case(), "lookup_demo": lookup_demo()}


def _g(x, nd=4):
    return "n/a" if x is None else f"{x:.{nd}g}"


def tables(cases: dict) -> str:
    lines = ["| Case | Verdict | 1 Balance | 2 Grid (GCI) | 3 Validation (V&V 20) | 4 Range guard |",
             "|---|---|---|---|---|---|"]
    for key in ("mesh_topology_cavity_hex", "ht01_tall_cavity", "dc07b_cooler_boundary"):
        c = cases[key]
        ch = c["checks"]
        lines.append(f"| {c['case']} | **{c['verdict']}** | {ch['balance']['status']} | {ch['grid']['status']} "
                     f"| {ch['validation']['status']} | {ch['range_guard']['status']} |")
    lines += ["", "Balance per run:", "", "| Case | Run | Imbalance (%) | Limit (%) | Status |", "|---|---|---:|---:|---|"]
    for key in ("mesh_topology_cavity_hex", "ht01_tall_cavity", "dc07b_cooler_boundary"):
        for r in cases[key]["checks"]["balance"]["runs"]:
            lines.append(f"| {cases[key]['case']} | {r['name']} | {_g(r['imbalance_pct'])} | {r['limit_pct']} "
                         f"| {r['status']} |")
    lines += ["", "Grid and validation per quantity:", "",
              "| Case | Quantity | Observed p | GCI fine (%) | u_num | Grid | E | u_val | Model error resolved | "
              "Validation |", "|---|---|---:|---:|---:|---|---:|---:|---|---|"]
    for key in ("mesh_topology_cavity_hex", "ht01_tall_cavity"):
        c = cases[key]
        for q, g in c["checks"]["grid"].get("quantities", {}).items():
            v = c["checks"]["validation"].get("quantities", {}).get(q, {})
            lines.append(f"| {c['case']} | {q} | {_g(g['observed_order'])} | {_g(g['gci_fine_capped_pct'])} "
                         f"| {_g(g['u_num'])} | {g['status']} | {_g(v.get('E'))} | {_g(v.get('u_val'))} "
                         f"| {v.get('model_error_resolved', 'n/a')} | {v.get('status', 'n/a')} |")
    return "\n".join(lines) + "\n"


def main() -> int:
    cases = all_cases()
    (OUT / "verdicts.json").write_text(json.dumps(cases, indent=1) + "\n", encoding="utf-8", newline="\n")
    (OUT / "verdicts.md").write_text(tables(cases), encoding="utf-8", newline="\n")
    for key in ("mesh_topology_cavity_hex", "ht01_tall_cavity", "dc07b_cooler_boundary"):
        print(f"{cases[key]['case']}: {cases[key]['verdict']}")
        for r in cases[key]["reasons"]:
            print("   ", r)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
