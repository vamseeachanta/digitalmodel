"""Run the licence-free checks for the IEA 15 MW / VolturnUS-S fowt model.

    python scripts/fowt/run_iea15_checks.py

Writes ``docs/domains/orcaflex/examples/fowt/iea15-volturnus-s/results.json``:
the computed values, each comparison with its comparator, source and
tolerance, the mass basis against the published design, and the atlas
readout. No licensed solver is used.
"""
from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pandas as pd

from digitalmodel.floating_wind.fowt_static_checks import run_checks
from digitalmodel.floating_wind.iea15_mass_basis import mass_basis
from digitalmodel.floating_wind.iea15_orcaflex_spec import build_spec, load_sources

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "docs" / "domains" / "orcaflex" / "examples" / "fowt" / "iea15-volturnus-s" / "results.json"
PREVIOUS = ROOT / "docs" / "reports" / "fowt-volturnus-mooring-analysis.manifest.json"
ATLAS = ROOT / "atlases" / "fowt_mooring"
ALLEN = "Allen et al. (2020), NREL/TP-5000-76773"
BEM = "repository quasi-static analysis (#2473), docs/reports/fowt-volturnus-mooring-analysis.manifest.json"


def compare(quantity: str, unit: str, computed: float, comparator: float, source: str,
            tolerance: float | None, absolute: bool = False) -> dict:
    """One comparison. ``deviation`` is relative, or in ``unit`` when ``absolute``."""
    computed, comparator = float(computed), float(comparator)
    deviation = computed - comparator if absolute else (computed - comparator) / comparator
    return {"quantity": quantity, "unit": unit, "computed": computed, "comparator": comparator,
            "comparator_source": source, "tolerance": tolerance,
            "tolerance_kind": "absolute" if absolute else "relative", "deviation": deviation,
            "within_tolerance": None if tolerance is None else bool(abs(deviation) <= tolerance)}


def atlas_readout(offset: float) -> dict:
    default = (ATLAS / "default.txt").read_text().strip()
    grid = pd.read_parquet(ATLAS / default / "grid.parquet")
    out = {}
    for limit, rows in grid.groupby("mbr_limit_m"):
        rows = rows.sort_values("watch_circle_radius")
        out[f"{limit:g}"] = float(np.interp(offset, rows["watch_circle_radius"],
                                            rows["mbr_utilisation"]))
    return {"atlas": f"atlases/fowt_mooring/{default}", "watch_circle_radius": offset,
            "mbr_utilisation_by_mbr_limit_m": out}


def build_results(basis: dict, data: dict) -> dict:
    spec = build_spec(basis, data)
    turbine = data["turbine"]
    thrust = basis["turbine"]["rated_rotor_thrust"]["value"]
    hub = [turbine["hub_overhang"]["value"], 0.0, turbine["hub_height"]["value"]]
    tilt = turbine["shaft_tilt"]["value"]
    r = run_checks(spec, data, thrust, hub, tilt)
    previous = json.loads(PREVIOUS.read_text(encoding="utf-8"))["results"]
    published = basis["published"]
    periods = r["natural"]["periods"]
    still, loaded, held = r["still_water"], r["loaded_free"], r["loaded_surge_only"]
    operating = next(c for c in previous["cases"] if c["sea"] == "operating"
                     and c["state"] == "intact" and c["heading"] == 0.0)
    hydro = spec["fowt"]["hull"]["hydrostatic_stiffness_excluding_gravity"]
    masses = mass_basis(spec, basis)
    comparisons = [
        compare("System mass", "kg", masses["system_mass"], published["system_mass"]["value"],
                f"{ALLEN}, Table 1", 0.01),
        compare("Still-water heave with the system mass of Allen Table 1", "m",
                masses["still_water_heave_at_published_mass"], masses["published_draft_heave"],
                f"{ALLEN}, section 1 and Table 1 (20 m draft, 6,065 kN vertical pretension)",
                masses["draft_tolerance"], absolute=True),
        compare("Mooring vertical pretension, all lines", "N", masses["vertical_pretension"],
                masses["published_vertical_pretension"], f"{ALLEN}, section 1", 0.02),
        compare("Displaced volume", "m3", spec["fowt"]["hull"]["displaced_volume"],
                published["displacement"]["value"], f"{ALLEN}, Table 2", 0.01),
        compare("Heave hydrostatic stiffness", "N/m", hydro[0][0] * 1000.0,
                published["hydrostatic_stiffness"]["value"][2], f"{ALLEN}, Table 3", 0.02),
        compare("Pitch hydrostatic stiffness, weight term excluded", "N m/rad",
                hydro[2][2] * 1000.0, published["hydrostatic_stiffness"]["value"][4],
                f"{ALLEN}, Table 3", 0.03),
    ]
    for k, line in enumerate(still["lines"]):
        comparisons.append(compare(f"Still-water fairlead tension, line {k + 1}", "N",
                                   line["tension"], basis["mooring"]["published_pretension"]["value"],
                                   f"{ALLEN}, Table 6", 0.02))
    for k, tension in enumerate(masses["fairlead_tensions_undisplaced"]):
        comparisons.append(compare(f"Fairlead tension at the undisplaced position, line {k + 1}",
                                   "N", tension, basis["mooring"]["published_pretension"]["value"],
                                   f"{ALLEN}, Table 6", 0.02))
    index = {"surge": 0, "heave": 2, "pitch": 4, "yaw": 5}
    tolerance = {"surge": 0.10, "heave": 0.05, "pitch": 0.05, "yaw": 0.10}
    for mode, i in index.items():
        comparisons.append(compare(f"Natural period, {mode}", "s", periods[mode],
                                   published["natural_periods"]["value"][i],
                                   f"{ALLEN}, Table 11 (frequency to 0.001 Hz, inverted)",
                                   tolerance[mode]))
        comparisons.append(compare(f"Natural period, {mode}", "s", periods[mode],
                                   previous["periods"]["at_tower_top"][i], BEM, 0.02))
    comparisons.append(compare("Mean surge at rated thrust, rotations and draft held", "m",
                               held["position"][0], operating["mean"][0], BEM, 0.05))
    return {
        "description": "Licence-free checks of the generated IEA 15 MW / VolturnUS-S fowt "
                       "model (rigid representation). SI units.",
        "qualification": {
            "readiness": basis["qualification"]["readiness"],
            "use_for_analysis": basis["qualification"]["use_for_analysis"],
            "radiation": "43 of 100 finite periods retained. All four modal added masses "
                         "interpolate between zero frequency and the 13.96263 s sample. "
                         "Dynamic response across excluded periods is not established.",
            "natural_periods": "The system inertia, and so the pitch and yaw periods "
                               "and, through coupling, the surge period, uses the adopted tower-top reading of the RNA "
                               "inertia tensor, which is assumed: the published tensors "
                               "disagree and the discrepancy is unresolved (basis.yml "
                               "qualification).",
        },
        "gravity": spec["fowt"]["gravity"],
        "rated_thrust": thrust,
        "hub_position": hub,
        "shaft_tilt_deg": tilt,
        "net_buoyancy_minus_weight": r["net_buoyancy"],
        "still_water": {
            "surge": still["position"][0], "heave": still["position"][2],
            "pitch_deg": math.degrees(still["position"][4]),
            "lines": still["lines"],
        },
        "natural_periods": periods,
        "mooring_stiffness_diagonal": np.diag(r["natural"]["mooring_stiffness"]).tolist(),
        "rated_thrust_free": {
            "surge": loaded["position"][0], "heave": loaded["position"][2],
            "pitch_deg": math.degrees(loaded["position"][4]), "lines": loaded["lines"],
        },
        "rated_thrust_surge_only": {"surge": held["position"][0], "lines": held["lines"]},
        "mass_basis": masses,
        "comparisons": comparisons,
        "atlas": atlas_readout(loaded["position"][0]),
    }


def main() -> int:
    result = build_results(*load_sources())
    OUT.write_text(json.dumps(result, indent=1) + "\n", encoding="utf-8", newline="\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
