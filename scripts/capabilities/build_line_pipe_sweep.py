"""Export the API 5L line pipe comparison as a single static JSON table.

Run from the repository root with src on PYTHONPATH. Each row has a vector
of required walls in checks order. utilisation[check][wall] uses the same
check order and the ascending, alias-grouped walls of the selected NPS.
Governing indices refer to checks. A null result has a corresponding error.
"""

import argparse
import json
import math
from itertools import product
from pathlib import Path

from digitalmodel import materials as catalog
from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    WallThicknessAnalyzer,
)
from digitalmodel.subsea.pipeline.pipeline_pressure import GAMMA_INC, api_water_pressure

SIZES = [int(n) for n in catalog.list_nps() if 4 <= n <= 36]
GRADES = ("B", "X42", "X46", "X52", "X56", "X60", "X65", "X70", "X80")
PRESSURES = (5, 15, 30)
DEPTHS = (10, 500, 1500)
EXAMPLE = "X65 (worked)"
CODES = (
    DesignCode.API_RP_1111,
    DesignCode.DNV_ST_F101,
    DesignCode.ASME_B31_4,
    DesignCode.ASME_B31_8,
)
STATES = ("pressure", "collapse", "propagation")
CHECKS = [
    {
        "code": code.value,
        "state": state,
        "key": key,
        "api_proxy": code in (DesignCode.ASME_B31_4, DesignCode.ASME_B31_8)
        and state != "pressure",
    }
    for code in CODES
    for state, key in zip(
        STATES,
        ("pressure_containment", "collapse", "propagation_buckling")
        if code == DesignCode.DNV_ST_F101
        else ("burst", "collapse", "propagation"),
        strict=True,
    )
]


def catalogue(nps):
    aliases = {}
    for label in catalog.available_schedules(nps):
        mm = round(catalog.wt_for_schedule(nps, label) * 25.4, 4)
        aliases.setdefault(mm, []).append(label)
    return {
        "od_mm": round(catalog.od_for_nps(nps) * 25.4, 4),
        "walls": [{"mm": mm, "labels": aliases[mm]} for mm in sorted(aliases)],
    }


def materials():
    profiles = {}
    for name in GRADES:
        grade = catalog.get(name)
        profiles[name] = {"smys_mpa": grade.smys_mpa, "smts_mpa": grade.smts_mpa}
    # Keep the original worked inputs separate from the API 5L SI minima.
    profiles[EXAMPLE] = {"smys_mpa": 448.16, "smts_mpa": 530.9}
    return profiles


def required_wall(utilisation, od_mm):
    """Return the passing side of a verified fail/pass bracket, in mm."""
    low, high = 0.1, od_mm / 2 - 0.1
    if utilisation(low) <= 1 or utilisation(high) > 1:
        raise ValueError("required wall outside search bracket")
    while high - low > 1e-7:
        mid = (low + high) / 2
        if utilisation(mid) <= 1:
            high = mid
        else:
            low = mid
    return high


def evaluate(pipe, steel, check, load):
    """Run one check for either design pressure (MPa) or water depth (m)."""
    code = DesignCode(check["code"])

    def utilisation(mm):
        if check["state"] == "pressure":
            factor = GAMMA_INC if code == DesignCode.DNV_ST_F101 else 1
            loads = DesignLoads(internal_pressure=load * factor * 1e6)
        else:
            loads = DesignLoads(external_pressure=api_water_pressure(load) * 1e6)
        geometry = PipeGeometry(pipe["od_mm"] / 1000, mm / 1000)
        result = WallThicknessAnalyzer(geometry, steel, loads, DesignFactors(), code)
        value = result.perform_analysis().checks[check["key"]]
        if not math.isfinite(value) or value < 0:
            raise ValueError(f"invalid utilisation {value}")
        return value

    errors = []

    def attempt(wall_mm=None):
        try:
            if wall_mm is None:
                return required_wall(utilisation, pipe["od_mm"])
            return utilisation(wall_mm)
        except Exception as exc:
            # Preserve other checks and wall results even when one solve fails.
            errors.append({"wall_mm": wall_mm, "error": f"{type(exc).__name__}: {exc}"})
            return None

    required = attempt()
    values = [attempt(wall["mm"]) for wall in pipe["walls"]]
    return required, values, errors


def case(nps, profile, pressure, depth, results):
    required, utilisation, failures = zip(*results, strict=True)
    errors = [
        dict(error, check=i) for i, group in enumerate(failures) for error in group
    ]

    def governing(indices):
        if any(required[i] is None for i in indices):
            return None
        largest = max(required[i] for i in indices)
        return [i for i in indices if required[i] == largest]

    # Compare full precision values before any display rounding. A failed
    # evaluation cannot establish a passing wall or a lightest schedule.
    passing = [
        None if None in values else max(values) <= 1
        for values in zip(*utilisation, strict=True)
    ]
    return {
        "nps": nps,
        "grade": profile,
        "pressure_mpa": pressure,
        "depth_m": depth,
        "required_mm": [None if t is None else round(t, 7) for t in required],
        "utilisation": [
            [None if u is None else float(f"{u:.9g}") for u in values]
            for values in utilisation
        ],
        "governing_by_code": {
            code.value: governing(
                [i for i, c in enumerate(CHECKS) if c["code"] == code.value]
            )
            for code in CODES
        },
        "governing": governing([i for i, c in enumerate(CHECKS) if not c["api_proxy"]]),
        "passing": passing,
        "errors": errors,
    }


def sweep():
    pipes = {n: catalogue(n) for n in SIZES}
    profiles = materials()
    rows = []
    for (nps, pipe), (profile, strengths) in product(pipes.items(), profiles.items()):
        steel = PipeMaterial(
            profile.split()[0], strengths["smys_mpa"] * 1e6, strengths["smts_mpa"] * 1e6
        )
        # The shallow internal case is independent of depth. The empty
        # external case is independent of design pressure.
        checks = [
            {
                load: evaluate(pipe, steel, check, load)
                for load in (PRESSURES if check["state"] == "pressure" else DEPTHS)
            }
            for check in CHECKS
        ]
        for pressure, depth in product(PRESSURES, DEPTHS):
            results = [
                values[pressure if check["state"] == "pressure" else depth]
                for check, values in zip(CHECKS, checks, strict=True)
            ]
            rows.append(case(nps, profile, pressure, depth, results))
    return {
        "pipes": pipes,
        "grades": profiles,
        "pressures_mpa": PRESSURES,
        "depths_m": DEPTHS,
        "checks": CHECKS,
        "combined_loading": {
            code.value: (
                "excluded: simplified interaction, no moment or tension case"
                if code == DesignCode.DNV_ST_F101
                else "not covered by strategy"
            )
            for code in CODES
        },
        "rows": rows,
    }


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    table = sweep()
    args.output.write_text(
        json.dumps(table, allow_nan=False, separators=(",", ":")) + "\n",
        encoding="utf-8",
    )
    print(
        len(table["rows"]),
        "cases,",
        sum(bool(r["errors"]) for r in table["rows"]),
        "cases with errors",
    )
