"""Export the API 5L line pipe comparison as a single static JSON table.

Run from the repository root with src on PYTHONPATH. Each row has a vector
of required walls in checks order. utilisation[check][wall] uses the same
check order and the ascending, alias-grouped walls of the selected NPS.
Governing indices refer to checks. A null result has a corresponding entry
in errors (the calculation failed) or unsupported (the equation is used
outside its stated range of application).

Three checks differ from the strategy engine defaults (see BASIS):
API RP 1111 collapse uses f_o = 0.70 for seamless pipe, DNV-ST-F101
collapse uses p_c(t1) and f_y = alpha_U SMYS, and DNV-ST-F101 propagation
uses f_y = alpha_U SMYS and is valid only for 15 < D/t2 < 45.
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
# API RP 1111 collapse factor f_o for seamless or ERW pipe. The strategy
# engine default (0.80) is replaced by rescaling its design resistance.
API_COLLAPSE_FACTOR = 0.70
# DNV-ST-F101 material strength factor alpha_U without supplementary
# requirement U: characteristic yield f_y = alpha_U * SMYS (no de-rating).
ALPHA_U = 0.96
# DNV-ST-F101 propagation pressure equation range of application.
DNV_PROPAGATION_D_OVER_T2 = (15, 45)
BASIS = {
    "api_collapse_factor": API_COLLAPSE_FACTOR,
    "dnv_alpha_u": ALPHA_U,
    "dnv_collapse_wall": "t1",
    "dnv_propagation_d_over_t2": DNV_PROPAGATION_D_OVER_T2,
}


class Unsupported(ValueError):
    """The equation is outside its stated range of application."""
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

    dnv = code == DesignCode.DNV_ST_F101

    def utilisation(mm):
        if check["state"] == "pressure":
            factor = GAMMA_INC if dnv else 1
            loads = DesignLoads(internal_pressure=load * factor * 1e6)
        else:
            loads = DesignLoads(external_pressure=api_water_pressure(load) * 1e6)
        geometry = PipeGeometry(pipe["od_mm"] / 1000, mm / 1000)
        material = steel
        if dnv and check["state"] == "collapse":
            # Evaluate the engine on t1 and f_y = alpha_U SMYS. With no
            # corrosion or tolerance on this geometry, the engine's t2 is t1.
            geometry = PipeGeometry(pipe["od_mm"] / 1000, geometry.t1)
            material = PipeMaterial(
                steel.grade, steel.smys * ALPHA_U, steel.smts * ALPHA_U
            )
        result = WallThicknessAnalyzer(geometry, material, loads, DesignFactors(), code)
        analysis = result.perform_analysis()
        value = analysis.checks[check["key"]]
        if not math.isfinite(value) or value < 0:
            raise ValueError(f"invalid utilisation {value}")
        if check["state"] == "collapse" and not dnv:
            # The design resistance is linear in the collapse factor.
            value *= analysis.details[check["key"]]["f_c"] / API_COLLAPSE_FACTOR
        if dnv and check["state"] == "propagation":
            value /= ALPHA_U  # p_pr is linear in f_y
        return value

    def supported(mm):
        """Raise Unsupported outside the DNV propagation range."""
        if dnv and check["state"] == "propagation":
            low, high = DNV_PROPAGATION_D_OVER_T2
            ratio = pipe["od_mm"] / mm
            if not low < ratio < high:
                raise Unsupported(f"D/t2 = {ratio:.4g} outside {low} < D/t2 < {high}")

    errors, unsupported = [], []

    def attempt(wall_mm=None):
        try:
            if wall_mm is None:
                value = required_wall(utilisation, pipe["od_mm"])
                supported(value)
                return value
            value = utilisation(wall_mm)
            supported(wall_mm)
            return value
        except Unsupported as exc:
            unsupported.append({"wall_mm": wall_mm, "reason": str(exc)})
            return None
        except Exception as exc:
            # Preserve other checks and wall results even when one solve fails.
            errors.append({"wall_mm": wall_mm, "error": f"{type(exc).__name__}: {exc}"})
            return None

    required = attempt()
    values = [attempt(wall["mm"]) for wall in pipe["walls"]]
    return required, values, errors, unsupported


def case(nps, profile, pressure, depth, results):
    required, utilisation, failures, outside = zip(*results, strict=True)
    errors = [
        dict(error, check=i) for i, group in enumerate(failures) for error in group
    ]
    unsupported = [
        dict(entry, check=i) for i, group in enumerate(outside) for entry in group
    ]

    def governing(indices, partial=False):
        if partial:
            indices = [i for i in indices if required[i] is not None]
        if not indices or any(required[i] is None for i in indices):
            return None
        largest = max(required[i] for i in indices)
        return [i for i in indices if required[i] == largest]

    independent = [i for i, c in enumerate(CHECKS) if not c["api_proxy"]]

    # Compare full precision values before any display rounding. A wall that
    # fails any evaluated check fails. Otherwise a failed or unsupported
    # evaluation leaves the wall open (null).
    def verdict(values):
        known = [u for u in values if u is not None]
        if known and max(known) > 1:
            return False
        return None if len(known) < len(values) else True

    passing = [verdict(values) for values in zip(*utilisation, strict=True)]
    # The lightest passing wall needs every thinner wall to be a known fail.
    first = next((j for j, p in enumerate(passing) if p is not False), None)
    lightest = first if first is not None and passing[first] else None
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
        "governing": governing(independent),
        # Largest independent requirement among the checks with a result. It
        # differs from governing only when a check is unsupported or failed.
        "governing_supported": governing(independent, partial=True),
        "passing": passing,
        "lightest": lightest,
        "errors": errors,
        "unsupported": unsupported,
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
        "basis": BASIS,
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
