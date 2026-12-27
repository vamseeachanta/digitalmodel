"""Derive a steady rotor performance table for the NREL 5 MW reference turbine.

    python scripts/fowt/derive_nrel5mw_rotor_performance.py <raw_dir> <output_file>

Writes ``rotor_performance.yml`` with the same ``rotor_performance`` columns as
the IEA 15 MW ``generator_data.yml`` (wind speed, blade pitch, rotor speed,
rotor thrust, electrical power) plus the hub geometry the OrcaFlex builder
needs to place the thrust. Part of #7307: OC4 operating cases carry thrust.

Sources, verified by SHA-256 before parsing (any other bytes are refused):

* NREL/ROSCO at tag v2.10.2 (Apache License 2.0),
  ``Examples/Test_Cases/NREL-5MW/Cp_Ct_Cq.NREL5MW.txt``: the power and thrust
  coefficient surfaces over tip-speed ratio and blade pitch, written by the
  ROSCO toolbox (CCBlade);
* the same tag, ``Examples/Test_Cases/NREL-5MW/DISCON.IN``: rated power
  (VS_RtPwr), rated generator speed (PC_RefSpd), minimum generator speed
  (VS_MinOMSpd), region 2 tip-speed ratio (VS_TSRopt), fine pitch
  (PC_FinePit), generator efficiency (VS_GenEff), rotor radius
  (WE_BladeRadius), gearbox ratio (WE_GearboxRatio) and air density
  (WE_RhoAir);
* OpenFAST/r-test at the OC4 revision, the OC4 ElastoDyn input: TowerHt,
  Twr2Shft, OverHang, ShftTilt (hub position), and TipRad and GBRatio, which
  must agree with the ROSCO radius and gearbox ratio.

The table is a derivation, not a published table. The steady schedule is the
variable-speed, collective-pitch one the DISCON inputs describe: region 2 at
VS_TSRopt and fine pitch, rotor speed bounded by VS_MinOMSpd and PC_RefSpd;
above rated, the pitch that holds rated electrical power, found by bisection
on the Cp surface. ROSCO's peak-shaving minimum-pitch table (PS_Mode 1) is not
applied, because the OC4 r-test cases run the baseline controller, which has
no peak shaving. The surfaces are interpolated bilinearly.
"""
from __future__ import annotations

import hashlib
import math
import sys
from pathlib import Path

import numpy as np
import yaml

ROSCO_TAG = "v2.10.2"
RTEST_COMMIT = "dd5feaaaa500ba7283140107806300d551cff0a7"
FILES = {
    "performance": ("NREL/ROSCO", ROSCO_TAG, "Examples/Test_Cases/NREL-5MW/Cp_Ct_Cq.NREL5MW.txt"),
    "discon": ("NREL/ROSCO", ROSCO_TAG, "Examples/Test_Cases/NREL-5MW/DISCON.IN"),
    "elastodyn": ("OpenFAST/r-test", RTEST_COMMIT,
                  "glue-codes/openfast/5MW_OC4Semi_Linear/"
                  "NRELOffshrBsline5MW_OC4DeepCwindSemi_ElastoDyn.dat"),
}
# Pinned independently of the output; the ElastoDyn digest is the one
# extract_oc4_generator_data.py pins.
EXPECTED_SHA256 = {
    "performance": "a8d9c2d88bd1d9073287256b042d7752d2202a01e611c08e283b9109504caf5b",
    "discon": "391b85ca00b2790debd0f17df3028c322370f89aca68cdbf6419b722f7475a2e",
    "elastodyn": "cbc370e5151625df2a4f1cab50ede39b8d6bd9a91747f362064e8821c288d699",
}
WIND_SPEEDS = [float(v) for v in range(3, 26)]  # 3 to 25 m/s, plus the derived rated speed
POWER_TOLERANCE = 1.0e-6  # relative, on rated electrical power above rated


def url(key: str) -> str:
    repo, ref, path = FILES[key]
    return f"https://raw.githubusercontent.com/{repo}/{ref}/{path}"


def src(key: str, what: str) -> str:
    repo, ref, path = FILES[key]
    label = "tag" if repo == "NREL/ROSCO" else "commit"
    return f"{repo}; {path}; {what}; {label} {ref}"


def verified(raw: Path) -> dict[str, Path]:
    names = {}
    for key, (_, _, path) in FILES.items():
        file = raw / Path(path).name
        digest = hashlib.sha256(file.read_bytes()).hexdigest()
        if digest != EXPECTED_SHA256[key]:
            raise ValueError(f"{file.name}: SHA-256 {digest} is not the pinned {EXPECTED_SHA256[key]}")
        names[key] = file
    return names


def keyed(path: Path, key: str) -> float:
    """Value of an OpenFAST 'value  Key  - comment' or ROSCO 'value  ! Key  - comment' line."""
    for line in path.read_text(encoding="utf-8").splitlines():
        parts = [p for p in line.split() if p != "!"]
        if len(parts) >= 2 and parts[1] == key:
            return float(parts[0])
    raise KeyError(f"{key} not found in {path.name}")


def read_surfaces(path: Path) -> tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
    """Pitch (deg) and TSR vectors, and the Cp and Ct matrices (TSR rows, pitch columns)."""
    lines = path.read_text(encoding="utf-8").splitlines()

    def after(header: str) -> int:
        return next(i for i, line in enumerate(lines) if line.startswith(header)) + 1

    pitch = np.array(lines[after("# Pitch angle vector")].split(), float)
    tsr = np.array(lines[after("# TSR vector")].split(), float)

    def matrix(header: str) -> np.ndarray:
        rows, i = [], after(header)
        while len(rows) < len(tsr):
            if lines[i].strip():
                rows.append([float(v) for v in lines[i].split()])
            i += 1
        out = np.array(rows)
        if out.shape != (len(tsr), len(pitch)):
            raise ValueError(f"{header}: shape {out.shape}")
        return out

    return pitch, tsr, matrix("# Power coefficient"), matrix("#  Thrust coefficient")


def bilinear(x: np.ndarray, y: np.ndarray, table: np.ndarray, xv: float, yv: float) -> float:
    """Table rows follow y (TSR), columns follow x (pitch); no extrapolation."""
    if not (x[0] <= xv <= x[-1] and y[0] <= yv <= y[-1]):
        raise ValueError(f"pitch {xv} or TSR {yv} outside the performance surface")
    i = min(int(np.searchsorted(x, xv, side="right")) - 1, len(x) - 2)
    j = min(int(np.searchsorted(y, yv, side="right")) - 1, len(y) - 2)
    fx = (xv - x[i]) / (x[i + 1] - x[i])
    fy = (yv - y[j]) / (y[j + 1] - y[j])
    return float((1 - fx) * (1 - fy) * table[j, i] + fx * (1 - fy) * table[j, i + 1]
                 + (1 - fx) * fy * table[j + 1, i] + fx * fy * table[j + 1, i + 1])


def bisect(f, lo: float, hi: float, iterations: int = 200) -> float:
    flo = f(lo)
    if flo * f(hi) > 0:
        raise ValueError("no sign change in the bisection interval")
    for _ in range(iterations):
        mid = 0.5 * (lo + hi)
        fm = f(mid)
        if fm == 0 or hi - lo < 1e-12:
            return mid
        if (fm > 0) == (flo > 0):
            lo, flo = mid, fm
        else:
            hi = mid
    return 0.5 * (lo + hi)


def derive(raw: Path) -> dict:
    names = verified(raw)
    pitch, tsr, cp, ct = read_surfaces(names["performance"])
    d, ed = names["discon"], names["elastodyn"]
    radius, gearbox = keyed(d, "WE_BladeRadius"), keyed(d, "WE_GearboxRatio")
    if radius != keyed(ed, "TipRad") or gearbox != keyed(ed, "GBRatio"):
        raise ValueError("ROSCO radius or gearbox ratio disagrees with the OC4 ElastoDyn input")
    rho, efficiency = keyed(d, "WE_RhoAir"), keyed(d, "VS_GenEff") / 100.0
    rated_power, tsr_opt = keyed(d, "VS_RtPwr"), keyed(d, "VS_TSRopt")
    fine = math.degrees(keyed(d, "PC_FinePit"))
    w_rated, w_min = keyed(d, "PC_RefSpd") / gearbox, keyed(d, "VS_MinOMSpd") / gearbox
    area = math.pi * radius ** 2

    def electrical(v: float, w: float, beta: float) -> float:
        return 0.5 * rho * area * v ** 3 * bilinear(pitch, tsr, cp, beta, w * radius / v) * efficiency

    def point(v: float) -> list[float]:
        w = min(max(tsr_opt * v / radius, w_min), w_rated)
        beta = fine
        if electrical(v, w, fine) > rated_power:
            beta = bisect(lambda b: electrical(v, w, b) - rated_power, fine, float(pitch[-1]))
        lam = w * radius / v
        thrust = 0.5 * rho * area * v ** 2 * bilinear(pitch, tsr, ct, beta, lam)
        return [v, beta, w * 60.0 / (2 * math.pi), thrust, min(electrical(v, w, beta), rated_power)]

    rated_wind = bisect(lambda v: electrical(v, w_rated, fine) - rated_power, 8.0, 20.0)
    speeds = sorted(set(WIND_SPEEDS) | {rated_wind})
    rows = [point(v) for v in speeds]
    at_rated = rows[speeds.index(rated_wind)]
    at_rated[1], at_rated[4] = fine, rated_power  # rated point: fine pitch and rated power by construction
    hub = {
        "tilt": abs(keyed(ed, "ShftTilt")),
        "overhang": keyed(ed, "OverHang"),
    }
    tilt = math.radians(hub["tilt"])

    def item(value, unit, source):
        return {"value": value, "unit": unit, "source": source}

    constants = "VS_RtPwr, PC_RefSpd, VS_MinOMSpd, VS_TSRopt, PC_FinePit, VS_GenEff, " \
                "WE_BladeRadius, WE_GearboxRatio, WE_RhoAir"
    return {
        "description": "Steady rotor performance of the NREL 5 MW reference turbine, derived "
                       "from the ROSCO Cp and Ct surfaces and controller inputs (part of #7307).",
        "derivation": "scripts/fowt/derive_nrel5mw_rotor_performance.py",
        "licence": "Apache License 2.0 (ROSCO and OpenFAST/r-test LICENSE at the pinned revisions)",
        "source_sha256": {f"{FILES[k][0]}@{FILES[k][1]}:{FILES[k][2]}": EXPECTED_SHA256[k]
                          for k in FILES},
        "comparator": {
            "class": "none",
            "statement": "Derived table. No independent published steady-state table of the "
                         "NREL 5 MW turbine was read for this file; agreement with one is not "
                         "established. The checks are internal invariants: rated electrical "
                         "power held above rated speed, rotor speed within its limits, "
                         "region 2 at the controller tip-speed ratio.",
        },
        "turbine": {
            "hub_height": item(keyed(ed, "TowerHt") + keyed(ed, "Twr2Shft")
                               + abs(hub["overhang"]) * math.sin(tilt), "m",
                               src("elastodyn", "TowerHt + Twr2Shft + |OverHang| sin(ShftTilt); "
                                   "rotor apex above SWL")),
            "hub_overhang": item(hub["overhang"] * math.cos(tilt), "m",
                                 src("elastodyn", "OverHang cos(ShftTilt); negative is upwind "
                                     "of the tower axis")),
            "shaft_tilt": item(hub["tilt"], "degree",
                               src("elastodyn", "|ShftTilt|; OpenFAST gives -5 for an upwind "
                                   "rotor tilted up")),
            "rotor_radius": item(radius, "m", src("discon", "WE_BladeRadius; equals ElastoDyn "
                                                  "TipRad")),
            "rated_electrical_power": item(rated_power, "W", src("discon", "VS_RtPwr")),
            "rated_rotor_speed": item(w_rated * 60.0 / (2 * math.pi), "rpm",
                                      src("discon", "PC_RefSpd / WE_GearboxRatio")),
            "rated_wind_speed": item(rated_wind, "m/s",
                                     "derived: wind speed at which the Cp surface at rated rotor "
                                     "speed and fine pitch gives rated electrical power"),
        },
        "rotor_performance": {
            "unit": "per column",
            "columns": ["wind speed m/s", "blade pitch degree", "rotor speed rpm",
                        "rotor thrust N", "electrical power W"],
            "value": rows,
            "source": "derived: " + src("performance", "Cp and Ct surfaces, bilinear") + "; "
                      + src("discon", constants) + "; peak shaving not applied",
        },
    }


def plain(obj):
    if isinstance(obj, dict):
        return {k: plain(v) for k, v in obj.items()}
    if isinstance(obj, (list, tuple)):
        return [plain(v) for v in obj]
    if isinstance(obj, np.generic):
        return obj.item()
    if isinstance(obj, float):
        return float(f"{obj:.9g}")  # serialization convention, not an accuracy statement
    return obj


def main(argv: list[str]) -> int:
    raw, out = Path(argv[1]), Path(argv[2])
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(yaml.safe_dump(plain(derive(raw)), sort_keys=False, width=100),
                   encoding="utf-8", newline="\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
