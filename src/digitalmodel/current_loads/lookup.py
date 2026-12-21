"""CSV lookup table of current drag on a unit vertical member.

Rows: profile type x water depth x depth below surface x surface speed.
Basis: D = 1 m, Cd = 1.0, rho = 1025 kg/m3. Scale linearly by Cd x D for
another member. Columns:

* ``f_at_depth_N_per_m``  drag per metre at the row depth;
* ``force_0_to_depth_kN`` force on a member from the surface to the row depth;
* ``moment_seabed_kNm``   moment of that force about the seabed;
* ``total_force_kN``, ``total_moment_seabed_kNm`` the same for the full column.

Regenerate with ``python -m digitalmodel.current_loads.lookup <out.csv>``.
Use ``--verification`` for the separate force comparison on one metre.
"""

from __future__ import annotations

import argparse
import csv
from pathlib import Path

from digitalmodel.current_loads.codes import NOT_ESTABLISHED, PROFILE_RULES, reference_bases
from digitalmodel.current_loads.loads import RHO_SEAWATER, drag_per_metre, member_load
from digitalmodel.current_loads.profiles import PowerLawProfile
from digitalmodel.current_loads.sources import load_register

PROFILES = ("slab", "power_1_7", "linear_shear", "dnv_wind_linear_d0")
WATER_DEPTHS = (50.0, 100.0, 200.0)
POINT_DEPTHS = (0.0, 5.0, 10.0, 25.0, 50.0, 75.0, 100.0, 150.0, 200.0)
SURFACE_SPEEDS = (0.25, 0.5, 0.75, 1.0, 1.5, 2.0)
DIAMETER = 1.0
CD = 1.0

COLUMNS = (
    "profile",
    "water_depth_m",
    "depth_m",
    "surface_speed_m_per_s",
    "speed_at_depth_m_per_s",
    "f_at_depth_N_per_m",
    "force_0_to_depth_kN",
    "moment_seabed_kNm",
    "total_force_kN",
    "total_moment_seabed_kNm",
)


def build_rows() -> list[dict[str, str]]:
    rows = []
    for name in PROFILES:
        for d in WATER_DEPTHS:
            for vs in SURFACE_SPEEDS:
                profile = PROFILE_RULES[name](vs, d)
                total = member_load(profile, DIAMETER, CD)
                for s in (z for z in POINT_DEPTHS if z <= d):
                    v = profile.speed(s)
                    part = member_load(profile, DIAMETER, CD, 0.0, s)
                    rows.append({
                        "profile": name,
                        "water_depth_m": f"{d:g}",
                        "depth_m": f"{s:g}",
                        "surface_speed_m_per_s": f"{vs:g}",
                        "speed_at_depth_m_per_s": f"{v:.4f}",
                        "f_at_depth_N_per_m": f"{0.5 * RHO_SEAWATER * CD * DIAMETER * v * v:.2f}",
                        "force_0_to_depth_kN": f"{part.force / 1e3:.4f}",
                        "moment_seabed_kNm": f"{part.moment_seabed / 1e3:.3f}",
                        "total_force_kN": f"{total.force / 1e3:.4f}",
                        "total_moment_seabed_kNm": f"{total.moment_seabed / 1e3:.3f}",
                    })
    rows.sort(key=lambda r: (PROFILES.index(r["profile"]), float(r["water_depth_m"]),
                             float(r["depth_m"]), float(r["surface_speed_m_per_s"])))
    return rows


def verification_rows() -> list[dict[str, str]]:
    """Compare the registered Cd values over the same metre for each trial profile."""
    depth, vs = 100.0, 2.0
    top, bottom = 24.0, 25.0
    profiles = {
        "slab": PROFILE_RULES["slab"](vs, depth),
        "power_1_5": PowerLawProfile(vs, depth, exponent=1 / 5),
        "power_1_7": PROFILE_RULES["power_1_7"](vs, depth),
        "linear_shear": PROFILE_RULES["linear_shear"](vs, depth),
    }
    register = load_register()
    bases = [b for b in reference_bases() if not b.component_only]
    # At fixed profile and surface, the force ratio is the Cd ratio.
    ratios = {}
    for surface in {b.surface for b in bases}:
        matched = [b.cd for b in bases if b.surface == surface and b.cd is not None]
        if len(matched) > 1:
            ratios[surface] = f"{max(matched) / min(matched):.6f}"

    slab_force = drag_per_metre(vs, DIAMETER, 1.0) * (bottom - top)
    rows = []
    for name, profile in profiles.items():
        unit_force = member_load(profile, DIAMETER, 1.0, top, bottom).force
        factor = unit_force / slab_force
        for basis in bases:
            cd = basis.cd
            rows.append({
                "profile": name,
                "water_depth_m": f"{depth:g}",
                "surface_speed_m_per_s": f"{vs:g}",
                "top_m": f"{top:g}",
                "bottom_m": f"{bottom:g}",
                "profile_factor": f"{factor:.8f}",
                "code": basis.code,
                "surface": basis.surface,
                "cd_basis": basis.cd_basis,
                "cd_status": register[basis.cd_basis].clause_status if cd is not None else NOT_ESTABLISHED,
                "cd": f"{cd:g}" if cd is not None else NOT_ESTABLISHED,
                "K": f"{factor * cd:.8f}" if cd is not None else NOT_ESTABLISHED,
                "force_N": f"{unit_force * cd:.3f}" if cd is not None else NOT_ESTABLISHED,
                "code_max_min": ratios.get(basis.surface, NOT_ESTABLISHED),
            })
    return rows


def write_csv(path: str | Path, *, verification: bool = False) -> Path:
    path = Path(path)
    rows = verification_rows() if verification else build_rows()
    with open(path, "w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=rows[0].keys() if verification else COLUMNS, lineterminator="\n")
        w.writeheader()
        w.writerows(rows)
    return path


if __name__ == "__main__":  # pragma: no cover
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--verification", action="store_true", help="compare codes over one metre")
    parser.add_argument("path", nargs="?")
    args = parser.parse_args()
    default = "current-1m-verification.csv" if args.verification else "current-unit-member-lookup.csv"
    write_csv(args.path or default, verification=args.verification)
