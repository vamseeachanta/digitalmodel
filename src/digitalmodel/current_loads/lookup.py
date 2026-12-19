"""CSV lookup table of current drag on a unit vertical member.

Rows: profile type x water depth x depth below surface x surface speed.
Basis: D = 1 m, Cd = 1.0, rho = 1025 kg/m3. Scale linearly by Cd x D for
another member. Columns:

* ``f_at_depth_N_per_m``  drag per metre at the row depth;
* ``force_0_to_depth_kN`` force on a member from the surface to the row depth;
* ``moment_seabed_kNm``   moment of that force about the seabed;
* ``total_force_kN``, ``total_moment_seabed_kNm`` the same for the full column.

Regenerate with ``python -m digitalmodel.current_loads.lookup <out.csv>``.
"""

from __future__ import annotations

import csv
import sys
from pathlib import Path

from digitalmodel.current_loads.codes import PROFILE_RULES
from digitalmodel.current_loads.loads import RHO_SEAWATER, member_load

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


def write_csv(path: str | Path) -> Path:
    path = Path(path)
    with open(path, "w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=COLUMNS, lineterminator="\n")
        w.writeheader()
        w.writerows(build_rows())
    return path


if __name__ == "__main__":  # pragma: no cover
    write_csv(sys.argv[1] if len(sys.argv) > 1 else "current-unit-member-lookup.csv")
