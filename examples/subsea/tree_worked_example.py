# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-checkable worked example across the three subsea-tree modules.

All inputs are synthetic round numbers chosen so each result can be checked
by hand; none is an equipment rating, a fluid property basis or a standard
coefficient. Pressures in the choke steps are absolute psi (psia).

1. Catalog: two caller-sourced entries; selecting horizontal trees with a
   production bore >= 0.1 m and RWP >= 80 MPa returns only "hxt-a".
2. Trim: equal-percentage, Cv_full=40, rangeability R=16, opening 0.75:
   Cv = 40 * 16**(0.75 - 1) = 40 / 2 = 20.
3. Choking differential: P1=1000, Pv=125, FF=0.8, FL=0.9:
   0.81 * (1000 - 0.8 * 125) = 0.81 * 900 = 729 psi.
4. Choke flow, Cv=20, SG=0.81:
   P2=200: drop 800 >= 729, critical; Q = 20 * sqrt(729 / 0.81) = 600 gpm.
   P2=919: drop 81 < 729, subcritical; Q = 20 * sqrt(81 / 0.81) = 200 gpm.
5. Series gate/ball valves at 600 gpm, Cv 1200 and 600, SG=0.81:
   0.81 * 0.5**2 + 0.81 * 1**2 = 0.2025 + 0.81 = 1.0125 psi.
6. Bore capacity, rho=900 kg/m3, caller-supplied C=150 m/s*sqrt(kg/m3):
   v = 150 / 30 = 5 m/s; production d=0.1 m: Q = pi * 0.01 * 5 / 4
   = 0.0125*pi m3/s (about 0.0393); annulus d=0.05 m: 0.003125*pi m3/s.
7. Handoff: 0.03 m3/s production, 0.005 m3/s annulus, 10 MPa upstream,
   1 MPa supplied loss: 9 MPa downstream, within capacity.
"""

from digitalmodel.subsea.trees import (
    TreeCatalog,
    TreeEntry,
    bore_capacity,
    flow_handoff,
    liquid_choke_flow,
    liquid_critical_drop,
    series_pressure_drop,
    trim_cv,
)

SOURCE = "https://example.org/synthetic-tree-record"


def _entry(key: str, orientation: str, bore_m: float, rwp_pa: float) -> TreeEntry:
    return TreeEntry(key, "dual-bore", orientation, bore_m, 0.05, rwp_pa,
                     (-18.0, 121.0), (4.0, 4.0, 5.0), 40000.0, 35000.0, 8, SOURCE)


def worked_example() -> dict:
    """Return every intermediate result of the worked example by step name."""
    catalog = TreeCatalog((_entry("hxt-a", "horizontal", 0.13, 100e6),
                           _entry("hxt-b", "horizontal", 0.13, 70e6),
                           _entry("vxt-a", "vertical", 0.13, 100e6)))
    selected = tuple(e.key for e in catalog.select("horizontal", 0.1, 80e6))
    cv = trim_cv(40.0, 0.75, "equal-percentage", rangeability=16.0)
    critical = liquid_critical_drop(1000.0, 125.0, 0.9, 0.8)
    choked = liquid_choke_flow(1000.0, 200.0, cv, 0.81, critical)
    subcritical = liquid_choke_flow(1000.0, 919.0, cv, 0.81, critical)
    valves = series_pressure_drop(choked.flow_gpm, (1200.0, 600.0), 0.81)
    production = bore_capacity(0.1, 900.0, 150.0)
    annulus = bore_capacity(0.05, 900.0, 150.0)
    handoff = flow_handoff(0.03, 0.005, production, annulus, 10e6, 1e6)
    return {"selected": selected, "trim_cv": cv, "critical_drop_psi": critical,
            "choked": choked, "subcritical": subcritical,
            "series_drop_psi": valves, "production": production,
            "annulus": annulus, "handoff": handoff}


def main() -> None:
    """Print each step of the worked example."""
    for step, value in worked_example().items():
        print(f"{step}: {value}")


if __name__ == "__main__":
    main()
