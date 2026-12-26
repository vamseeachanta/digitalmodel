"""Compare the p-y chain with Shen et al. (2023), D = 3 m monopile, 4.5 m scour (#5832).

Run with PYTHONPATH=src python examples/geotechnical/monopile_scour_benchmark.py.
Prints Markdown tables to stdout: head force against head travel, peak
section shear and rotation at the soil surface, with and without scour.
Inputs and digitised published values:
data/geotechnical/benchmarks/shen2023_monopile_scour.yaml.
"""

from dataclasses import replace
from pathlib import Path

import yaml

from digitalmodel.geotechnical.monopile_scour_lateral import (
    SHEN_D3,
    response_at_head_displacements,
)

DATA = (Path(__file__).resolve().parents[2]
        / "data/geotechnical/benchmarks/shen2023_monopile_scour.yaml")


def cases():
    return {
        "no scour": SHEN_D3,
        "local scour": replace(SHEN_D3, scour_depth_m=4.5, scour_top_width_m=6.0),
        "general scour": replace(SHEN_D3, scour_depth_m=4.5),
    }


def main() -> None:
    data = yaml.safe_load(DATA.read_text())
    steps = data["published_with_local_scour"]["steps"]
    small = data["published_with_local_scour"]["small_displacement"]
    targets = tuple(s["head_displacement_m"] for s in steps)
    runs = {name: response_at_head_displacements(case, targets) for name, case in cases().items()}

    print("| Head travel (m) | Published F (MN) | Local scour F (MN) | Diff | "
          "General scour F (MN) | No scour F (MN) |")
    print("|---|---|---|---|---|---|")
    for i, s in enumerate(steps):
        loc = runs["local scour"][i].head_force_kn / 1000
        print(f"| {s['head_displacement_m']:.3f} | {s['head_force_mn']:.2f} | {loc:.2f} | "
              f"{100 * (loc / s['head_force_mn'] - 1):+.0f} % | "
              f"{runs['general scour'][i].head_force_kn / 1000:.2f} | "
              f"{runs['no scour'][i].head_force_kn / 1000:.2f} |")
    print()
    print("| Head travel (m) | Published min shear (MN) | Local scour min shear (MN) | Diff | "
          "at depth below head (m) | General scour (MN) | No scour (MN) |")
    print("|---|---|---|---|---|---|---|")
    for i, s in enumerate(steps):
        loc = runs["local scour"][i]
        print(f"| {s['head_displacement_m']:.3f} | {s['min_shear_mn']:.1f} | "
              f"{loc.min_shear_kn / 1000:.1f} | "
              f"{100 * (loc.min_shear_kn / 1000 / s['min_shear_mn'] - 1):+.0f} % | "
              f"{loc.min_shear_depth_m:.1f} | "
              f"{runs['general scour'][i].min_shear_kn / 1000:.1f} | "
              f"{runs['no scour'][i].min_shear_kn / 1000:.1f} |")
    print()
    print("| Head travel (m) | Published rotation at scour base (rad) | Local scour (rad) | Diff | "
          "General scour (rad) | No scour, at seabed (rad) |")
    print("|---|---|---|---|---|---|")
    for i, s in enumerate(steps):
        loc = runs["local scour"][i].soil_top_rotation_rad
        print(f"| {s['head_displacement_m']:.3f} | {s['scour_base_rotation_rad']:.4f} | {loc:.4f} | "
              f"{100 * (loc / s['scour_base_rotation_rad'] - 1):+.0f} % | "
              f"{runs['general scour'][i].soil_top_rotation_rad:.4f} | "
              f"{runs['no scour'][i].soil_top_rotation_rad:.4f} |")
    print()
    small_runs = response_at_head_displacements(
        cases()["local scour"], tuple(p["head_displacement_m"] for p in small), tolerance_m=2e-6)
    print("| Head travel (m) | Published F (MN, Fig. 14) | Local scour F (MN) | Diff |")
    print("|---|---|---|---|")
    for p, r in zip(small, small_runs):
        f = r.head_force_kn / 1000
        print(f"| {p['head_displacement_m']:.4f} | {p['head_force_mn']:.3f} | {f:.3f} | "
              f"{100 * (f / p['head_force_mn'] - 1):+.0f} % |")
    print()
    nominal = tuple(s["nominal_head_displacement_m"] for s in steps)
    nominal_runs = response_at_head_displacements(cases()["local scour"], nominal)
    print("| Nominal head travel, Sec. 3.3 (m) | Fig. 6 head travel (m) | Gap (mm) | "
          "Published F (MN) | Local scour F at nominal (MN) | Diff |")
    print("|---|---|---|---|---|---|")
    for s, r in zip(steps, nominal_runs):
        f = r.head_force_kn / 1000
        print(f"| {s['nominal_head_displacement_m']:.2f} | {s['head_displacement_m']:.3f} | "
              f"{1000 * (s['nominal_head_displacement_m'] - s['head_displacement_m']):.0f} | "
              f"{s['head_force_mn']:.2f} | {f:.2f} | {100 * (f / s['head_force_mn'] - 1):+.1f} % |")


if __name__ == "__main__":
    main()
