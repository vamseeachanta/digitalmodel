"""Worked example: critical instant of docking in a floating dock (#5868).

Synthetic, generic inputs (no project data). A 12,000 t ship trimmed 1.0 m by the
stern lands on 1.5 m keel blocks in the 200 m x 40 m box dock of
``floating_dock_lift.py``. The ship's KM at the critical draught (11.2 m) stands in
for a value read from its hydrostatic tables. The GM limit is a placeholder for the
dock's own rule or manual.

Run: python examples/naval_architecture/docking_critical_instant.py
"""

import math

from digitalmodel.naval_architecture.docking_critical_instant import (
    critical_instant,
    dock_at_critical_instant,
    max_trim_for_critical_gm,
    section_on_blocks,
)
from digitalmodel.naval_architecture.floating_dock_screen import FloatingDock

DOCK = FloatingDock(length_m=200.0, breadth_m=40.0, pontoon_depth_m=4.0,
                    wall_width_m=4.0, wall_top_m=16.0,
                    lightship_t=8000.0, lightship_kg_m=7.0)
GM_LIMIT_M = 1.0  # placeholder, not a rule value

ship = critical_instant(displacement_t=12000.0, kg_m=9.0, km_critical_m=11.2,
                        mctc_t_m_per_cm=180.0, tpc_t_per_cm=43.0, trim_m=1.0,
                        draught_aft_m=6.5, lcf_from_aft_m=72.0, length_bp_m=150.0,
                        gm_limit_m=GM_LIMIT_M)
v = ship.virtual
print(f"P = {ship.upthrust_t:.1f} t, critical draught {ship.draught_critical_m:.3f} m")
print(f"GM initial {v.gm_initial_m:.3f} m; method 1 {v.gm_method1_m:.3f} m; "
      f"method 2 {v.gm_method2_m:.3f} m; moment {v.righting_moment_per_rad_t_m:.0f} t m/rad")
# Round down to whole millimetres so the printed trim still meets the limit.
trim_limit = max_trim_for_critical_gm(12000.0, 11.2, 9.0, 180.0, 72.0, GM_LIMIT_M)
print(f"max trim for GM {GM_LIMIT_M} m: {math.floor(trim_limit * 1000) / 1000:.3f} m")

dock = dock_at_critical_instant(DOCK, block_height_m=1.5,
                                ship_draught_critical_m=ship.draught_critical_m,
                                upthrust_t=ship.upthrust_t, ballast_kg_m=1.0,  # illustrative KG
                                free_surface_moment_t_m=4000.0,
                                ship_righting_moment_per_rad_t_m=v.righting_moment_per_rad_t_m)
print(f"dock draft {dock.dock_draft_m:.3f} m, ballast {dock.ballast_t:.0f} t, "
      f"dock GM {dock.gm_fluid_m:.3f} m, system moment "
      f"{dock.system_righting_moment_per_rad_t_m:.0f} t m/rad")

# Float-out of a 40 m x 30 m aft section of 4,920 t, KG 8.0 m.
for h in (0.0, 2.0, 3.0, 4.0):
    s = section_on_blocks(40.0, 30.0, 4920.0, 8.0, h)
    gm1 = "-" if s.virtual is None else f"{s.virtual.gm_method1_m:.3f}"
    print(f"water {h:.1f} m: P {s.upthrust_t:.0f} t, GM1 {gm1} m, afloat {s.afloat}")
