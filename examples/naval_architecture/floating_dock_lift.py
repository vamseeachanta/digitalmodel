"""Worked example: dock-plus-ship fluid GM through a floating-dock lift (#5868).

Synthetic, generic inputs (no project data): a 200 m x 40 m box dock with a 4 m
pontoon and 4 m wing walls, lifting a ship whose 150 m x 28 m parallel midbody is
modelled as a box. Ballast KG falls and slack-tank free surface appears as the
dock pumps out. The GM limit is a placeholder for the dock's own rule or manual.

Run: python examples/naval_architecture/floating_dock_lift.py
"""

from digitalmodel.naval_architecture.floating_dock_screen import (
    DockedShip,
    FloatingDock,
    free_surface_moment_rectangular,
    screen_lift,
)

DOCK = FloatingDock(length_m=200.0, breadth_m=40.0, pontoon_depth_m=4.0,
                    wall_width_m=4.0, wall_top_m=16.0,
                    lightship_t=8000.0, lightship_kg_m=7.0)
SHIP = DockedShip(length_m=150.0, breadth_m=28.0, mass_t=12000.0,
                  kg_above_keel_m=9.0, block_height_m=1.5)
# Eight slack pontoon tanks, 25 m long and 8 m across, once the lift is under way.
SLACK = free_surface_moment_rectangular([(25.0, 8.0)] * 8)
# (dock draft m, ballast KG above dock bottom m, free-surface moment t m)
STAGES = [
    (9.0, 2.0, 0.0),
    (8.0, 2.0, SLACK),
    (7.0, 1.8, SLACK),
    (6.0, 1.6, SLACK),
    (5.5, 1.4, SLACK),
    (5.0, 1.2, SLACK),
    (4.5, 1.0, SLACK),
    (3.5, 0.6, SLACK),
]
GM_LIMIT_M = 1.0  # placeholder: take the governing value from the dock's rules


def main() -> None:
    result = screen_lift(DOCK, SHIP, STAGES, gm_limit_m=GM_LIMIT_M)
    print("| Draft (m) | Waterplane | Ballast (t) | Block reaction (t) | KB (m) | BM (m) | KG (m) | FSC (m) | GM fluid (m) |")
    print("|---|---|---|---|---|---|---|---|---|")
    for s in result.stages:
        print(f"| {s.draft_m:.1f} | {s.waterplane} | {s.ballast_t:.0f} | {s.block_reaction_t:.0f} "
              f"| {s.kb_m:.3f} | {s.bm_m:.3f} | {s.kg_m:.3f} | {s.free_surface_correction_m:.3f} "
              f"| {s.gm_fluid_m:.3f} |" + (f" {s.note}" if s.note else ""))
    g = result.governing
    print(f"\nGoverning stage: draft {g.draft_m:.1f} m ({g.waterplane}), GM {g.gm_fluid_m:.3f} m "
          f"against a {GM_LIMIT_M:.1f} m placeholder limit: {'pass' if result.passes else 'fail'}.")


if __name__ == "__main__":
    main()
