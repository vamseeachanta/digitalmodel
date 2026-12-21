"""Spread-mooring feasibility screen: offset and tensions, intact and one line lost.

ALL INPUTS ARE INVENTED for illustration. They describe no real platform, line
or site: a semisubmersible in 1,200 m with 12 chain-polyester-chain lines in
four groups of three. Segment weights, stiffnesses and breaking loads are
round numbers of the right order, not catalogue values.

Run:  python examples/domains/mooring/spread_mooring_line_loss.py
"""

import math

from digitalmodel.marine_ops.marine_engineering.mooring_analysis.spread_mooring_screen import screen


def invented_inputs() -> dict:
    def chain(name: str, length: float) -> dict:
        return {"name": name, "length": length, "weight_per_length": 1450.0, "ea": 7.6e8, "mbl": 9.0e6}

    polyester = {"name": "polyester", "length": 1600.0, "weight_per_length": 60.0, "ea": 1.8e8, "mbl": 1.0e7}
    lines = []
    for group, corner in enumerate((45.0, 135.0, 225.0, 315.0)):
        for k, spread in enumerate((-5.0, 0.0, 5.0)):
            lines.append({
                "name": f"L{3 * group + k + 1}",
                "fairlead": [40.0 * math.cos(math.radians(corner)), 40.0 * math.sin(math.radians(corner)), -20.0],
                "azimuth_deg": corner + spread,
                "segments": [chain("bottom chain", 250.0), polyester, chain("top chain", 120.0)],
                "pretension": 1.6e6,
            })
    return {
        "water_depth": 1200.0,
        "lines": lines,
        "load": {"magnitude": 3.0e6, "heading_deg": 30.0},
        "hull_points": [{"name": "pontoon keel corner", "point": [38.0, 38.0, -24.0]}],
    }


def main() -> None:
    out = screen(invented_inputs())
    intact = out["intact"]
    print("INVENTED INPUTS - illustration only")
    print(f"intact: offset {intact['offset_m']:.2f} m, smallest safety factor "
          f"{intact['min_safety_factor']:.2f} ({intact['governing_line']})")
    for case in out["line_removed"]:
        print(f"{case['case']:>12}: offset {case['offset_m']:6.2f} m, smallest safety factor "
              f"{case['min_safety_factor']:.2f} ({case['governing_line']})")
    print(f"worst line to lose: {out['worst_line_to_lose']} "
          f"(smallest safety factor {out['worst_case_min_safety_factor']:.2f})")
    print(f"intact stiffness along the load: {out['intact_stiffness_along_load_N_per_m'] / 1e3:.1f} kN/m")
    print("transient overshoot after a break:", out["method"]["transient_overshoot"])


if __name__ == "__main__":
    main()
