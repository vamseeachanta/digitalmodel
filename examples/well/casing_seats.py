"""Synthetic top-down against bottom-up casing seats with static kick tolerance.

Run with PYTHONPATH=src uv run python examples/well/casing_seats.py.

SYNTHETIC INPUTS ONLY. The pore and fracture profile is the issue #3842
example shape, started at a mud line of 1,000 ft RKB (air gap 75 ft, water
depth 925 ft). Margins, kick intensities, influx density, minimum volume and
hole sizes are example inputs chosen for the illustration; none is a measured
value or a limit taken from a standard. Screening basis only (issue #3842).
"""

import json

from digitalmodel.well.drilling.casing_seats import (
    CasingPressureProfile,
    InfluxAboveShoeRefused,
    compare_seat_methods,
    kick_tolerance,
    select_casing_seats,
)
from digitalmodel.well.drilling.dual_gradient import DrillingWindow, DualGradientScreen

DEPTHS_FT = (1000.0, 6000.0, 12000.0)
PORE_PPG = (9.0, 9.0, 15.0)
FRACTURE_PPG = (11.6, 14.6, 17.6)
TRIP_MARGIN_PPG = 0.5  # synthetic example input
KICK_MARGIN_PPG = 0.5  # synthetic example input
# Synthetic hole and pipe size per bottom-up section, keyed by section bottom.
HOLE_PIPE_IN = {12000.0: (8.5, 5.0), 8800.0: (12.25, 5.0)}


def worked_example() -> dict:
    """Return synthetic inputs and results; no files or external services used."""
    profile = CasingPressureProfile(
        DEPTHS_FT, PORE_PPG, FRACTURE_PPG,
        "SYNTHETIC: issue #3842 example shape from a 1,000 ft RKB mud line",
    )
    selection = select_casing_seats(
        profile, td_ft=12000.0,
        trip_margin_ppg=TRIP_MARGIN_PPG, kick_margin_ppg=KICK_MARGIN_PPG,
        trip_margin_basis="SYNTHETIC example overbalance, not a sourced value",
        kick_margin_basis="SYNTHETIC example shoe allowance, not a sourced value",
    )
    screen = DualGradientScreen(
        water_depth_ft=925.0, air_gap_ft=75.0,
        window=DrillingWindow(depths_ft=list(DEPTHS_FT),
                              pore_emw_ppg=list(PORE_PPG),
                              fracture_emw_ppg=list(FRACTURE_PPG)),
        kick_margin_ppg=TRIP_MARGIN_PPG, fracture_margin_ppg=KICK_MARGIN_PPG,
    )
    comparison = compare_seat_methods(selection, screen, step_ft=250.0)
    kicks = []
    for section in selection.sections:
        if section.criterion != "fracture_gradient":
            continue
        hole, pipe = HOLE_PIPE_IN[section.bottom_ft]
        for intensity in (0.0, 0.5):
            row = {"shoe_ft": round(section.shoe_ft, 1),
                   "bottom_ft": section.bottom_ft,
                   "design_kick_intensity_ppg": intensity}
            try:
                kt = kick_tolerance(
                    section, influx_density_ppg=2.0,
                    hole_diameter_in=hole, pipe_diameter_in=pipe,
                    design_kick_intensity_ppg=intensity, minimum_volume_bbl=10.0,
                    influx_density_basis="SYNTHETIC gas influx density",
                    kick_intensity_basis="SYNTHETIC: 0 = swabbed kick, 0.5 ppg example",
                    minimum_volume_basis="SYNTHETIC example threshold",
                )
            except InfluxAboveShoeRefused as refused:
                row["status"] = f"refused: {refused}"
            else:
                row.update(
                    shoe_margin_psi=round(kt.shoe_margin_psi, 1),
                    ki0_ppg=round(kt.zero_volume_kick_intensity_ppg, 3),
                    influx_height_ft=round(kt.influx_height_ft, 1),
                    volume_bbl=round(kt.volume_bbl, 1),
                    status=kt.status,
                )
            kicks.append(row)
    return {
        "basis": comparison.screening_basis,
        "bottom_up": [vars(r) | {"seat_ft": round(r.seat_ft, 1),
                                 "section_bottom_ft": round(r.section_bottom_ft, 1)}
                      for r in comparison.bottom_up],
        "top_down": [vars(r) for r in comparison.top_down],
        "differences": list(comparison.differences),
        "kick_tolerance": kicks,
    }


if __name__ == "__main__":
    print(json.dumps(worked_example(), indent=2))
