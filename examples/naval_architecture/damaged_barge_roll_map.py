"""Roll of a flooded deck barge against heading and speed (#9478, slice 3).

Public data: Crowley 400-L launch barge specification sheet (retrieved
2 January 2027), https://www.crowley.com/wp-content/uploads/2020/11/CM_Solutions_400LSeriesBarge_SpecSheet.pdf
121.92 m x 30.48 m x 7.62 m, summer load line displacement 21,327.91 t.

Assumed, not from the sheet: a box hull of those dimensions, KG 7.0 m
(cargo unknown), one centre compartment 20 m x 10 m x full depth at
midships open to the sea with permeability 0.95, a deck hatch 1.0 m
above deck at 10 m off centre, effective roll radius 0.40 B with added
inertia, hull damping 0.10 of critical, floodwater damping 0.10, and a
regular wave 1.0 m high at 8.0 s. Synthetic loading; no
project or client values. Screening result. Verify with a qualified
engineer before use. Planning only; not for emergency decisions aboard.

    python examples/naval_architecture/damaged_barge_roll_map.py
"""

from __future__ import annotations

import math

from digitalmodel.common import validate
from digitalmodel.naval_architecture import compartment_flooding as cf
from digitalmodel.naval_architecture import damaged_ship_roll as roll

LENGTH_M, BEAM_M, DEPTH_M = 121.92, 30.48, 7.62
DISPLACEMENT_T = 21327.91
RHO_T_M3 = 1.025
KG_M = 7.0
ROOM = dict(length_m=20.0, breadth_m=10.0, permeability=0.95)
HEADINGS_DEG = (0, 30, 60, 90, 120, 150, 180)
SPEEDS_M_S = (0, 2, 4)


def damaged_condition():
    """Lost-buoyancy GZ to 60 deg and the floodwater at the damaged draft."""
    hull = cf.box_body((0, LENGTH_M), (-BEAM_M / 2, BEAM_M / 2), (0, DEPTH_M))
    half = ROOM["length_m"] / 2
    room = cf.box_body(
        (LENGTH_M / 2 - half, LENGTH_M / 2 + half),
        (-ROOM["breadth_m"] / 2, ROOM["breadth_m"] / 2),
        (0, DEPTH_M),
    )
    result = cf.damaged_stability(
        hull,
        [cf.Compartment("centre", room, ROOM["permeability"])],
        DISPLACEMENT_T,
        lcg_m=LENGTH_M / 2,
        kg_fluid_m=KG_M,
        rho_t_m3=RHO_T_M3,
        heel_deg=tuple(range(61)),
        downflooding_points=(
            cf.DownfloodingPoint("hatch", LENGTH_M / 2, -10.0, DEPTH_M + 1.0),
        ),
    )
    draft = DISPLACEMENT_T / (RHO_T_M3 * LENGTH_M * BEAM_M) + result.sinkage_m
    water = roll.Floodwater(
        ROOM["length_m"], ROOM["breadth_m"], draft, ROOM["permeability"], 1025, 0.1
    )
    return result, water


def _grid(name, values, high):
    array = validate.finite_values(name, values)
    if array.ndim != 1 or not array.size:
        raise ValueError(f"{name} must be a non-empty vector")
    # A value built from decimal steps (3 * 60.0, 0.1 * 1800) counts as on the edge.
    snapped = [
        high
        if math.isclose(v, high, rel_tol=1e-9)
        else 0.0
        if abs(v) <= 1e-9 * high
        else v
        for v in array.tolist()
    ]
    return [validate.in_range(name, v, 0, high) for v in snapped]


def roll_map(headings_deg, speeds_m_s, *, wave_height_m=1.0, wave_period_s=8.0):
    """One row per heading and speed; a refused cell keeps the screen's reason.

    Headings are finite in [0, 180] deg, speeds finite in [0, 10] m/s, wave
    height finite and nonnegative, wave period finite and positive. Other
    values (NaN, booleans, complex, text, masked entries) raise ValueError
    or TypeError before any cell is screened.
    """
    headings = _grid("headings_deg", headings_deg, 180)
    speeds = _grid("speeds_m_s", speeds_m_s, 10)
    height = validate.non_negative("wave_height_m", wave_height_m)
    period = validate.positive("wave_period_s", wave_period_s)
    damaged, water = damaged_condition()
    rows = []
    for heading in headings:
        for speed in speeds:
            row = dict(heading_deg=heading, speed_m_s=speed)
            try:
                r = roll.damaged_ship_roll(
                    displacement_t=DISPLACEMENT_T,
                    damping=0.1,
                    wave_height_m=height,
                    wave_period_s=period,
                    heading_deg=heading,
                    speed_m_s=speed,
                    floodwater=water,
                    effective_radius_m=0.4 * BEAM_M,
                    lost_buoyancy=damaged,
                )
            except ValueError as exc:
                rows.append(row | dict(roll_deg=None, margin_deg=None, note=str(exc)))
                continue
            rows.append(
                row
                | dict(
                    encounter_period_s=r.encounter_period_s,
                    natural_period_s=r.natural_period_s,
                    roll_deg=r.roll_amplitude_deg,
                    margin_deg=r.margin_deg,
                    note="; ".join(r.warnings),
                )
            )
    return rows


def _cell(row):
    if row["roll_deg"] is None:
        return "refused"
    return f"{row['roll_deg']:.2f}"


def main():
    """Print the roll map as a Markdown table, one row per heading."""
    rows = roll_map(HEADINGS_DEG, SPEEDS_M_S)
    print("| Heading (deg) | " + " | ".join(f"U {u} m/s" for u in SPEEDS_M_S) + " |")
    print("|---" * (len(SPEEDS_M_S) + 1) + "|")
    for i, heading in enumerate(HEADINGS_DEG):
        cells = rows[i * len(SPEEDS_M_S) : (i + 1) * len(SPEEDS_M_S)]
        print(f"| {heading} | " + " | ".join(map(_cell, cells)) + " |")
    return rows


if __name__ == "__main__":
    main()
