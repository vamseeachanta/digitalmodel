"""Worked examples of docs/domains/artificial_lift/rod-pump-rp11l.md, run on the current code (#5416)."""

import csv
from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump import analyse
from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump.kinematics import (
    time_from_card_position,
    intervals_are_distinguishable,
    crank_velocity,
    time_at_position,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump.rod_string import (
    pump_displacement,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump.card_metrics import (
    analyse_card,
    load_datum_check,
)

W = dict(
    rod_diameter_in=0.75,
    rod_length_ft=4200.0,
    surface_stroke_in=41.0,
    strokes_per_minute=6.4,
    plunger_diameter_in=1.25,
    fluid_level_ft=None, net_lift_ft=4200.0,
    specific_gravity=0.85,
    tubing_pressure_psi=150.0,
    casing_pressure_psi=25.0,
)
DOCUMENT = "docs/domains/artificial_lift/rod-pump-rp11l.md"


def cases():
    r = analyse(**W)
    out = [
        dict(
            label="No spm",
            stated=58.33,
            computed=r.natural_frequency_spm,
            tolerance=0.005,
        ),
        dict(
            label="peak interval s",
            stated=1.03,
            computed=r.peak_interval_s,
            tolerance=0.005,
        ),
        dict(
            label="undulations",
            stated=4.56,
            computed=r.undulations_per_half_stroke,
            tolerance=0.005,
        ),
        dict(
            label="plunger stroke in",
            stated=33.45,
            computed=r.plunger_stroke_in,
            tolerance=0.005,
        ),
        dict(
            label="PD bpd",
            stated=38.99,
            computed=r.pump_displacement_bpd,
            tolerance=0.005,
        ),
        dict(
            label="vol eff None",
            stated=None,
            computed=r.volumetric_efficiency,
            tolerance=0,
        ),
        dict(
            label="fluid load lb",
            stated=2050,
            computed=r.rod_string.fluid_load_lb,
            tolerance=0.5,
        ),
        dict(
            label="rod stretch in",
            stated=7.55,
            computed=r.rod_stretch_in,
            tolerance=0.005,
        ),
        dict(
            label="plunger stroke 33.5",
            stated=33.5,
            computed=r.plunger_stroke_in,
            tolerance=0.05,
        ),
        dict(
            label="speed ratio <0.15 wave-dominated",
            stated=True,
            computed=r.speed_ratio < 0.15
            and any("wave-dominated" in w for w in r.warnings),
            tolerance=0,
        ),
        dict(
            label="air weight lb",
            stated=6863,
            computed=r.rod_string.weight_in_air_lb,
            tolerance=0.5,
        ),
    ]
    pd_s = pump_displacement(1.25, 41.0, 6.4)
    out += [
        dict(label="PD surface stroke", stated=47.8, computed=pd_s, tolerance=0.05),
        dict(
            label="eff surface 48%", stated=48, computed=100 * 23 / pd_s, tolerance=0.5
        ),
        dict(
            label="eff plunger 59%",
            stated=59,
            computed=100 * 23 / r.pump_displacement_bpd,
            tolerance=0.5,
        ),
    ]
    for p, v, u in ((7.5, 10.62, 0.14), (23.5, 13.59, 0.11), (35.0, 9.71, 0.15)):
        m = time_from_card_position(p, 41.0, 6.4, 1.5)
        vel = abs(crank_velocity(time_at_position(p, 41.0, 6.4), 41.0, 6.4))
        out += [
            dict(label=f"vel at {p}", stated=v, computed=vel, tolerance=0.005),
            dict(
                label=f"dt unc at {p}",
                stated=u,
                computed=m.uncertainty,
                tolerance=0.005,
            ),
        ]
        ts = [time_from_card_position(p, 41.0, 6.4, 1.5) for p in (7.5, 23.5, 35.0)]
    out.append(
        dict(
            label="intervals distinguishable",
            stated=False,
            computed=intervals_are_distinguishable(ts),
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="interval1 s",
            stated=1.24,
            computed=ts[1].value - ts[0].value,
            tolerance=0.005,
        )
    )
    out.append(
        dict(
            label="interval2 s",
            stated=0.95,
            computed=ts[2].value - ts[1].value,
            tolerance=0.005,
        )
    )
    pos, up, dn = [], [], []
    with open("docs/collide_pe/dynacard-undulations/dynacard_digitized.csv", encoding="utf-8") as f:
        for row in csv.DictReader(f):
            pos.append(float(row["position_in"]))
            up.append(float(row["upstroke_load_lb"]))
            dn.append(float(row["downstroke_load_lb"]))
    c = analyse_card(
        position_in=pos + pos[::-1],
        load_lb=up + dn[::-1],
        strokes_per_minute=6.4,
        rod_weight_in_air_lb=r.rod_string.weight_in_air_lb,
        buoyant_rod_weight_lb=r.rod_string.buoyant_weight_lb,
    )
    out.append(
        dict(
            label="card MPRL lb", stated=9274, computed=c.minimum_load_lb, tolerance=0.5
        )
    )
    w = load_datum_check(minimum_load_lb=9274.0, rod_weight_in_air_lb=6863.0)
    out.append(
        dict(
            label="datum excess 2,411 lb in warning",
            stated=True,
            computed=len(w) == 1 and "2,411 lb" in w[0],
            tolerance=0,
        )
    )
    return out
