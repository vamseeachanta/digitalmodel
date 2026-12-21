"""Worked examples of docs/domains/well/pump-down/worked-base-case.md, run on the current code (#5416)."""

import math
from digitalmodel.units import Q_
from digitalmodel.well.completion.pump_down import (
    bypass,
    rate_position_table,
    api_drift,
    runnable,
)
from digitalmodel.well.completion.pump_down.restriction import restriction
from digitalmodel.well.completion.pump_down.kinematics import (
    solve_line_speed,
    stage_transit,
)
from digitalmodel.well.completion.pump_down.force_balance import (
    resisting_force,
    critical_inclination,
    capstan_factor,
)
from digitalmodel.well.completion.pump_down.friction import (
    reynolds_number,
    darcy_weisbach_gradient,
)
from digitalmodel.common.hydraulics import swamee_jain_friction_factor

DOCUMENT = "docs/domains/well/pump-down/worked-base-case.md"


def c(l, s, v, dp):
    return {"label": l, "stated": s, "computed": v, "tolerance": 0.5 * 10 ** (-dp)}


def cases():
    rho = Q_(8.34, "ppg")
    q = Q_(15, "bbl/min")
    out = []
    g45 = bypass(4.778, 4.50)
    g354 = bypass(4.778, 3.54)
    out.append(c("Ac in2", 17.93008, g45.casing_area.to("inch**2").m, 5))
    out.append(c("Q ft3/s", 1.403646, q.to("ft**3/s").m, 6))
    for g, (ab, beta, vb, dp, fh) in (
        (g45, (2.02576, 0.112981, 99.7771, 134.0576, 2403.6640)),
        (g354, (8.08778, 0.451073, 24.9914, 8.4103, 150.7971)),
    ):
        od = 4.50 if g is g45 else 3.54
        r = restriction(q, Q_(0, "m/s"), g, rho, 2.0)
        out += [
            c(f"{od} Ab in2", ab, g.bypass_area.to("inch**2").m, 5),
            c(f"{od} beta", beta, g.beta, 6),
            c(f"{od} static vb ft/s", vb, r.bypass_velocity.to("ft/s").m, 4),
            c(f"{od} static dp psi", dp, r.pressure_drop.to("psi").m, 4),
            c(f"{od} static Fh lbf", fh, r.driving_force.to("lbf").m, 4),
        ]
    fres = resisting_force(
        Q_(873, "lbf"), Q_(229, "lbf/kft"), Q_(4900, "ft"), 90, 0.30, 0.12
    )
    out.append(c("Fres lbf", 670.3536, fres.to("lbf").m, 4))
    sp = solve_line_speed(q, g45, rho, fres, 2.0)
    out += [
        c("sigma", 0.528099, sp.slip_fraction, 6),
        c("vt ft/min", 319.1834, sp.line_speed.to("ft/min").m, 4),
    ]
    qac = (q / g45.casing_area).to("ft/min").m
    out += [
        c("Q/Ac ft/min", 676.3774, qac, 4),
        c("sigma=0.08 speed ft/min", 622.27, qac * 0.92, 2),
    ]
    mv = restriction(q, sp.line_speed, g45, rho, 2.0)
    out += [
        c("moving vb ft/s", 52.692, mv.bypass_velocity.to("ft/s").m, 3),
        c("moving dp psi", 37.3871, mv.pressure_drop.to("psi").m, 4),
        c("moving Fh lbf", 670.3536, mv.driving_force.to("lbf").m, 4),
    ]
    out.append(
        {
            "label": "3.54 plug stalls",
            "stated": True,
            "computed": solve_line_speed(q, g354, rho, fres, 2.0).stall,
            "tolerance": 0,
        }
    )
    st = stage_transit(Q_(1000, "ft"), sp.line_speed, q)
    out += [
        c("transit min", 3.1330, st.time.to("min").m, 4),
        c("transit bbl", 46.9949, st.volume.to("bbl").m, 4),
    ]
    v = qac / 60  # ft/s
    d = Q_(4.778, "inch")
    mu = Q_(1.0, "cP")
    vv = Q_(v, "ft/s")
    re = reynolds_number(rho, vv, d, mu)
    out += [
        c("Re", 416726.7, re, 1),
        c("fD", 0.0171502, swamee_jain_friction_factor(re, (0.0018 / 4.778)), 7),
        c(
            "dp/dL psi/ft",
            0.0368536,
            darcy_weisbach_gradient(rho, vv, d, mu).to("psi/ft").m,
            7,
        ),
        c("v ft/s", 11.2730, v, 4),
    ]
    for m_, a in ((0.20, 78.690), (0.30, 73.301), (0.40, 68.199)):
        out.append(c(f"critical angle mu={m_}", a, critical_inclination(m_), 3))
    out.append(c("capstan 90deg mu=.3", 1.60198, capstan_factor(0.30, 90), 5))
    rows = rate_position_table(
        rates=[Q_(5, "bbl/min"), Q_(15, "bbl/min")],
        lateral_positions=[Q_(2450, "ft"), Q_(4900, "ft")],
        geometry=g45,
        density=rho,
        buoyed_bha_weight=Q_(873, "lbf"),
        buoyed_cable_weight=Q_(229, "lbf/kft"),
        vertical_length=Q_(9500, "ft"),
        cable_axial_stiffness=Q_(100000, "lbf"),
        weak_point=Q_(4000, "lbf"),
    )
    row = [
        r
        for r in rows
        if abs(r["rate"].to("bbl/min").m - 15) < 1e-9
        and abs(r["lateral_position"].to("ft").m - 4900) < 1e-6
    ][0]
    out += [
        c("cable-head tension lbf", 377.0256, row["cable_head_tension"].to("lbf").m, 4),
        c("surface tension lbf", 2175.5, row["surface_tension"].to("lbf").m, 1),
        c("stretch ft", 112.5734, row["stretch"].to("ft").m, 4),
        c("table vt ft/min", 319.1834, row["line_speed"].to("ft/min").m, 4),
        c("4900 ft vertical weight lbf", 1122.1, 0.229 * 4900, 1),
    ]
    out += [
        c("api_drift(4.778)", 4.653, api_drift(4.778), 3),
        {
            "label": "runnable 4.50 at 4.653",
            "stated": False,
            "computed": runnable(4.50, 4.653),
            "tolerance": 0,
        },
        {
            "label": "runnable 4.453 at 4.653",
            "stated": True,
            "computed": runnable(4.453, 4.653),
            "tolerance": 0,
        },
        c(
            "exact shortcut coefficient",
            1029.4142,
            (Q_(1, "bbl/min") / Q_(math.pi / 4, "inch**2")).to("ft/min").m,
            4,
        ),
    ]
    return out
