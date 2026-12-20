"""Worked examples of docs/domains/well/pump-down/worked-transients.md, run on the current code (#5416)."""

import math
from digitalmodel.units import Q_
from digitalmodel.well.completion.pump_down.transients import (
    maximum_rate_step,
    rate_step_transient,
    pipe_wave_speed,
    surge_pressure,
    critical_time,
)

DOCUMENT = "docs/domains/well/pump-down/worked-transients.md"


def cases():
    out = [
        dict(
            label="a elastic m/s",
            stated=1291.0,
            computed=pipe_wave_speed(1000, 2e9, 0.1, 0.005, 200e9).to("m/s").magnitude,
            tolerance=0.05,
        ),
        dict(
            label="a rigid m/s",
            stated=1414.2,
            computed=pipe_wave_speed(1000, 2e9, 0.1, 0.005, 200e9, restraint_factor=0.0)
            .to("m/s")
            .magnitude,
            tolerance=0.05,
        ),
    ]
    area = Q_(math.pi * 4.778**2 / 4, "inch**2")
    rho = Q_(8.34, "ppg")
    a = Q_(4400, "ft/s")
    L = Q_(20000, "ft")
    tc = critical_time(L, a).to("s").magnitude
    out.append(dict(label="tc s", stated=9.1, computed=tc, tolerance=0.05))
    out.append(
        dict(
            label="psi per ft/s",
            stated=59.2,
            computed=surge_pressure(rho, a, Q_(1, "ft/s"), L).to("psi").magnitude,
            tolerance=0.05,
        )
    )
    for qi, qf, ramp, rs, dv, dp, F in (
        (12, 0, 0.0, 0.0, 9.0, 534.3, 9580.6),
        (16, 11, 3.9, 3.9, 3.8, 222.6, 3991.9),
        (12, 0, 2 * tc, 18.2, 9.0, 267.2, 4790.3),
    ):
        r = rate_step_transient(
            Q_(qi, "bbl/min"), Q_(qf, "bbl/min"), area, rho, a, L, Q_(ramp, "s")
        )
        lab = f"{qi}->{qf} ramp {rs}"
        out += [
            dict(label=f"{lab} ramp s", stated=rs, computed=ramp, tolerance=0.05),
            dict(
                label=f"{lab} dv ft/s",
                stated=dv,
                computed=r.velocity_change.to("ft/s").magnitude,
                tolerance=0.05,
            ),
            dict(
                label=f"{lab} dp psi",
                stated=dp,
                computed=r.pressure_change.to("psi").magnitude,
                tolerance=0.05,
            ),
            dict(
                label=f"{lab} F lbf",
                stated=F,
                computed=r.force_change.to("lbf").magnitude,
                tolerance=0.05,
            ),
        ]
    lim = maximum_rate_step(Q_(100, "psi"), rho, a, area, L)
    out.append(
        dict(
            label="rate step limit bbl/min",
            stated=2.2,
            computed=lim.to("bbl/min").magnitude,
            tolerance=0.05,
        )
    )
    out.append(
        dict(
            label="rate cut 1.1% below 225",
            stated=1.1,
            computed=100 * (1 - 222.6 / 225),
            tolerance=0.05,
        )
    )
    return out
