"""Worked examples of docs/subsea/manifold-chemical-distribution.md, run on the current code (#5416)."""

from digitalmodel.subsea.manifolds import InjectionDemand, distribute_chemical
from digitalmodel.subsea.umbilicals import ChemicalFluid, UmbilicalTube

DOCUMENT = "docs/subsea/manifold-chemical-distribution.md"


D = (
    InjectionDemand(0.001, 0.001, 1000, 1e14),
    InjectionDemand(0.002, 0.001, 2000, 2e14),
)


def run(q, p):
    return distribute_chemical(
        q, D, UmbilicalTube(0.01, 10), ChemicalFluid(1000, 0.01), p, 0
    )


def rel(v):
    return abs(v) * 1e-12


def cases():
    r = run(3e-6, 10000)
    h = run(1.5e-6, 1500)
    c = lambda l, s, v: {"label": l, "stated": s, "computed": v, "tolerance": rel(s)}
    out = [
        c("friction dp Pa", 1222.309962945756, r.delivery.friction_drop),
        c("node P Pa", 8777.690037054244, r.node_pressure_pa),
        c("Re", 38.197186342055, r.delivery.reynolds),
        c("q1", 1e-6, r.wells[0].rate_m3_s),
        c("q2", 2e-6, r.wells[1].rate_m3_s),
        c("Radd1", 7.677690037054244e15, r.wells[0].restriction_pa_s2_m6),
        c("Radd2", 1.494422509263561e15, r.wells[1].restriction_pa_s2_m6),
        c("dose1", 0.001, r.wells[0].delivered_fraction),
        c("ratio1", 1.0, r.wells[0].dose_ratio),
        c("dose2", 0.001, r.wells[1].delivered_fraction),
        c("ratio2", 1.0, r.wells[1].dose_ratio),
        {
            "label": "feasible",
            "stated": True,
            "computed": r.hydraulically_feasible,
            "tolerance": 0,
        },
        c("half: dp", 611.154981472878, h.delivery.friction_drop),
        c("half: node P", 888.845018527122, h.node_pressure_pa),
        c("half: q1", 0.5e-6, h.wells[0].rate_m3_s),
        c("half: q2", 1e-6, h.wells[1].rate_m3_s),
        c("half: deficit1", 136.154981472878, h.wells[0].pressure_deficit_pa),
        c("half: deficit2", 1311.154981472878, h.wells[1].pressure_deficit_pa),
        c("half: ratio1", 0.5, h.wells[0].dose_ratio),
        c("half: ratio2", 0.5, h.wells[1].dose_ratio),
        {
            "label": "half: Radd1 None",
            "stated": None,
            "computed": h.wells[0].restriction_pa_s2_m6,
            "tolerance": 0,
        },
        {
            "label": "half: Radd2 None",
            "stated": None,
            "computed": h.wells[1].restriction_pa_s2_m6,
            "tolerance": 0,
        },
    ]
    d = run(6e-6, 1e6)
    out += [
        c("double: ratio1", 2.0, d.wells[0].dose_ratio),
        c("double: ratio2", 2.0, d.wells[1].dose_ratio),
    ]
    return out
