"""Worked examples of docs/domains/installation/hanging-monopile-lowering.md, run on the current code (#5416)."""

import yaml
from digitalmodel.marine_ops.installation.hanging_monopile import System, natural_modes
from digitalmodel.marine_ops.installation.hanging_monopile_checks import (
    swing_period_hand,
)
from digitalmodel.marine_ops.installation.hanging_monopile_report import calculate

DOCUMENT = "docs/domains/installation/hanging-monopile-lowering.md"


CFG = yaml.safe_load(open("examples/workflows/hanging-monopile/input.yml", encoding="utf-8"))[
    "hanging_monopile"
]
# depth: (pile alone, c1, c2, coupling, grip6, grip8, grip10, bs6, bs8, bs10)
TABLE = {
    0: (6.0, 6.7, 5.3, 0.76, 0.2, 0.1, 0.1, 1.2, 0.9, 0.7),
    5: (6.3, 6.8, 5.7, 0.66, 0.8, 0.6, 0.5, 2.9, 1.7, 1.4),
    10: (6.8, 6.9, 6.3, 0.14, 1.2, 1.3, 1.0, 4.7, 3.3, 2.5),
    15: (7.6, 7.7, 6.5, 0.04, 0.9, 2.6, 1.8, 2.6, 3.5, 2.6),
    20: (8.8, 9.0, 6.4, 0.06, 0.6, 2.5, 3.4, 1.5, 2.9, 4.0),
    30: (12.4, 12.6, 6.3, 0.02, 0.3, 0.6, 2.2, 0.9, 0.7, 2.0),
    40: (17.3, 17.6, 6.2, 0.01, 0.4, 0.3, 0.5, 1.0, 0.7, 0.6),
    40.3: (6.4, 6.8, 5.9, 0.61, 1.2, 1.8, 1.4, 5.7, 5.2, 3.8),
    41: (3.2, 6.3, 3.1, 0.08, 0.7, 0.9, 0.8, 2.6, 2.3, 1.9),
    45: (2.3, 6.3, 2.1, 0.36, 0.7, 0.8, 0.7, 2.4, 2.1, 1.8),
    50: (2.2, 6.2, 2.0, 0.33, 0.7, 0.8, 0.7, 2.5, 2.1, 1.8),
    60: (1.8, 5.1, 1.7, 0.16, 0.6, 0.5, 0.4, 0.9, 0.8, 0.8),
    75: (1.0, 4.3, 1.0, 0.02, 0.8, 0.5, 0.3, 0.9, 0.6, 0.5),
}
KEYS = (
    "pile_alone_s",
    "mode_1_s",
    "mode_2_s",
    "coupling",
    "gripper_sig_tp6_MN",
    "gripper_sig_tp8_MN",
    "gripper_sig_tp10_MN",
    "base_shear_sig_tp6_MN",
    "base_shear_sig_tp8_MN",
    "base_shear_sig_tp10_MN",
)
SENS = {
    "base case": (5.8, 0.76, 0),
    "jack-up leg stiffness x 0.6": (7.4, 0.71, 18),
    "jack-up leg stiffness x 2": (4.4, 0.12, 0),
    "gripper 1e7 N/m": (5.8, 0.71, 0),
    "gripper 1e8 N/m": (5.8, 0.78, 0),
    "crane tip 20% higher": (5.8, 0.20, 0),
    "pile 20% heavier": (5.8, 0.76, 0),
}


def cases(with_lowering=True):
    cfg = dict(CFG)
    if not with_lowering:
        cfg.pop("lowering")
    out_ = calculate(cfg)
    rows = {round(r["tip_depth_m"], 6): r for r in out_["rows"]}
    out = []
    for d, vals in TABLE.items():
        r = rows[round(float(d), 6)]
        for k, v in zip(KEYS, vals):
            out.append(
                {
                    "label": f"sweep d={d} {k}",
                    "stated": v,
                    "computed": r[k],
                    "tolerance": 0.005 if k == "coupling" else 0.05,
                }
            )
    out.append(
        {
            "label": "jack-up alone s",
            "stated": 5.8,
            "computed": out_["rows"][0]["jackup_alone_s"],
            "tolerance": 0.05,
        }
    )
    for s in out_["sensitivity"]:
        st = SENS[s["case"]]
        out += [
            {
                "label": f"sens {s['case']} jackup s",
                "stated": st[0],
                "computed": s["jackup_alone_s"],
                "tolerance": 0.05,
            },
            {
                "label": f"sens {s['case']} coupling",
                "stated": st[1],
                "computed": s["strongest_coupling"],
                "tolerance": 0.005,
            },
            {
                "label": f"sens {s['case']} depth m",
                "stated": st[2],
                "computed": s["at_tip_depth_m"],
                "tolerance": 0.5,
            },
        ]
    # checks: report max |difference| per group
    groups = {}
    for c in out_["checks"]:
        key = c["check"]
        groups.setdefault(key, []).append(
            (c["tip_depth_m"], c["difference"], c["passed"])
        )
    for k, v in groups.items():
        print(
            "CHECK",
            k,
            "max|diff|=%.4f" % max(abs(x[1]) for x in v),
            "all passed" if all(x[2] for x in v) else "FAILED",
            [(d, round(x, 4)) for d, x, _ in v],
        )

    def mx(name, sel=lambda d: True):
        return 100 * max(abs(x[1]) for x in groups[name] if x[0] is None or sel(x[0]))

    st = "beam model, stiffened pile, mode %d"
    rl = "beam model, real pile, mode %d"
    out += [
        {
            "label": "check stiffened, to 20 m soil %",
            "stated": 0.1,
            "computed": max(mx(st % i, lambda d: d <= 60) for i in (1, 2)),
            "tolerance": 0.05,
        },
        {
            "label": "check stiffened, 35 m soil %",
            "stated": 0.8,
            "computed": max(mx(st % i, lambda d: d == 75) for i in (1, 2)),
            "tolerance": 0.05,
        },
        {
            "label": "check real pile, to 20 m soil %",
            "stated": 1.5,
            "computed": max(mx(rl % i, lambda d: d <= 60) for i in (1, 2)),
            "tolerance": 0.05,
        },
        {
            "label": "check real pile 35 m slowest %",
            "stated": 7,
            "computed": mx(rl % 1, lambda d: d == 75),
            "tolerance": 0.5,
        },
        {
            "label": "check real pile 35 m second %",
            "stated": 15,
            "computed": mx(rl % 2, lambda d: d == 75),
            "tolerance": 0.5,
        },
        {
            "label": "check hand jack-up %",
            "stated": 1.0,
            "computed": mx("hand formula, jack-up alone"),
            "tolerance": 0.05,
        },
        {
            "label": "check hand rigid gripper % (below 0.01)",
            "stated": 0.0,
            "computed": mx("hand formula, pile in a rigid gripper"),
            "tolerance": 0.01,
        },
        {
            "label": "check published swing %",
            "stated": 0.14,
            "computed": mx("published curve, pile in a rigid gripper"),
            "tolerance": 0.005,
        },
        {
            "label": "check published coupled jack-up %",
            "stated": 6,
            "computed": mx("published curve, coupled jack-up mode"),
            "tolerance": 0.5,
        },
    ]
    out.append(
        {
            "label": "all checks pass",
            "stated": True,
            "computed": all(c["passed"] for c in out_["checks"]),
            "tolerance": 0,
        }
    )
    sysm = System.from_mapping(CFG)
    out.append(
        {
            "label": "hand swing period 20 m s",
            "stated": 8.66,
            "computed": swing_period_hand(
                sysm.pile, sysm.crane, 20.0, density_kg_m3=sysm.site.water_density_kg_m3
            ),
            "tolerance": 0.005,
        }
    )
    from digitalmodel.marine_ops.installation.hanging_monopile import Crane

    stiff = System(
        sysm.pile,
        Crane(sysm.crane.tip_elevation_m, sysm.crane.gripper_elevation_m, 1e12),
        sysm.jackup,
        sysm.site,
        sysm.damping_ratio,
    )
    out.append(
        {
            "label": "model swing period 20 m rigid gripper s",
            "stated": 8.66,
            "computed": natural_modes(stiff, 20.0).pile_alone_s[0],
            "tolerance": 0.005,
        }
    )
    out.append(
        {
            "label": "pile wall mm (example README)",
            "stated": 84,
            "computed": sysm.pile.wall_thickness_m * 1e3,
            "tolerance": 0.5,
        }
    )
    if with_lowering:
        lw = out_["lowering"]
        print(
            "LOWERING",
            lw["near_resonance"],
            lw["duration_s"],
            lw["gripper_peak_MN"],
            lw["tip_depth_at_peak_m"],
        )
        out += [
            {
                "label": "lowering duration s",
                "stated": 1280,
                "computed": lw["duration_s"],
                "tolerance": 5,
            },
            {
                "label": "near resonance any mode s (about 250)",
                "stated": 250,
                "computed": lw["near_resonance"]["any_mode_s"],
                "tolerance": 25,
            },
            {
                "label": "peak gripper min MN",
                "stated": 2.1,
                "computed": min(lw["gripper_peak_MN"]),
                "tolerance": 0.05,
            },
            {
                "label": "peak gripper max MN",
                "stated": 4.0,
                "computed": max(lw["gripper_peak_MN"]),
                "tolerance": 0.05,
            },
            {
                "label": "peak depth min m",
                "stated": 13,
                "computed": min(lw["tip_depth_at_peak_m"]),
                "tolerance": 0.5,
            },
            {
                "label": "peak depth max m",
                "stated": 22,
                "computed": max(lw["tip_depth_at_peak_m"]),
                "tolerance": 0.5,
            },
        ]
    # largest gripper depth for Tp 8 and 10 (text: 17 m and 23 m)
    afloat = [r for r in out_["rows"] if r["penetration_m"] == 0.0]
    for tp, d in ((8, 17), (10, 23)):
        best = max(afloat, key=lambda r: r[f"gripper_sig_tp{tp}_MN"])
        out.append(
            {
                "label": f"depth of largest hanging gripper force Tp{tp} m",
                "stated": d,
                "computed": best["tip_depth_m"],
                "tolerance": 0.5,
            }
        )
    return out
