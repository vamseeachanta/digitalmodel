"""Worked examples of docs/domains/asset-integrity/uniform-loss-request-study.md, run on the current code (#5416)."""

# Doc: docs/domains/asset-integrity/uniform-loss-request-study.md
from digitalmodel.asset_integrity.uniform_loss_study import prepare_study

DOCUMENT = "docs/domains/asset-integrity/uniform-loss-request-study.md"


def _levels(r):
    return sum(len(c["levels"]) for c in r["cells"])


def cases():
    out = []
    d = prepare_study(pressures_psi=[100.0, 200.0, 300.0, 400.0])
    out.append(
        dict(
            label="L50 default cells", stated=336, computed=len(d["cells"]), tolerance=0
        )
    )
    out.append(
        dict(
            label="L50 default unevaluated levels",
            stated=672,
            computed=sum(
                1
                for c in d["cells"]
                for l in c["levels"]
                if l["status"] == "NOT_EVALUATED"
            ),
            tolerance=0,
        )
    )
    r = prepare_study(
        pressures_psi=[100.0, 200.0, 300.0, 400.0], fca_pairs_in=[[0.020, 0.050]]
    )
    out.append(
        dict(
            label="L86 example requests",
            stated=112,
            computed=len(r["cells"]),
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="L86 example unevaluated levels",
            stated=224,
            computed=sum(
                1
                for c in r["cells"]
                for l in c["levels"]
                if l["status"] == "NOT_EVALUATED"
            ),
            tolerance=0,
        )
    )
    c = next(
        c
        for c in r["cells"]
        if c["inputs"]["od_in"] == 20
        and c["inputs"]["axial_length_in"] == 8
        and c["inputs"]["width_fraction"] == 0.25
    )
    g, f, p = c["geometry"], c["fca_request"], c["physical_grid"]
    out += [
        dict(
            label="L91 Di in",
            stated=19.0,
            computed=g["inside_diameter_in"],
            tolerance=1e-9,
        ),
        dict(
            label="L91 Dm in",
            stated=19.5,
            computed=g["mean_diameter_in"],
            tolerance=1e-9,
        ),
        dict(
            label="L92 arc in", stated=15.3, computed=g["width_arc_in"], tolerance=0.05
        ),
        dict(
            label="L92 angle deg",
            stated=90.0,
            computed=g["width_angle_deg"],
            tolerance=0.05,
        ),
        dict(
            label="L93 normalized length",
            stated=2.6,
            computed=g["sound_wall_normalized_length"],
            tolerance=0.05,
        ),
        dict(
            label="L94 first axial center",
            stated=0.25,
            computed=p["axial_centers_in"][0],
            tolerance=1e-9,
        ),
        dict(
            label="L94 last axial center",
            stated=7.75,
            computed=p["axial_centers_in"][-1],
            tolerance=1e-9,
        ),
        dict(
            label="L95 lower study wall",
            stated=0.10,
            computed=c["inputs"]["lower_wall_in"],
            tolerance=1e-9,
        ),
        dict(
            label="L96 sound wall after FCA",
            stated=0.480,
            computed=f["sound_wall_after_subtraction_in"],
            tolerance=0.0005,
        ),
        dict(
            label="L96 lower wall after FCA",
            stated=0.050,
            computed=f["lower_wall_after_subtraction_in"],
            tolerance=0.0005,
        ),
        dict(
            label="L97 upper wall after FCA",
            stated=0.450,
            computed=f["upper_wall_after_subtraction_in"],
            tolerance=0.0005,
        ),
        dict(
            label="L99 pressure psi",
            stated=300.0,
            computed=c["inputs"]["pressure_psi"],
            tolerance=0,
        ),
        dict(
            label="L99 level statuses",
            stated=["NOT_EVALUATED"] * 2,
            computed=[l["status"] for l in c["levels"]],
            tolerance=0,
        ),
        dict(
            label="L99 allowable walls null",
            stated=[None, None],
            computed=[l["allowable_remaining_wall_in"] for l in c["levels"]],
            tolerance=0,
        ),
    ]
    return out
