"""Worked examples of docs/riser_database.md, run on the current code (#5416)."""

from digitalmodel.riser_database import RiserDatabase
from digitalmodel.riser_database import getters as G

DOCUMENT = "docs/riser_database.md"


def _cv(fn):
    try:
        return fn().value
    except Exception as e:
        return f"ERR {type(e).__name__}: {str(e)[:80]}"


def cases():
    db = RiserDatabase.load()
    out = [
        dict(
            label="config_catalog rows",
            stated=42,
            computed=len(db.configs),
            tolerance=0,
        )
    ]
    tab = {
        "orcaflex_a01_catenary": (100, 355.6, None),
        "orcaflex_a03_tower_jumper": (1350, 381.4, None),
        "orcaflex_a05_semisub_catenary": (1999.488, 231.775, 25.400),
        "orcaflex_a05_spar_catenary": (1798.32, 219.075, 19.050),
        "orcaflex_a05_fpso_lazy_wave": (899.16, 304.8, 25.400),
        "orcaflex_b01_drilling": (1020, 650, 25.000),
    }
    for k, (d, od, wt) in tab.items():
        r = db.config(k)
        out += [
            dict(
                label=f"{k} depth m",
                stated=d,
                computed=r.water_depth_m,
                tolerance=0.005,
            ),
            dict(label=f"{k} od mm", stated=od, computed=r.od_mm, tolerance=0.0005),
        ]
        out.append(
            dict(label=f"{k} wt mm", stated=wt, computed=r.wt_mm, tolerance=0.0005)
            if wt is not None
            else dict(
                label=f"{k} wt not established",
                stated=None,
                computed=r.wt_mm,
                tolerance=0,
            )
        )
    # module defaults the getters return (citation validation needs the private wiki)
    out += [
        dict(
            label="RISER_DFF_DEFAULT",
            stated=10.0,
            computed=G.RISER_DFF_DEFAULT,
            tolerance=0,
        ),
        dict(
            label="RISER_SCF_DEFAULT",
            stated=1.0,
            computed=G.RISER_SCF_DEFAULT,
            tolerance=0,
        ),
        dict(
            label="RISER_F_WT_DEFAULT",
            stated=1.05,
            computed=G.RISER_F_WT_DEFAULT,
            tolerance=0,
        ),
        dict(
            label="RISER_F_BT_DEFAULT",
            stated=0.96,
            computed=getattr(G, "RISER_F_BT_DEFAULT", None),
            tolerance=0,
        ),
    ]
    for name in (
        "get_riser_dff",
        "get_riser_scf",
        "get_tension_weight_factor",
        "get_buoyancy_tension_factor",
    ):
        print("getter", name, "->", _cv(getattr(G, name)))
    return out
