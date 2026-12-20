"""Worked examples of docs/domains/drilling/primary-cementing-volumes.md, run on the current code (#5416)."""

from digitalmodel.well.drilling.cementing import PrimaryCementing

DOCUMENT = "docs/domains/drilling/primary-cementing-volumes.md"


def cases():
    kw = dict(
        hole_diameter_in=10.0,
        casing_od_in=8.0,
        casing_id_in=6.0,
        shoe_depth_ft=1000.0,
        float_collar_depth_ft=900.0,
    )
    g = PrimaryCementing(annular_excess_fraction=0.25, **kw)
    v = g.plan(target_top_of_cement_ft=400.0, spacer_length_ft=100.0)
    g0 = PrimaryCementing(annular_excess_fraction=0.0, **kw)
    return [
        dict(
            label="nominal annular",
            stated=21.0,
            computed=v.nominal_annular_slurry_bbl,
            tolerance=0.05,
        ),
        dict(label="excess", stated=5.2, computed=v.annular_excess_bbl, tolerance=0.05),
        dict(label="shoe track", stated=3.5, computed=v.shoe_track_bbl, tolerance=0.05),
        dict(
            label="total slurry",
            stated=29.7,
            computed=v.total_slurry_bbl,
            tolerance=0.05,
        ),
        dict(label="spacer", stated=4.4, computed=v.spacer_bbl, tolerance=0.05),
        dict(
            label="displacement",
            stated=31.5,
            computed=v.displacement_to_bump_bbl,
            tolerance=0.05,
        ),
        dict(
            label="TOC effective",
            stated=400.0,
            computed=g.top_of_cement_ft(v.total_slurry_bbl),
            tolerance=0.05,
        ),
        dict(
            label="TOC nominal",
            stated=250.0,
            computed=g0.top_of_cement_ft(v.total_slurry_bbl),
            tolerance=0.05,
        ),
    ]
