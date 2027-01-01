"""Second reader of the primary cementing volumes (aceengineer-website#834).

The reference below is written from the ``digitalmodel.well.drilling.cementing``
docstrings. It takes a different route from the engine: each volume is the
difference of two right circular cylinders worked in cubic inches (lengths in
inches), converted with 1 bbl = 42 US gal x 231 in^3 = 9702 in^3. The top of
cement is found by bisection on the forward volume, not by the engine's closed
inverse. Tolerances were set before the first run.
"""

import math
import random

import pytest

from digitalmodel.well.drilling.cementing import PrimaryCementing

IN3_PER_BBL = 42 * 231  # US barrel, exact
IN_PER_FT = 12
VOLUME_REL = 1e-12
TOC_ABS_FT = 1e-6


def _cylinder_in3(diameter_in, length_ft):
    return math.pi / 4.0 * diameter_in**2 * length_ft * IN_PER_FT


def _annulus_bbl(hole_in, od_in, length_ft, excess):
    shell = _cylinder_in3(hole_in, length_ft) - _cylinder_in3(od_in, length_ft)
    return shell * (1.0 + excess) / IN3_PER_BBL


def _bore_bbl(id_in, length_ft):
    return _cylinder_in3(id_in, length_ft) / IN3_PER_BBL


def reference(w, toc_ft, spacer_ft):
    nominal = _annulus_bbl(w["hole"], w["od"], w["shoe"] - toc_ft, 0.0)
    track = _bore_bbl(w["id"], w["shoe"] - w["collar"])
    return dict(
        nominal_annular_slurry_bbl=nominal,
        annular_excess_bbl=nominal * w["excess"],
        shoe_track_bbl=track,
        total_slurry_bbl=nominal * (1.0 + w["excess"]) + track,
        spacer_bbl=_annulus_bbl(w["hole"], w["od"], spacer_ft, w["excess"]),
        displacement_to_bump_bbl=_bore_bbl(w["id"], w["collar"]),
    )


def reference_top(w, slurry_bbl):
    """Bisection on the forward slurry volume; the volume falls as the top deepens."""
    low, high = 0.0, w["shoe"]
    for _ in range(200):
        mid = 0.5 * (low + high)
        if reference(w, mid, 0.0)["total_slurry_bbl"] > slurry_bbl:
            low = mid
        else:
            high = mid
    return 0.5 * (low + high)


def _engine(w):
    return PrimaryCementing(
        hole_diameter_in=w["hole"], casing_od_in=w["od"], casing_id_in=w["id"],
        shoe_depth_ft=w["shoe"], float_collar_depth_ft=w["collar"],
        annular_excess_fraction=w["excess"],
    )


# aceengineer-website cement_volumes tool example (synthetic, no well data).
EXAMPLE = dict(hole=12.25, od=9.625, id=8.681, shoe=10000.0, collar=9920.0, excess=0.2)


def test_example_volumes_agree_with_the_tool_hand_check():
    got = _engine(EXAMPLE).plan(target_top_of_cement_ft=8000.0, spacer_length_ft=500.0)
    ref = reference(EXAMPLE, 8000.0, 500.0)
    for field, value in ref.items():
        assert getattr(got, field) == pytest.approx(value, rel=VOLUME_REL), field
    # Tool hand check (aceengineer-website mcp-server/tools/cement-volumes.js evidence), 3 decimals.
    assert round(ref["total_slurry_bbl"], 3) == 139.731
    assert round(ref["spacer_bbl"], 3) == 33.469
    assert round(ref["displacement_to_bump_bbl"], 3) == 726.208


def test_example_top_of_cement_agrees_with_bisection():
    engine = _engine(EXAMPLE)
    for slurry in (5.857 + 1e-3, 100.0, 139.7, 139.731, 500.0):
        assert engine.top_of_cement_ft(slurry) == pytest.approx(
            reference_top(EXAMPLE, slurry), abs=TOC_ABS_FT
        )


def _random_well(rng):
    hole = rng.uniform(6.0, 36.0)
    od = hole * rng.uniform(0.5, 0.97)
    inner = od * rng.uniform(0.7, 0.97)
    shoe = rng.uniform(500.0, 25000.0)
    collar = shoe - rng.uniform(0.0, min(200.0, shoe))
    return dict(hole=hole, od=od, id=inner, shoe=shoe, collar=collar, excess=rng.uniform(0.0, 1.0))


@pytest.mark.parametrize("seed", range(300))
def test_seeded_wells_agree_with_the_reference(seed):
    rng = random.Random(seed)
    w = _random_well(rng)
    toc = rng.uniform(0.0, w["shoe"])
    spacer = rng.uniform(0.0, w["shoe"])
    engine = _engine(w)
    got = engine.plan(target_top_of_cement_ft=toc, spacer_length_ft=spacer)
    ref = reference(w, toc, spacer)
    for field, value in ref.items():
        assert getattr(got, field) == pytest.approx(value, rel=VOLUME_REL, abs=1e-12), field
    assert engine.top_of_cement_ft(ref["total_slurry_bbl"]) == pytest.approx(
        reference_top(w, ref["total_slurry_bbl"]), abs=TOC_ABS_FT
    )
