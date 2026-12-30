# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Follow-up to #7408 (after-merge read): nylon seed statements and spread geometry.

Geometry used below (layout of the #7303 tests, depth 200 m):
- anchor (900, 0, -200), fairlead (40, 0, -10): straight distance
  hypot(900 - 40, -10 + 200) = hypot(860, 190) = 880.74 m, so a 10 m rope is refused
  and a 1000 m rope is accepted.
"""

import datetime
import json
import math
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.data_systems import mooring_rope_cases as rope
from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import EXPLICIT_FIBRE_FIELDS

SEED = rope.DEFAULT_DIRECTORY / "sources" / "moorpy_coefficients.json"
LAYOUT = {"n_legs": 4, "first_azimuth_deg": 45.0, "anchor_radius_m": 900.0,
          "fairlead_radius_m": 40.0}


def _wire(length_m=1000.0):
    return rope.rope_segment("wire", 32, length_m=length_m)


# ---- point 1: what the seed holds for nylon ---------------------------------

def test_nylon_status_states_the_seed_fibre_density_and_the_real_gaps():
    nylon = json.loads(SEED.read_text())["line"]["nylon"]
    assert nylon["density"] == 1140.0  # the seed does hold it
    assert "Cd" not in nylon and "Ca" not in nylon  # these are what it lacks
    status = rope.rope_segment("nylon", 76, length_m=1000.0)["mass_note"]["status"]
    assert not status.endswith("the seed holds none")
    assert f"{nylon['density']:g} kg/m^3" in status
    for gap in ("drag", "added-mass", "seabed lateral friction", "property basis"):
        assert gap in status


def test_every_gap_named_for_nylon_is_a_required_schema_field_not_in_the_seed():
    nylon = json.loads(SEED.read_text())["line"]["nylon"]
    named = {"drag_coefficient": "Cd", "added_mass_coefficient": "Ca",
             "seabed_lateral_friction": "seabed_lateral_friction"}
    for field, seed_key in named.items():
        assert field in EXPLICIT_FIBRE_FIELDS
        assert seed_key not in nylon
    assert "fibre_density" in EXPLICIT_FIBRE_FIELDS and "density" in nylon


def test_nylon_bridge_refusal_does_not_claim_a_missing_fibre_density():
    case = rope.spread_case(rope.rope_segment("nylon", 76, length_m=1000.0),
                            water_depth_m=200.0, fairlead_z_m=-10.0, **LAYOUT)
    with pytest.raises(ValueError, match="not established") as err:
        rope.to_orcaflex(case)
    assert "fibre-density" not in str(err.value)
    assert "seabed lateral friction" in str(err.value)


def test_module_docstring_states_the_seed_nylon_density():
    assert "fibre\ndensity that the seed does not hold" not in rope.__doc__
    assert "1140 kg/m^3" in rope.__doc__


# ---- point 2: spread generator restrictions --------------------------------------

def test_spread_generator_excludes_initial_elastic_extension():
    segment = rope.rope_segment("polyester", 76, length_m=870)
    assert math.hypot(860, 190) / 870 - 1 == pytest.approx(0.012343, abs=1e-6)
    with pytest.raises(ValueError, match="shorter than"):
        rope.spread_case(segment, water_depth_m=200, fairlead_z_m=-10, **LAYOUT)
    doc = " ".join(rope.spread_case.__doc__.split())
    assert "initial elastic extension" in doc
    assert "impossible" not in doc


def test_rope_shorter_than_the_anchor_to_fairlead_distance_is_refused():
    assert math.hypot(860.0, 190.0) == pytest.approx(880.74, abs=0.01)
    with pytest.raises(ValueError, match="shorter than the anchor-to-fairlead distance 880.7 m"):
        rope.spread_case(_wire(10.0), water_depth_m=200.0, fairlead_z_m=-10.0, **LAYOUT)
    with pytest.raises(ValueError, match="shorter than"):
        rope.spread_case(_wire(880.0), water_depth_m=200.0, fairlead_z_m=-10.0, **LAYOUT)
    rope.spread_case(_wire(881.0), water_depth_m=200.0, fairlead_z_m=-10.0, **LAYOUT)


@pytest.mark.parametrize("z", [-300.0, -200.0, np.float64(-200.0), np.int64(-250)])
def test_fairlead_at_or_below_the_seabed_is_refused(z):
    with pytest.raises(ValueError, match="at or below the seabed"):
        rope.spread_case(_wire(), water_depth_m=200.0, fairlead_z_m=z, **LAYOUT)


def test_fairlead_above_the_waterline_is_allowed():
    case = rope.spread_case(_wire(), water_depth_m=200.0, fairlead_z_m=15.0, **LAYOUT)
    assert case["structure"]["lines"][0]["fairlead"]["position_m"][2] == 15.0


@pytest.mark.parametrize("r_f", [900.0, 1000.0])
def test_fairlead_radius_not_inside_the_anchor_radius_is_refused(r_f):
    layout = {**LAYOUT, "fairlead_radius_m": r_f}
    with pytest.raises(ValueError, match="must be smaller than anchor_radius_m"):
        rope.spread_case(_wire(), water_depth_m=200.0, fairlead_z_m=-10.0, **layout)


def test_composite_spread_gets_the_same_geometry_refusals():
    with pytest.raises(ValueError, match="at or below the seabed"):
        rope.composite_spread_case([_wire()], water_depth_m=200.0, fairlead_z_m=-300.0,
                                   **LAYOUT)
    with pytest.raises(ValueError, match="must be smaller"):
        rope.composite_spread_case([_wire()], water_depth_m=200.0, fairlead_z_m=-10.0,
                                   **{**LAYOUT, "fairlead_radius_m": 1000.0})


# ---- input domains (digitalmodel.common.validate) ----------------------------

BAD_SCALARS = [True, np.bool_(True), None, math.nan, math.inf, "200", 200 + 0j,
               np.timedelta64(200, "s"), np.datetime64("2026-01-01"),
               datetime.timedelta(seconds=200), np.ma.masked]


@pytest.mark.parametrize("key", ["water_depth_m", "anchor_radius_m", "fairlead_radius_m",
                                 "fairlead_z_m", "first_azimuth_deg", "n_legs"])
@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_spread_case_refuses_non_real_scalars(key, bad):
    kwargs = {**LAYOUT, "water_depth_m": 200.0, "fairlead_z_m": -10.0, key: bad}
    with pytest.raises((TypeError, ValueError)):
        rope.spread_case(_wire(), **kwargs)


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_rope_segment_refuses_non_real_scalars(bad):
    for kwargs in ({"diameter_mm": bad, "length_m": 1000.0},
                   {"diameter_mm": 32, "length_m": bad},
                   {"diameter_mm": 32, "length_m": 1000.0, "segment_length_m": bad}):
        with pytest.raises((TypeError, ValueError)):
            rope.rope_segment("wire", **kwargs)


@pytest.mark.parametrize("n", [4.0, 0, -1, np.float64(4.0)])
def test_n_legs_must_be_a_positive_integer(n):
    with pytest.raises(ValueError):
        rope.spread_case(_wire(), water_depth_m=200.0, fairlead_z_m=-10.0,
                         **{**LAYOUT, "n_legs": n})


def test_numpy_integers_decimal_and_fraction_are_accepted():
    seg = rope.rope_segment("wire", np.int64(32), length_m=np.int32(1000))
    assert seg["properties"]["breaking_load_kn"] == pytest.approx(1046.528)
    case = rope.spread_case(seg, water_depth_m=np.int64(200), fairlead_z_m=Fraction(-10),
                            n_legs=np.int64(4), first_azimuth_deg=Decimal("45"),
                            anchor_radius_m=np.float32(900.0), fairlead_radius_m=40)
    assert len(case["structure"]["lines"]) == 4
    assert case["environment"]["water_depth_m"] == 200.0
    rope.to_orcaflex(case)


@pytest.mark.parametrize("bad", [None, 3, ["wire"], "Wire", ""])
def test_malformed_material_text_is_refused(bad):
    with pytest.raises(ValueError, match="material"):
        rope.rope_segment(bad, 32, length_m=1000.0)


@pytest.mark.parametrize("bad", ["", "  ", None, 7])
def test_vessel_name_and_case_id_must_be_text(bad):
    kwargs = {**LAYOUT, "water_depth_m": 200.0, "fairlead_z_m": -10.0}
    with pytest.raises(ValueError):
        rope.spread_case(_wire(), vessel_name=bad, **kwargs)
    if bad is not None:
        with pytest.raises(ValueError):
            rope.spread_case(_wire(), case_id=bad, **kwargs)


def test_to_orcaflex_refuses_a_non_dict_case():
    with pytest.raises(TypeError):
        rope.to_orcaflex(None)
