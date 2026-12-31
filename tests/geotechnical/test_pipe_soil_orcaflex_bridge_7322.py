"""Neutral pipe-soil case to a modular-generator ``environment.seabed`` (#7322).

The generator's seabed is elastic: normal and shear stiffness in kN/m/m2 and an
optional pipeline lateral friction coefficient. The neutral case carries soil
strength and weight, not stiffness, and the stiffness and friction methods of
DNV-RP-F114 are not established in this repository. The bridge therefore takes
the stiffness (and any friction coefficient) from the caller with a named
source, validates it with the generator schema and keeps the case's gaps.

Spot values: the GoM clay case carries su at the mudline 3830.42 Pa
(S03 Fig. 3, 80 psf; pinned in test_pipe_soil_inputs.py). The stiffness
values below are illustrative caller inputs, not design values.
"""

import numpy as np
import pytest

from digitalmodel.geotechnical.pipe_soil_inputs import (
    PipeSoilInputError,
    pipe_soil_case_matrix,
    seabed_spec_from_case,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.environment import Seabed

STIFFNESS_SOURCE = "caller input for the worked example, not a design value"


def case(seabed="gom_generic_nc_clay"):
    pipes = [{"id": "od324", "outer_diameter_m": 0.32385,
              "submerged_weight_n_per_m": {"empty": 500.0}}]
    return pipe_soil_case_matrix(pipes, seabed_ids=[seabed], load_cases=("empty",))[0]


def test_seabed_validates_against_the_generator_schema():
    out = seabed_spec_from_case(case(), normal_stiffness_kn_per_m_per_m2=100.0,
                                shear_stiffness_kn_per_m_per_m2=50.0,
                                stiffness_source=STIFFNESS_SOURCE)
    assert out["seabed"] == {"slope": 0.0,
                             "stiffness": {"normal": 100.0, "shear": 50.0},
                             "friction_coefficient": None}
    assert Seabed(**out["seabed"]).stiffness.normal == 100.0
    assert out["case_id"] == "od324-gom_generic_nc_clay-empty"


def test_soil_values_and_gaps_travel_with_the_seabed():
    out = seabed_spec_from_case(case(), normal_stiffness_kn_per_m_per_m2=100.0,
                                shear_stiffness_kn_per_m_per_m2=50.0,
                                stiffness_source=STIFFNESS_SOURCE)
    soil = out["provenance"]["soil"]
    assert soil["values"]["su_mudline_pa"]["value"] == pytest.approx(3830.42, rel=1e-5)
    assert soil["values"]["su_mudline_pa"]["locator"] == "Fig. 3"
    assert out["provenance"]["stiffness"]["source"] == STIFFNESS_SOURCE
    # Friction not given: the generator keeps its line-type default (0.5),
    # and the lateral friction method stays a gap.
    assert out["provenance"]["friction_coefficient"]["value"] == "not established"
    assert out["status"] == "incomplete"
    assert {"lateral_friction", "touchdown_stiffness"} <= set(out["gaps"])


def test_friction_coefficient_needs_a_source():
    with pytest.raises(PipeSoilInputError, match="friction_source"):
        seabed_spec_from_case(case(), normal_stiffness_kn_per_m_per_m2=100.0,
                              shear_stiffness_kn_per_m_per_m2=50.0,
                              stiffness_source=STIFFNESS_SOURCE,
                              friction_coefficient=0.3)
    out = seabed_spec_from_case(case(), normal_stiffness_kn_per_m_per_m2=100.0,
                                shear_stiffness_kn_per_m_per_m2=50.0,
                                stiffness_source=STIFFNESS_SOURCE,
                                friction_coefficient=0.3, friction_source="caller input")
    assert out["seabed"]["friction_coefficient"] == 0.3
    assert out["provenance"]["friction_coefficient"] == {"value": 0.3, "source": "caller input"}


@pytest.mark.parametrize("kwargs, match", [
    ({"normal_stiffness_kn_per_m_per_m2": 0.0}, "normal_stiffness"),
    ({"normal_stiffness_kn_per_m_per_m2": float("nan")}, "normal_stiffness"),
    ({"shear_stiffness_kn_per_m_per_m2": -1.0}, "shear_stiffness"),
    ({"normal_stiffness_kn_per_m_per_m2": True}, "normal_stiffness"),
    ({"stiffness_source": ""}, "stiffness_source"),
    ({"slope_deg": 95.0}, "slope_deg"),
    ({"friction_coefficient": 2.0, "friction_source": "x"}, "friction_coefficient"),
])
def test_unusable_inputs_are_refused(kwargs, match):
    base = dict(normal_stiffness_kn_per_m_per_m2=100.0,
                shear_stiffness_kn_per_m_per_m2=50.0, stiffness_source=STIFFNESS_SOURCE)
    base.update(kwargs)
    with pytest.raises(PipeSoilInputError, match=match):
        seabed_spec_from_case(case(), **base)


def test_a_case_from_elsewhere_is_refused():
    with pytest.raises(PipeSoilInputError, match="pipe_soil_case_matrix"):
        seabed_spec_from_case({"case_id": "x"}, normal_stiffness_kn_per_m_per_m2=100.0,
                              shear_stiffness_kn_per_m_per_m2=50.0,
                              stiffness_source=STIFFNESS_SOURCE)


def _bridge(row, **kwargs):
    return seabed_spec_from_case(row, normal_stiffness_kn_per_m_per_m2=100,
                                 stiffness_source=STIFFNESS_SOURCE,
                                 **({"shear_stiffness_kn_per_m_per_m2": 50} | kwargs))


@pytest.mark.parametrize("sign", [-1, 1])
def test_flat_seabed_slope_limit(sign):
    # OrcaFlex help, Environment, Seabed data, flat seabed.
    assert _bridge(case(), slope_deg=sign * 45)["seabed"]["slope"] == sign * 45
    with pytest.raises(PipeSoilInputError, match="slope_deg"):
        _bridge(case(), slope_deg=sign * 46)


def test_zero_shear_disables_friction():
    with pytest.raises(PipeSoilInputError, match="shear"):
        _bridge(case(), shear_stiffness_kn_per_m_per_m2=0,
                friction_coefficient=0.3, friction_source="illustrative input")


def test_recover_unresolved_methods_and_soil_gaps():
    row = case()
    expected = row["gaps"]
    row["gaps"] = []
    result = _bridge(row)
    assert result["status"] == "incomplete"
    assert result["gaps"] == expected
    sourced = _bridge(row, friction_coefficient=0.3, friction_source="illustrative input")
    assert set(sourced["gaps"]) == set(expected) - {"lateral_friction"}


@pytest.mark.parametrize("changes", [
    {"case_id": None}, {"soil": {}}, {"pipe_soil": {}}, {"gaps": None},
    {"gaps": float("nan")}, {"pipe_soil": {"lateral_friction": {}}},
])
def test_refuse_malformed_seabed_cases(changes):
    with pytest.raises(PipeSoilInputError):
        _bridge(case() | changes)


def test_seabed_accepts_numpy_integers_and_refuses_invalid_soil_values():
    row = case()
    value = row["soil"]["values"]["su_mudline_pa"]
    value["value"] = np.int32(2000)
    assert _bridge(row, slope_deg=np.int32(45))["seabed"]["slope"] == 45
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, 1j, "bad",
                np.timedelta64(1, "s"), np.datetime64("2026-01-01")):
        value["value"] = bad
        with pytest.raises(PipeSoilInputError, match="su_mudline_pa"):
            _bridge(row)
