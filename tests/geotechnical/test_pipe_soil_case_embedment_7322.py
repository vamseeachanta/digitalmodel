"""Static embedment wired into the neutral pipe-soil cases (#7322).

``case_embedment`` computes the as-laid static embedment of a case from the
case's own soil values (resolved from the geotechnical database) and the
caller's seawater unit weight with a named source. A missing or qualified
soil value leaves the embedment ``not established`` and names the input.

With the committed seabed rows no case has every input: the GoM clay has no
unit weight, the Onsøy clay has no su profile from the mudline, and the
Øysand values are ranged or qualified. The computed path is therefore checked
on synthetic seabeds whose values are illustrative test inputs, not data;
the result must equal ``static_embedment`` for the same inputs.
"""

import numpy as np
import pytest

from digitalmodel.geotechnical.pipe_embedment import static_embedment
from digitalmodel.geotechnical.pipe_soil_inputs import (
    PipeSoilInputError,
    PipeSoilInputs,
    Seabed,
    TracedValue,
    case_embedment,
    pipe_soil_case_matrix,
    seabed_spec_from_case,
)

WATER = 10.05
WATER_SOURCE = "caller input for the test, not a design value"
PIPES = [{"id": "od324", "outer_diameter_m": 0.32385,
          "submerged_weight_n_per_m": {"empty": 500.0, "operation": 1500.0}}]


def traced(value, unit):
    return TracedValue(value=value, unit=unit, printed=f"{value} {unit}", row_id="T1",
                       source_id="TEST", locator="test", depth_range="0-1 m",
                       confidence_grade="test")


def synthetic_inputs():
    clay = Seabed("test_clay", "clay", "synthetic clay", {
        "su_mudline_pa": traced(2000.0, "Pa"),
        "su_gradient_pa_per_m": traced(1500.0, "Pa/m"),
        "total_unit_weight_n_per_m3": traced(16000.0, "N/m**3"),
    })
    sand = Seabed("test_sand", "sand", "synthetic sand", {
        "total_unit_weight_n_per_m3": traced(19000.0, "N/m**3"),
        "critical_state_friction_angle_deg": traced(32.0, "degree"),
    })
    return PipeSoilInputs(seabeds={"test_clay": clay, "test_sand": sand},
                          methods={"vertical_embedment": {"status": "not established"}})


def cases(**kw):
    return pipe_soil_case_matrix(PIPES, inputs=synthetic_inputs(),
                                 load_cases=("empty", "operation"), **kw)


def test_undrained_case_matches_static_embedment():
    case = cases()[0]
    assert case["case_id"] == "od324-test_clay-empty"
    out = case_embedment(case, water_unit_weight_kn_m3=WATER,
                         water_unit_weight_source=WATER_SOURCE)
    ref = static_embedment(diameter_m=0.32385, submerged_weight_kn_per_m=0.5,
                           drainage="undrained", gamma_submerged_kn_per_m3=16.0 - WATER,
                           su_mudline_kpa=2.0, su_gradient_kpa_per_m=1.5)
    assert out["status"] == "computed"
    assert out["drainage"] == "undrained"
    assert out["penetration_m"] == pytest.approx(ref.penetration_m, rel=1e-12)
    assert out["z_over_d"] == pytest.approx(ref.z_over_d, rel=1e-12)
    assert out["inputs"]["gamma_submerged_kn_per_m3"] == pytest.approx(5.95)
    assert out["inputs"]["water_unit_weight_source"] == WATER_SOURCE
    assert out["clause_locator"] == "not established"


def test_drained_case_matches_static_embedment():
    case = [c for c in cases() if c["case_id"] == "od324-test_sand-operation"][0]
    out = case_embedment(case, water_unit_weight_kn_m3=WATER,
                         water_unit_weight_source=WATER_SOURCE)
    ref = static_embedment(diameter_m=0.32385, submerged_weight_kn_per_m=1.5,
                           drainage="drained", gamma_submerged_kn_per_m3=19.0 - WATER,
                           friction_angle_deg=32.0)
    assert out["status"] == "computed"
    assert out["penetration_m"] == pytest.approx(ref.penetration_m, rel=1e-12)


def test_matrix_carries_embedment_when_water_unit_weight_is_given():
    plain = cases()
    assert all("embedment" not in c["pipe_soil"] for c in plain)
    wired = cases(water_unit_weight_kn_m3=WATER, water_unit_weight_source=WATER_SOURCE)
    assert len(wired) == 4
    assert all(c["pipe_soil"]["embedment"]["status"] == "computed" for c in wired)
    # Heavier load case embeds deeper on the same seabed.
    clay = {c["load_case"]["name"]: c["pipe_soil"]["embedment"]["penetration_m"]
            for c in wired if c["soil"]["seabed_id"] == "test_clay"}
    assert clay["operation"] > clay["empty"]


def test_computed_embedment_preserves_unresolved_seabed_methods():
    rows = cases(water_unit_weight_kn_m3=WATER, water_unit_weight_source=WATER_SOURCE)
    assert len(rows) == 4
    for row in rows:
        assert row["pipe_soil"]["embedment"]["status"] == "computed"
        row["gaps"] = []
        result = seabed_spec_from_case(
            row, normal_stiffness_kn_per_m_per_m2=100,
            shear_stiffness_kn_per_m_per_m2=50, stiffness_source="illustrative input")
        assert result["status"] == "incomplete"
        assert result["gaps"] == ["vertical_embedment"]


@pytest.mark.parametrize("seabed, key", [
    ("test_clay", "su_mudline_pa"),
    ("test_clay", "su_gradient_pa_per_m"),
    ("test_clay", "total_unit_weight_n_per_m3"),
    ("test_sand", "total_unit_weight_n_per_m3"),
    ("test_sand", "critical_state_friction_angle_deg"),
])
def test_explicit_gap_overrides_numeric_soil_value(seabed, key):
    inputs = synthetic_inputs()
    reason = "estimate only, not established for this depth"
    inputs.seabeds[seabed].gaps[key] = reason
    case = pipe_soil_case_matrix(
        PIPES, [seabed], ["empty"], inputs, water_unit_weight_kn_m3=WATER,
        water_unit_weight_source=WATER_SOURCE,
    )[0]
    assert case["soil"]["values"][key]["value"] > 0
    result = case["pipe_soil"]["embedment"]
    assert result["status"] == "not established"
    assert result["missing"] == {key: reason}
    assert "penetration_m" not in result


def test_committed_seabeds_name_the_missing_inputs():
    wired = pipe_soil_case_matrix(PIPES, load_cases=("empty",),
                                  water_unit_weight_kn_m3=WATER,
                                  water_unit_weight_source=WATER_SOURCE)
    by_seabed = {c["soil"]["seabed_id"]: c["pipe_soil"]["embedment"] for c in wired}
    assert set(by_seabed) == {"gom_generic_nc_clay", "onsoy_soft_clay", "oysand_sandy_silt"}
    for emb in by_seabed.values():
        assert emb["status"] == "not established"
        assert "penetration_m" not in emb
    assert set(by_seabed["gom_generic_nc_clay"]["missing"]) == {"total_unit_weight_n_per_m3"}
    assert set(by_seabed["onsoy_soft_clay"]["missing"]) == {
        "su_mudline_pa", "su_gradient_pa_per_m"}
    assert set(by_seabed["oysand_sandy_silt"]["missing"]) == {
        "total_unit_weight_n_per_m3", "critical_state_friction_angle_deg"}
    assert "qualified" in by_seabed["oysand_sandy_silt"]["missing"][
        "critical_state_friction_angle_deg"]


def test_weight_beyond_method_limit_is_not_established():
    heavy = [{"id": "heavy", "outer_diameter_m": 0.1,
              "submerged_weight_n_per_m": {"empty": 1.0e6}}]
    case = pipe_soil_case_matrix(heavy, inputs=synthetic_inputs(), seabed_ids=["test_clay"],
                                 load_cases=("empty",))[0]
    out = case_embedment(case, water_unit_weight_kn_m3=WATER,
                         water_unit_weight_source=WATER_SOURCE)
    assert out["status"] == "not established"
    assert "method limit" in out["reason"]


@pytest.mark.parametrize("kw", [
    {"water_unit_weight_kn_m3": WATER, "water_unit_weight_source": ""},
    {"water_unit_weight_kn_m3": 0.0, "water_unit_weight_source": WATER_SOURCE},
    {"water_unit_weight_kn_m3": float("nan"), "water_unit_weight_source": WATER_SOURCE},
    {"water_unit_weight_kn_m3": 16.0, "water_unit_weight_source": WATER_SOURCE},
])
def test_bad_water_unit_weight_is_refused(kw):
    with pytest.raises(PipeSoilInputError):
        case_embedment(cases()[0], **kw)


def test_matrix_needs_both_water_arguments():
    with pytest.raises(PipeSoilInputError, match="water_unit_weight_source"):
        cases(water_unit_weight_kn_m3=WATER)


def test_non_case_is_refused():
    with pytest.raises(PipeSoilInputError, match="not a case"):
        case_embedment({"soil": {}}, water_unit_weight_kn_m3=WATER,
                       water_unit_weight_source=WATER_SOURCE)


def test_reject_inconsistent_declared_unit():
    case = cases()[0]
    case["soil"]["values"]["su_mudline_pa"].update(value=2, unit="kPa")
    with pytest.raises(PipeSoilInputError, match="su_mudline_pa"):
        case_embedment(case, water_unit_weight_kn_m3=WATER, water_unit_weight_source=WATER_SOURCE)


def test_declared_si_values_accept_numpy_integers():
    case = cases()[0]
    case["soil"]["values"]["su_mudline_pa"]["value"] = np.int32(2000)
    out = case_embedment(case, water_unit_weight_kn_m3=WATER, water_unit_weight_source=WATER_SOURCE)
    assert out["status"] == "computed"
    assert out["inputs"]["su_mudline_kpa"] == 2.0


def test_case_numbers_are_checked_before_unit_conversion():
    for bad in (True, np.bool_(True), "0.3", "bad", np.ma.masked, None, np.nan,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1 + 0j):
        for group, field in (("geometry", "outer_diameter_m"),
                             ("load_case", "submerged_weight_n_per_m")):
            case = cases()[0]
            case[group][field] = bad
            with pytest.raises(PipeSoilInputError, match=field):
                case_embedment(case, water_unit_weight_kn_m3=WATER, water_unit_weight_source=WATER_SOURCE)
