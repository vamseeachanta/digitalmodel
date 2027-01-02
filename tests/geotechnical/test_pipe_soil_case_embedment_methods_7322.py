"""Touchdown and method 1 embedment wired into the neutral pipe-soil cases (#7322).

``case_embedment(method=...)`` selects ``static`` (default), ``touchdown``
(``pipe_embedment.touchdown_embedment``) or ``method1``
(``pipe_embedment.static_embedment_method1``). Touchdown needs the pipe's
bending stiffness and the lay tension at touchdown; the caller gives both per
pipe in the matrix. Method 1 is an undrained form and is not established on
sand. The seabed values are synthetic test inputs, not data; each result must
equal the module function for the same inputs.
"""

import pytest

from digitalmodel.geotechnical.pipe_embedment import (
    static_embedment_method1,
    touchdown_embedment,
)
from digitalmodel.geotechnical.pipe_soil_inputs import (
    PipeSoilInputError,
    PipeSoilInputs,
    Seabed,
    TracedValue,
    case_embedment,
    pipe_soil_case_matrix,
)

WATER = 10.05
WATER_SOURCE = "caller input for the test, not a design value"
EI_N_M2 = 5.0e7     # 50 000 kN m2
T0_N = 1.5e5        # 150 kN
PIPES = [{"id": "od324", "outer_diameter_m": 0.32385,
          "submerged_weight_n_per_m": {"empty": 500.0, "operation": 1500.0},
          "bending_stiffness_n_m2": EI_N_M2, "lay_tension_n": T0_N}]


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


def cases(pipes=PIPES, **kw):
    return pipe_soil_case_matrix(pipes, inputs=synthetic_inputs(),
                                 load_cases=("empty", "operation"), **kw)


def by_id(cs, case_id):
    return [c for c in cs if c["case_id"] == case_id][0]


WATER_KW = dict(water_unit_weight_kn_m3=WATER, water_unit_weight_source=WATER_SOURCE)


def test_touchdown_clay_case_matches_touchdown_embedment():
    case = by_id(cases(), "od324-test_clay-operation")
    out = case_embedment(case, method="touchdown", **WATER_KW)
    ref = touchdown_embedment(
        diameter_m=0.32385, submerged_weight_kn_per_m=1.5, drainage="undrained",
        gamma_submerged_kn_per_m3=16.0 - WATER, su_mudline_kpa=2.0,
        su_gradient_kpa_per_m=1.5, bending_stiffness_knm2=50000.0, lay_tension_kn=150.0)
    assert out["status"] == "computed"
    assert out["method"] == "touchdown_embedment"
    assert out["penetration_m"] == pytest.approx(ref.penetration_m, rel=1e-12)
    assert out["lay_factor"] == pytest.approx(ref.lay_factor, rel=1e-12)
    assert out["static_penetration_m"] == pytest.approx(ref.static_penetration_m, rel=1e-12)
    assert out["penetration_m"] > out["static_penetration_m"]
    assert out["inputs"]["bending_stiffness_knm2"] == pytest.approx(50000.0)
    assert out["inputs"]["lay_tension_kn"] == pytest.approx(150.0)
    assert out["clause_locator"] == "not established"


def test_documented_load_concentration_matches_the_lay_factor():
    case = by_id(cases(), "od324-test_clay-operation")
    results = {m: case_embedment(case, method=m, **WATER_KW)
               for m in ("static", "touchdown", "method1")}
    assert [m for m, result in results.items() if "lay_factor" in result] == ["touchdown"]
    assert results["touchdown"]["lay_factor"] == pytest.approx(1.863285253)
    assert results["touchdown"]["penetration_m"] == pytest.approx(0.062429859)
    assert results["static"]["penetration_m"] == pytest.approx(0.014476923)
    doc = " ".join(case_embedment.__doc__.split())
    assert "Only ``touchdown`` includes touchdown load concentration" in doc
    assert "All three methods exclude dynamic lay effects" in doc


def test_touchdown_sand_case_matches_touchdown_embedment():
    case = by_id(cases(), "od324-test_sand-operation")
    out = case_embedment(case, method="touchdown", **WATER_KW)
    ref = touchdown_embedment(
        diameter_m=0.32385, submerged_weight_kn_per_m=1.5, drainage="drained",
        gamma_submerged_kn_per_m3=19.0 - WATER, friction_angle_deg=32.0,
        bending_stiffness_knm2=50000.0, lay_tension_kn=150.0)
    assert out["status"] == "computed"
    assert out["penetration_m"] == pytest.approx(ref.penetration_m, rel=1e-12)


def test_touchdown_without_pipe_stiffness_or_tension_names_them():
    bare = [{"id": "bare", "outer_diameter_m": 0.32385,
             "submerged_weight_n_per_m": {"empty": 500.0, "operation": 1500.0}}]
    out = case_embedment(cases(bare)[0], method="touchdown", **WATER_KW)
    assert out["status"] == "not established"
    assert set(out["missing"]) == {"bending_stiffness_n_m2", "lay_tension_n"}


def test_touchdown_tension_below_form_minimum_is_not_established():
    low = [dict(PIPES[0], lay_tension_n=1.0e3)]
    out = case_embedment(cases(low)[0], method="touchdown", **WATER_KW)
    assert out["status"] == "not established"
    assert "minimum" in out["reason"]


def test_method1_clay_case_matches_static_embedment_method1():
    case = by_id(cases(), "od324-test_clay-empty")
    out = case_embedment(case, method="method1", **WATER_KW)
    ref = static_embedment_method1(
        diameter_m=0.32385, submerged_weight_kn_per_m=0.5, su_mudline_kpa=2.0,
        su_gradient_kpa_per_m=1.5, gamma_submerged_kn_per_m3=16.0 - WATER)
    assert out["status"] == "computed"
    assert out["method"] == "static_embedment_method1"
    assert out["drainage"] == "undrained"
    assert out["penetration_m"] == pytest.approx(ref.penetration_m, rel=1e-12)
    assert out["reference"] == ref.reference


def test_method1_passes_roughness_and_nc():
    case = by_id(cases(), "od324-test_clay-empty")
    out = case_embedment(case, method="method1", roughness=1.0,
                         bearing_capacity_factor=5.14, **WATER_KW)
    ref = static_embedment_method1(
        diameter_m=0.32385, submerged_weight_kn_per_m=0.5, su_mudline_kpa=2.0,
        su_gradient_kpa_per_m=1.5, gamma_submerged_kn_per_m3=16.0 - WATER,
        roughness=1.0)
    assert out["penetration_m"] == pytest.approx(ref.penetration_m, rel=1e-12)
    assert out["inputs"]["roughness"] == 1.0


def test_method1_on_sand_is_not_established():
    out = case_embedment(by_id(cases(), "od324-test_sand-empty"), method="method1",
                         **WATER_KW)
    assert out["status"] == "not established"
    assert "undrained" in out["reason"]


def test_static_is_the_default_and_unchanged():
    case = by_id(cases(), "od324-test_clay-empty")
    assert case_embedment(case, **WATER_KW) == case_embedment(case, method="static",
                                                              **WATER_KW)


def test_unknown_method_is_refused():
    with pytest.raises(PipeSoilInputError, match="method"):
        case_embedment(cases()[0], method="dynamic", **WATER_KW)


def test_matrix_adds_requested_methods_and_pipe_properties():
    wired = cases(embedment_methods=("static", "touchdown", "method1"), **WATER_KW)
    case = by_id(wired, "od324-test_clay-operation")
    assert case["geometry"]["bending_stiffness_n_m2"] == EI_N_M2
    assert case["geometry"]["lay_tension_n"] == T0_N
    ps = case["pipe_soil"]
    assert ps["embedment"]["status"] == "computed"
    assert ps["embedment_touchdown"]["status"] == "computed"
    assert ps["embedment_method1"]["status"] == "computed"
    assert ps["embedment_touchdown"]["penetration_m"] > ps["embedment"]["penetration_m"]
    sand = by_id(wired, "od324-test_sand-operation")["pipe_soil"]
    assert sand["embedment_method1"]["status"] == "not established"


def test_matrix_default_keeps_static_only():
    wired = cases(**WATER_KW)
    assert all(set(k for k in c["pipe_soil"] if k.startswith("embedment")) == {"embedment"}
               for c in wired)


def test_matrix_refuses_bad_pipe_properties_and_methods():
    with pytest.raises(PipeSoilInputError, match="bending_stiffness_n_m2"):
        cases([dict(PIPES[0], bending_stiffness_n_m2=-1.0)])
    with pytest.raises(PipeSoilInputError, match="embedment_methods"):
        cases(embedment_methods=("dynamic",), **WATER_KW)


def _edge_case(w_n_per_m, su_pa=40.0):
    # D 0.85 m, su 0.04 + 1.0 z kPa, gamma' 16 - 10 = 6 kN/m3: x = 10 at z = 0.05 m.
    clay = Seabed("edge_clay", "clay", "synthetic clay", {
        "su_mudline_pa": traced(su_pa, "Pa"),
        "su_gradient_pa_per_m": traced(1000.0, "Pa/m"),
        "total_unit_weight_n_per_m3": traced(16000.0, "N/m**3"),
    })
    inputs = PipeSoilInputs(seabeds={"edge_clay": clay},
                            methods={"vertical_embedment": {"status": "not established"}})
    pipe = [{"id": "p850", "outer_diameter_m": 0.85,
             "submerged_weight_n_per_m": {"empty": w_n_per_m}}]
    return pipe_soil_case_matrix(pipe, inputs=inputs, load_cases=("empty",))[0]


def test_method1_case_on_the_fit_boundary_is_computed():
    out = case_embedment(_edge_case(274.44291378558905), method="method1",
                         water_unit_weight_kn_m3=10.0, water_unit_weight_source=WATER_SOURCE)
    assert out["status"] == "computed"
    assert out["penetration_m"] == pytest.approx(0.05, abs=1e-11)


def test_method1_case_above_the_fit_boundary_is_not_established():
    out = case_embedment(_edge_case(274.4429137858), method="method1",
                         water_unit_weight_kn_m3=10.0, water_unit_weight_source=WATER_SOURCE)
    assert out["status"] == "not established"
    assert "fit boundary" in out["reason"]
