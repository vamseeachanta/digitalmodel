"""Lateral buckling input catalogue and case generator (#7299, slice 1).

Spot values are the Hobbs (1984) Table 1 mode coefficients, as already
transcribed in global_buckling/models.py (MODE_CONSTANTS).
"""

import math
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_lateral_buckling,
)
from digitalmodel.subsea.pipeline.global_buckling import (
    PipeSection,
    SoilResistance,
    effective_driving_force,
    screen_modes,
)
from digitalmodel.subsea.pipeline.global_buckling.buckling_cases import (
    CASE_SCHEMA,
    DEFAULT_CATALOGUE,
    constants_from_catalogue,
    evaluate_case,
    expand_cases,
)
from digitalmodel.subsea.pipeline.global_buckling.models import MODE_CONSTANTS, HobbsMode

ROOT = Path(__file__).resolve().parents[3]
CATALOGUE = ROOT / "data" / "lateral_buckling"
FINITE = (HobbsMode.MODE_1, HobbsMode.MODE_2, HobbsMode.MODE_3, HobbsMode.MODE_4)

PIPES = [
    {"name": "p273", "od_m": 0.273, "wt_m": 0.0127, "submerged_weight_n_per_m": 600.0},
    {"name": "p324", "od_m": 0.3239, "wt_m": 0.0159, "submerged_weight_n_per_m": 900.0},
]
COMMON = {"e_modulus_pa": 207e9, "thermal_expansion_per_K": 1.17e-5, "poisson_ratio": 0.3,
          "residual_lay_tension_N": 0.0, "axial_frictions": [0.5]}


def _matrix():
    return expand_cases(pipes=PIPES, temperature_rises_K=[40.0, 70.0, 100.0],
                        internal_pressures_pa=[0.0, 20e6], lateral_frictions=[0.4, 0.8, 1.2],
                        **COMMON)


def test_catalogue_is_the_default_and_loads():
    assert DEFAULT_CATALOGUE == CATALOGUE
    rows = load_lateral_buckling(CATALOGUE)
    assert len(rows) == 4 * 5
    assert {row["citation"]["table"] for row in rows} == {"Table 1"}


@pytest.mark.parametrize("mode", FINITE)
def test_catalogue_matches_the_engine_constants(mode):
    constants = constants_from_catalogue()[mode.value]
    engine = MODE_CONSTANTS[mode]
    for name in ("k1", "k2", "k3", "k4", "k5"):
        assert constants[name]["value"] == pytest.approx(getattr(engine, name), rel=1e-6)
    assert constants["k1"]["source"].startswith("Hobbs (1984) Table 1, mode")


def test_spot_values():
    constants = constants_from_catalogue()
    assert constants["1"]["k1"]["value"] == 80.76
    assert constants["3"]["k4"]["value"] == 1.032e-2
    assert constants["4"]["k5"]["value"] == 0.1483
    assert constants["2"]["k1"]["value"] == pytest.approx(4 * math.pi**2, rel=1e-6)


def test_a_drifted_constant_is_refused(tmp_path):
    for name in ("schema.json", "sources.yml"):
        (tmp_path / name).write_text((CATALOGUE / name).read_text(encoding="utf-8"),
                                     encoding="utf-8")
    text = (CATALOGUE / "data.json").read_text(encoding="utf-8")
    (tmp_path / "data.json").write_text(text.replace("80.76", "80.67", 1), encoding="utf-8")
    load_lateral_buckling(tmp_path)  # the file is still well-formed
    with pytest.raises(ValueError, match="differs from the engine"):
        expand_cases(pipes=PIPES[:1], temperature_rises_K=[40.0], internal_pressures_pa=[0.0],
                     lateral_frictions=[0.4], catalogue=tmp_path, **COMMON)


def test_negative_constant_is_refused(tmp_path):
    for name in ("schema.json", "sources.yml"):
        (tmp_path / name).write_text((CATALOGUE / name).read_text(encoding="utf-8"),
                                     encoding="utf-8")
    text = (CATALOGUE / "data.json").read_text(encoding="utf-8")
    (tmp_path / "data.json").write_text(text.replace("80.76", "-80.76", 1), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_lateral_buckling(tmp_path)


def test_worked_matrix_has_36_cases_with_the_neutral_keys():
    cases = _matrix()
    assert len(cases) == 2 * 3 * 2 * 3 * 1 == 36
    assert len({case["case_id"] for case in cases}) == 36
    assert all(tuple(case) == CASE_SCHEMA for case in cases)
    assert all(case["status"] == "incomplete" for case in cases)
    assert cases[0]["case_id"] == "p273-dt40-p0-fa0.5-fl0.4"


def test_evaluation_matches_the_engine():
    case = _matrix()[-1]  # p324, dT 100 K, 20 MPa, lateral 1.2
    result = evaluate_case(case)
    pipe = PipeSection.from_dimensions(e_modulus_pa=207e9, od_m=0.3239, wt_m=0.0159,
                                       submerged_weight_N_m=900.0,
                                       thermal_expansion_per_K=1.17e-5)
    soil = SoilResistance(axial_friction=0.5, lateral_friction=1.2)
    driving = effective_driving_force(pipe, temperature_rise_K=100.0, internal_pressure_pa=20e6,
                                      poisson_ratio=0.3)
    governing = screen_modes(pipe, soil, driving, modes=FINITE)[0]
    assert result["driving_force_N"] == pytest.approx(driving)
    assert result["governing_mode"] == governing.mode.value
    assert result["critical_force_N"] == pytest.approx(governing.critical_state.far_field_force_N)
    assert result["utilisation"] == pytest.approx(governing.utilisation)
    assert result["susceptible"] is governing.susceptible
    assert result["status"] == "incomplete"
    assert any("DNV-RP-F110" in gap for gap in result["gaps"])


def test_higher_lateral_friction_raises_the_critical_force():
    by_key = {}
    for case in _matrix():
        g, load = case["geometry"], case["load_case"]
        key = (g["pipe"], load["temperature_rise_K"], load["internal_pressure_pa"])
        by_key.setdefault(key, []).append(evaluate_case(case)["critical_force_N"])
    assert all(forces == sorted(forces) for forces in by_key.values())


@pytest.mark.parametrize("bad", [
    {"temperature_rises_K": []},
    {"lateral_frictions": [0.0]},
    {"internal_pressures_pa": [True]},
    {"poisson_ratio": 0.6},
    {"pipes": [{"name": "x", "od_m": 0.2, "wt_m": 0.1, "submerged_weight_n_per_m": 1.0}]},
])
def test_bad_inputs_are_refused(bad):
    kwargs = dict(pipes=PIPES, temperature_rises_K=[40.0], internal_pressures_pa=[0.0],
                  lateral_frictions=[0.4], **COMMON)
    kwargs.update(bad)
    with pytest.raises(ValueError):
        expand_cases(**kwargs)


@pytest.mark.parametrize("prepend", [True, False])
def test_duplicate_mode_coefficient(tmp_path, prepend):
    import json
    import shutil

    directory = shutil.copytree(CATALOGUE, tmp_path / "catalogue")
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    rows = data["records"]
    rows.insert(0 if prepend else len(rows), dict(rows[0], id="conflict", value=40.38))
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate.*1.*k1"):
        constants_from_catalogue(directory)


@pytest.mark.parametrize("value", [28.2, math.nan, None])
def test_inconsistent_or_missing_case_coefficients(value):
    case, other = expand_cases(pipes=PIPES[1:], temperature_rises_K=[25, 40],
                               internal_pressures_pa=[0], lateral_frictions=[1.2], **COMMON)
    assert evaluate_case(case)["critical_force_N"] == pytest.approx(960003.67, abs=0.01)
    if value is None:
        del case["criteria"]["modes"]
    else:
        case["criteria"]["modes"]["3"]["k1"]["value"] = value
    with pytest.raises(ValueError, match="mode"):
        evaluate_case(case)
    assert other["criteria"]["modes"]["3"]["k1"]["value"] == 34.06
