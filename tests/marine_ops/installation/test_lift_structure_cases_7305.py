"""Subsea lift structure catalogue, hand checks and neutral cases (#7305).

Rows come from the converted public OrcaFlex examples F01 held in
docs/domains/orcaflex/examples/modular/F01/.
"""

from __future__ import annotations

import datetime
import json
import math
import shutil
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.marine_ops.installation import lift_structure_cases as lift
from digitalmodel.marine_ops.installation.lift_structure_cases import (
    DATABASE_DIR,
    STANDARD_GRAVITY,
    added_mass_kg,
    drag_force_n,
    expand_cases,
    extract_row,
    load_lift_structures,
    submerged_weight_n,
)

ROOT = Path(__file__).resolve().parents[3]
RHO = 1025.0
PROFILE = "CurrentDepth, CurrentFactor, CurrentRotation"


@pytest.fixture(scope="module")
def rows():
    return load_lift_structures(DATABASE_DIR)


def _same(a, b):
    if isinstance(a, dict):
        return a.keys() == b.keys() and all(_same(a[k], b[k]) for k in a)
    if isinstance(a, list):
        return len(a) == len(b) and all(_same(x, y) for x, y in zip(a, b))
    if isinstance(a, float) or isinstance(b, float):
        return a == pytest.approx(b, rel=1e-12)
    return a == b


def test_cited_structures(rows):
    assert [row["id"] for row in rows] == ["orcina-f01-lowered-cone",
                                           "orcina-f01-trapped-water-pile",
                                           "orcina-f07-suction-anchor"]
    assert {row["citation"]["catalogue_number"] for row in rows} == {"F01", "F07"}


@pytest.mark.parametrize("index", [0, 1])
def test_row_equals_its_example_extraction(rows, index):
    row = rows[index]
    expected = extract_row(ROOT / row["source_dir"], row["buoy_name"], row.get("slam_buoy_name"))
    for key, value in expected.items():
        assert _same(row[key], value), key


def test_spot_values_from_f01(rows):
    # F01 Lowered cone includes/08_buoys.yml 'Lumped Cone' and 'Slam Buoy' (te, m3, m2).
    cone = rows[0]
    assert cone["mass_kg"] == pytest.approx(300e3)
    assert cone["displaced_volume_m3"] == 281.762
    assert cone["height_m"] == 10.0
    assert cone["drag_area_m2"] == [52.5, 52.5, 78.54]
    assert cone["drag_coefficient"] == [0.85, 0.85, 1.12]
    assert cone["added_mass_coefficient"] == [0.6, 0.6, 1.183031542]
    assert cone["slam_area_m2"] == 78.54
    assert cone["water_depth_m"] == 100.0
    # F01 Trapped water 'Lumped Buoy1': hollow pile, local z along the pile axis.
    pile = rows[1]
    assert pile["mass_kg"] == pytest.approx(169.55e3)
    assert pile["displaced_volume_m3"] == 21.598449
    assert pile["initial_attitude_deg"] == [0.0, 90.0, 90.0]
    assert pile["slam_area_m2"] is None
    assert pile["source_environment"]["sea_state"]["hs_m"] == 1.0


def test_submerged_weight_hand_check(rows):
    # (M - rho V) g
    expected = (300e3 - RHO * 281.762) * 9.80665
    assert submerged_weight_n(rows[0]) == pytest.approx(expected, rel=1e-12)
    assert expected == pytest.approx(109775.15, abs=0.01)
    assert submerged_weight_n(rows[1]) == pytest.approx(
        (169.55e3 - RHO * 21.598449) * 9.80665, rel=1e-12)
    assert STANDARD_GRAVITY == 9.80665


def test_added_mass_and_drag_hand_checks(rows):
    # Added mass Ca rho V per local axis; drag 0.5 rho Cd A v^2.
    assert added_mass_kg(rows[0]) == pytest.approx(
        [0.6 * RHO * 281.762, 0.6 * RHO * 281.762, 1.183031542 * RHO * 281.762], rel=1e-12)
    assert added_mass_kg(rows[0])[2] == pytest.approx(341667.0, abs=1.0)
    assert drag_force_n(rows[0], [0.0, 0.0, 1.0]) == pytest.approx(
        [0.0, 0.0, 0.5 * RHO * 1.12 * 78.54], rel=1e-12)
    assert drag_force_n(rows[0], [0.0, 0.0, -2.0])[2] == pytest.approx(
        -0.5 * RHO * 1.12 * 78.54 * 4.0, rel=1e-12)


def test_worked_matrix_has_18_cases(rows):
    sea_states = [{"name": "source"},
                  {"name": "hs1p5", "type": "jonswap", "hs_m": 1.5, "tp_s": 8.0},
                  {"name": "hs2p5", "type": "jonswap", "hs_m": 2.5, "tp_s": 10.0}]
    cases = expand_cases(rows[:2], sea_states=sea_states, lowering_depths_m=[0.0, 10.0, 50.0])
    assert len(cases) == 2 * 3 * 3
    assert len({case["case_id"] for case in cases}) == 18
    first = cases[0]
    assert first["environment"]["sea_state_source"] == "cited: row source environment"
    assert first["load_case"]["depth_source"] == "parametric input"
    assert first["hand_checks"]["submerged_weight_n"] == pytest.approx(109775.15, abs=0.01)
    assert cases[3]["environment"]["sea_state"]["hs_m"] == 1.5
    assert cases[3]["environment"]["sea_state_source"] == "parametric input, not site data"
    assert first["environment"]["water_depth_m"] == 100.0
    json.dumps(cases)


def test_lowering_depth_beyond_water_depth_refused(rows):
    with pytest.raises(ValueError):
        expand_cases(rows, sea_states=[{"name": "source"}], lowering_depths_m=[150.0])


@pytest.mark.parametrize("bad", [[], [math.nan], [5.0, 5.0], [-1.0]])
def test_bad_depths_refused(rows, bad):
    with pytest.raises(ValueError):
        expand_cases(rows, sea_states=[{"name": "source"}], lowering_depths_m=bad)


def test_unresolved_citation_fails_closed(tmp_path):
    target = tmp_path / "subsea_lift_structures"
    shutil.copytree(DATABASE_DIR, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["citation_id"] = "missing"
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_lift_structures(target)


@pytest.fixture(scope="module")
def pile_includes(rows):
    source = ROOT / rows[1]["source_dir"]
    return {name: lift._include(source, name)
            for name in ("01_general.yml", "03_environment.yml", "08_buoys.yml")}


@pytest.fixture
def pile_env(pile_includes, monkeypatch):
    # Only the environment varies. Keep a fresh mapping for each F01 case.
    env = pile_includes["03_environment.yml"]["Environment"].copy()
    includes = {**pile_includes, "03_environment.yml": {"Environment": env}}
    monkeypatch.setattr(lift, "_include", lambda folder, name: includes[name])
    return env


def test_horizontal_current_factor_is_applied(rows, pile_env):
    pile_env["HorizontalCurrentFactor"] = 0.5
    pile = extract_row(ROOT / rows[1]["source_dir"], rows[1]["buoy_name"])
    assert pile["source_environment"]["current"]["speed_m_s"] == 0.5


@pytest.mark.parametrize("factor, rotation, speed, direction", [
    (-1, 180, 1.0, 90.0),
    (-0.5, np.int32(135), 0.5, 45.0),
    (0.5, np.int32(-45), 0.5, 45.0),
    (-0.0, "9e1", 0.0, 180.0),
])
def test_uniform_rotation_precedes_reversal(rows, pile_env, factor, rotation, speed, direction):
    # F01 Trapped water gives 1 m/s at 90 deg. Orcina's variation scheme
    # adds the profile rotation, then a negative factor turns it another 180 deg.
    pile_env["HorizontalCurrentFactor"] = factor
    pile_env[PROFILE] = [[0, 1, rotation], [100, 1, rotation]]
    pile = extract_row(ROOT / rows[1]["source_dir"], rows[1]["buoy_name"])
    current = pile["source_environment"]["current"]
    assert current["speed_m_s"] == pytest.approx(speed)
    assert current["direction_deg"] == pytest.approx(direction)


def test_omitted_horizontal_factor_keeps_rotated_current(rows, pile_env):
    pile_env.pop("HorizontalCurrentFactor")
    pile_env[PROFILE] = np.array([[0, 1, -120]], dtype=np.int32)
    pile = extract_row(ROOT / rows[1]["source_dir"], rows[1]["buoy_name"])
    assert pile["source_environment"]["current"] == {
        "profile": "uniform", "speed_m_s": 1.0, "direction_deg": 330.0,
    }


def test_scaled_current_must_be_finite(rows, pile_env):
    pile_env["RefCurrentSpeed"] = 1e308
    pile_env["HorizontalCurrentFactor"] = -2
    with pytest.raises(ValueError, match="scaled current speed"):
        extract_row(ROOT / rows[1]["source_dir"], rows[1]["buoy_name"])


@pytest.mark.parametrize("profile", [
    [[0, 1, 0], [50, 1, 45], [100, 1, 0]],
    [[0, 1, 45], [100, 1, 0]],
    [[0, 1, 0], [100, 1, 45]],
    [[0, 1, 0], [100, 0.5, 0]],
    [[0, 1], [100, 1]],
    [],
])
def test_reversal_requires_complete_uniform_profile(rows, pile_env, profile):
    pile_env["HorizontalCurrentFactor"] = -1
    pile_env[PROFILE] = profile
    with pytest.raises(ValueError, match="current profile"):
        extract_row(ROOT / rows[1]["source_dir"], rows[1]["buoy_name"])


@pytest.mark.parametrize("factor, speed, direction", [
    (-0.5, 0.5, 270.0), (-1.0, 1.0, 270.0), (np.int32(-1), 1.0, 270.0),
    (np.float32(-0.5), 0.5, 270.0), (-0.0, 0.0, 90.0), ("-5e-1", 0.5, 270.0),
    (np.int64(2), 2.0, 90.0)])
def test_negative_horizontal_current_factor_reverses_direction(rows, pile_env, factor,
                                                               speed, direction):
    # F01 Trapped water: reference current 1 m/s towards 90 deg.
    pile_env["HorizontalCurrentFactor"] = factor
    pile = extract_row(ROOT / rows[1]["source_dir"], rows[1]["buoy_name"])
    current = pile["source_environment"]["current"]
    assert current["speed_m_s"] == pytest.approx(speed)
    assert math.copysign(1.0, current["speed_m_s"]) == 1.0
    assert current["direction_deg"] == pytest.approx(direction)


@pytest.mark.parametrize("field", [
    "RefCurrentSpeed", "RefCurrentDirection", "HorizontalCurrentFactor",
    "CurrentDepth", "CurrentFactor", "CurrentRotation",
])
@pytest.mark.parametrize("bad", [
    True, np.bool_(True), math.nan, -math.inf, math.inf, np.float64("nan"), 1 + 0j, None,
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), datetime.date(2026, 1, 1),
    datetime.datetime(2026, 1, 1), datetime.time(1, 30), datetime.timedelta(seconds=1),
    "", "abc", "1:30", np.ma.masked, [0.5],
])
def test_bad_current_value_refused(rows, pile_env, field, bad):
    columns = PROFILE.split(", ")
    if field in columns:
        profile = [[0, 1, 0], [100, 1, 0]]
        profile[1][columns.index(field)] = bad
        pile_env[PROFILE] = profile
        label = "current profile"
    else:
        pile_env[field] = bad
        label = field
    with pytest.raises((TypeError, ValueError), match=label):
        extract_row(ROOT / rows[1]["source_dir"], rows[1]["buoy_name"])


@pytest.mark.parametrize("value", ["null", ""])
def test_explicit_null_is_not_the_orcaflex_default(rows, tmp_path, value):
    source = ROOT / rows[1]["source_dir"]
    includes = shutil.copytree(source / "includes", tmp_path / "includes")
    path = includes / "03_environment.yml"
    text = path.read_text(encoding="utf-8")
    path.write_text(text.replace("HorizontalCurrentFactor: ~", f"HorizontalCurrentFactor: {value}"),
                    encoding="utf-8")
    with pytest.raises(TypeError, match="HorizontalCurrentFactor"):
        extract_row(tmp_path, rows[1]["buoy_name"])


def test_depth_cases_own_their_nested_inputs(rows):
    sea = {"name": "hs1p5", "type": "jonswap", "hs_m": 1.5, "tp_s": 8.0}
    first, second = expand_cases(rows[:1], sea_states=[sea], lowering_depths_m=[0, 10])
    first["environment"]["sea_state"]["hs_m"] = 3
    first["hand_checks"]["added_mass_kg"][0] = 0
    assert second["environment"]["sea_state"]["hs_m"] == 1.5
    assert second["hand_checks"]["added_mass_kg"][0] == pytest.approx(173283.63)


def test_synthetic_environment_keeps_its_provenance(tmp_path):
    target = tmp_path / DATABASE_DIR.name
    shutil.copytree(DATABASE_DIR, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["status"] = "synthetic"
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    sources = target / "sources.yml"
    sources.write_text(sources.read_text(encoding="utf-8").replace(
        "public_example_model", "synthetic_fixture", 1), encoding="utf-8")
    rows = load_lift_structures(target, allow_synthetic=True)
    case, = expand_cases(rows[:1], sea_states=[{"name": "source"}], lowering_depths_m=[0])
    for key in ("sea_state_source", "current_source"):
        assert case["environment"][key] == "synthetic: row source environment"
    assert case["sources"]["status"] == "synthetic"
