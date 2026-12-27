# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Fix-forward of #7418 after the second reader's after-merge read (#7300).

1. Every winch that holds the pipe is in its row: E02 has ``Pipe Tensioner1``
   and ``Pipe Tensioner2``, 240 kN each (``12_winches.yml``), so the pipe's
   hold-back is 2 x 240 = 480 kN, not 240 kN.
2. ``expand_matrix`` recomputes the line type and the line length rule in
   every case: displaced mass rho_w pi/4 OD^2 at OD 0.25 m is
   1000 x 0.0490874 = 49.0874 kg/m and 1100 x 0.0490874 = 53.9961 kg/m; a
   0.30 m OD x 0.22 m ID pipe has A = pi/4 (0.09 - 0.0484) = 0.0326726 m^2 and
   steel mass 7850 A = 256.4796 kg/m.
3. ``expand_matrix`` holds case values to the row schema: depth, sea water
   density, Hs and Tz > 0.
4. The source sea state of every row records its spectral directions and
   spreading exponent (E03: 5 directions, exponent 24).
5. A coating above 0 is refused, because ``line_type`` does not model it.

Comparator: the public Orcina E01 to E04 model files held in
``docs/domains/orcaflex/examples/modular/`` (OrcaFlex SI units: m, te, kN).
"""

import datetime
import json
import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems import pipelay_cases
from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.parametrics.case_spec import validate_case_spec

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/pipelay_installation"
EXAMPLES = ROOT / "docs/domains/orcaflex/examples/modular"
KN = 1000.0
FOLDERS = {
    "e01-simple-stinger": "E01/E01 Simple geometry stinger",
    "e01-explicit-stinger": "E01/E01 Explicit geometry stinger",
    "e02-hinged-stinger-piggyback": "E02/E02 Rigid hinged stinger with piggyback line",
    "e03-detailed-hinged-stinger": "E03/E03 Detailed hinged stinger",
    "e04-articulated-stinger": "E04/E04 Articulated stinger",
}
E01, E02, E03 = ("e01-simple-stinger", "e02-hinged-stinger-piggyback",
                 "e03-detailed-hinged-stinger")
# Wave-train fields that set the sea, and the row field that records each.
WAVE_FIELDS = {
    "WaveType": "type",
    "WaveHs": "hs_m",
    "WaveTz": "tz_s",
    "WaveDirection": "direction_deg",
    "WaveNumberOfSpectralDirections": "spectral_directions",
    "WaveDirectionSpreadingExponent": "spreading_exponent",
    "WaveJONSWAPParameters": "jonswap_parameters",
}
# Fields of the spectrum's numerical discretisation and time origin, not of the sea.
WAVE_NUMERICS = {
    "Name", "WaveOrigin", "WaveTimeOrigin", "WaveNumberOfComponents",
    "WaveNumberOfComponentsPerDirection", "WaveSpectrumMinRelFrequency",
    "WaveSpectrumMaxRelFrequency", "WaveSpectrumMaxComponentFrequencyRange",
}
REFUSED = [
    True, False, np.bool_(True), np.ma.masked, float("nan"), float("inf"), None,
    np.timedelta64(1, "s"), np.datetime64("2020-01-01"), datetime.timedelta(seconds=1),
    datetime.datetime(2020, 1, 1), 1 + 0j, np.complex128(1), "1.0", "abc", "",
]


def _source_pipe_winches(row_id):
    """Every winch of the source model with a connection on the line ``Pipe``."""
    path = EXAMPLES / FOLDERS[row_id] / "includes" / "12_winches.yml"
    if not path.exists():
        return []
    winches = yaml.safe_load(path.read_text(encoding="utf-8"))["Winches"]
    result = []
    for winch in winches:
        (key,) = [k for k in winch if k.startswith("Connection,")]
        on_pipe = [c for c in winch[key] if c[0] == "Pipe"]
        if not on_pipe:
            continue
        stages = winch["StageMode, StageValue"]
        assert stages[-1][0] == "Specified tension"
        assert all(c[4] == "End A" for c in on_pipe)
        result.append({"name": winch["Name"], "set_tension_n": stages[-1][1] * KN,
                       "pipe_arc_lengths_m": [c[3] for c in on_pipe]})
    return result


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in pipelay_cases.load_pipelay_installation(DIRECTORY)}


def _copy(tmp_path):
    target = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, target)
    return target


def _edit(directory, change):
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    change(data)
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")


def _index(row_id):
    data = json.loads((DIRECTORY / "data.json").read_text(encoding="utf-8"))
    return [r["id"] for r in data["records"]].index(row_id)


# Point 1: every pipe winch.

@pytest.mark.parametrize("row_id", sorted(FOLDERS))
def test_row_tension_is_the_sum_of_every_source_pipe_winch(rows, row_id):
    source = _source_pipe_winches(row_id)
    row = rows[row_id]
    total = sum(w["set_tension_n"] for w in source) if source else None
    assert row["tensioner_set_tension_n"] == total
    recorded = row["pipe_tensioners"]
    assert [w["name"] for w in recorded] == [w["name"] for w in source]
    for got, want in zip(recorded, source):
        assert got["set_tension_n"] == want["set_tension_n"]
        assert got["pipe_arc_lengths_m"] == pytest.approx(want["pipe_arc_lengths_m"],
                                                          rel=0.0, abs=1e-9)


def test_e02_holds_the_pipe_with_two_winches_of_240_kn(rows):
    assert rows[E02]["tensioner_set_tension_n"] == 480_000.0  # 2 x 240 kN
    block = pipelay_cases.slay_tensioner(E02)
    assert block["tensioner"]["tension_value"] == pytest.approx(480.0, rel=1e-12)
    assert any("Pipe Tensioner2" in note for note in block["notes"])
    spec = pipelay_cases.base_case_spec(E02, DIRECTORY)
    assert spec["structure"]["tensioner_set_tension_n"] == 480_000.0
    assert "2 pipe winches" in spec["structure"]["tensioner_note"]
    assert [w["name"] for w in spec["structure"]["pipe_tensioners"]] == [
        "Pipe Tensioner1", "Pipe Tensioner2"]
    assert pipelay_cases.slay_tensioner(E03)["tensioner"]["tension_value"] == 150.0


def test_loader_refuses_a_total_that_leaves_out_a_winch(tmp_path):
    directory = _copy(tmp_path)
    index = _index(E02)
    _edit(directory, lambda d: d["records"][index]["pipe_tensioners"].pop())
    with pytest.raises(CatalogueValidationError, match="sum of the pipe tensioners"):
        pipelay_cases.load_pipelay_installation(directory)


# Point 2: derived values in every case.

def test_density_axis_recomputes_the_displaced_mass():
    cases = pipelay_cases.expand_matrix(
        E01, {"environment.seawater_density_kg_per_m3": [1000, np.int64(1100)]}, DIRECTORY)
    displaced = [c["line_types"][0]["displaced_mass_kg_per_m"] for c in cases]
    assert displaced == pytest.approx([49.0874, 53.9961], rel=2e-6)
    assert displaced[0] == pytest.approx(1000 * math.pi / 4 * 0.25**2, rel=1e-12)
    assert [c["structure"]["line_length_m"] for c in cases] == [595.0, 595.0]


def test_outer_diameter_axis_recomputes_the_steel_section():
    (case,) = pipelay_cases.expand_matrix(
        E01, {"line_types.0.outer_diameter_m": [0.3]}, DIRECTORY)
    pipe = case["line_types"][0]
    assert pipe["outer_diameter_m"] == 0.3
    assert pipe["steel_mass_kg_per_m"] == pytest.approx(256.4796, rel=1e-6)
    assert pipe["wall_thickness_m"] == pytest.approx(0.04, rel=1e-12)
    assert pipe["displaced_mass_kg_per_m"] == pytest.approx(
        1025 * math.pi / 4 * 0.09, rel=1e-12)  # 72.4530 kg/m
    validate_case_spec(case)


def test_whole_environment_axis_with_a_new_depth_drops_the_cited_length():
    base = pipelay_cases.base_case_spec(E01, DIRECTORY)
    environment = {**base["environment"], "water_depth_m": 200.0}
    (case,) = pipelay_cases.expand_matrix(E01, {"environment": [environment]}, DIRECTORY)
    assert case["environment"]["water_depth_m"] == 200.0
    assert case["structure"]["line_length_m"] is None
    assert case["structure"]["line_length_note"].startswith("not established")


@pytest.mark.parametrize("path", [
    "line_types.0.steel_mass_kg_per_m", "line_types.0.displaced_mass_kg_per_m",
    "line_types.0.wall_thickness_m", "line_types.0.bending_stiffness_n_m2",
    "line_types.0.axial_stiffness_n", "line_types.0", "line_types",
])
def test_axis_on_a_derived_value_is_refused(path):
    base = pipelay_cases.base_case_spec(E01, DIRECTORY)
    node = base
    for part in path.split("."):
        node = node[int(part)] if isinstance(node, list) else node[part]
    with pytest.raises(ValueError, match="derived"):
        pipelay_cases.expand_matrix(E01, {path: [node]}, DIRECTORY)


def test_environment_axis_without_a_density_column_is_refused():
    base = pipelay_cases.base_case_spec(E01, DIRECTORY)
    environment = {k: v for k, v in base["environment"].items()
                   if k != "seawater_density_kg_per_m3"}
    with pytest.raises(ValueError, match="seawater_density_kg_per_m3"):
        pipelay_cases.expand_matrix(E01, {"environment": [environment]}, DIRECTORY)


# Point 3: axis values held to the row schema.

@pytest.mark.parametrize("path", [
    "environment.water_depth_m", "environment.seawater_density_kg_per_m3",
    "environment.wave.hs_m", "environment.wave.tz_s",
    "line_types.0.outer_diameter_m", "line_types.0.youngs_modulus_pa",
])
@pytest.mark.parametrize("value", [-5.0, 0.0, np.int64(0), np.int32(-5)], ids=repr)
def test_axis_value_not_above_zero_is_refused(path, value):
    with pytest.raises(ValueError, match="positive"):
        pipelay_cases.expand_matrix(E01, {path: [value]}, DIRECTORY)


def test_whole_wave_axis_is_held_to_the_same_bounds():
    base = pipelay_cases.base_case_spec(E01, DIRECTORY)
    wave = {**base["environment"]["wave"], "tz_s": -4.0}
    with pytest.raises(ValueError, match="tz_s"):
        pipelay_cases.expand_matrix(E01, {"environment.wave": [wave]}, DIRECTORY)


def test_numpy_integer_depth_is_accepted():
    (case,) = pipelay_cases.expand_matrix(
        E01, {"environment.water_depth_m": [np.int64(150)]}, DIRECTORY)
    assert case["environment"]["water_depth_m"] == 150
    assert case["structure"]["line_length_m"] is None


def test_inner_diameter_axis_at_the_outer_diameter_is_refused():
    with pytest.raises(ValueError, match="inner_diameter_m"):
        pipelay_cases.expand_matrix(E01, {"line_types.0.inner_diameter_m": [0.25]}, DIRECTORY)


# Point 4: directional spreading of the source sea.

@pytest.mark.parametrize("row_id", sorted(FOLDERS))
def test_every_sea_field_of_the_source_wave_train_is_recorded(rows, row_id):
    path = EXAMPLES / FOLDERS[row_id] / "includes" / "03_environment.yml"
    (train,) = yaml.safe_load(path.read_text(encoding="utf-8"))["Environment"]["WaveTrains"]
    unknown = set(train) - set(WAVE_FIELDS) - WAVE_NUMERICS
    assert not unknown, f"{row_id}: wave-train fields neither recorded nor listed: {unknown}"
    wave = rows[row_id]["source_environment"]["wave"]
    assert set(wave) == set(WAVE_FIELDS.values())
    for source_key, row_key in WAVE_FIELDS.items():
        assert wave[row_key] == train.get(source_key), (row_id, row_key)


def test_e03_sea_is_short_crested_in_the_spec(rows):
    wave = rows[E03]["source_environment"]["wave"]
    assert (wave["spectral_directions"], wave["spreading_exponent"]) == (5, 24.0)
    spec = pipelay_cases.base_case_spec(E03, DIRECTORY)
    assert spec["environment"]["wave"]["spectral_directions"] == 5
    assert spec["environment"]["wave"]["spreading_exponent"] == 24.0
    assert spec["environment"]["wave"]["jonswap_parameters"] == "Automatic"
    # One direction: no spreading exponent applies, so the spec leaves it out
    # (a None would also be refused by full_factorial in a whole-wave axis).
    e01 = pipelay_cases.base_case_spec(E01, DIRECTORY)["environment"]["wave"]
    assert e01["spectral_directions"] == 1
    assert "spreading_exponent" not in e01


def test_loader_refuses_a_spread_sea_without_its_exponent(tmp_path):
    directory = _copy(tmp_path)
    index = _index(E03)
    _edit(directory, lambda d: d["records"][index]["source_environment"]["wave"].update(
        spreading_exponent=None))
    with pytest.raises(CatalogueValidationError, match="spreading exponent"):
        pipelay_cases.load_pipelay_installation(directory)


# Point 5: coating and the input domain of line_type.

def test_line_type_refuses_a_coating(rows):
    row = {**rows[E01], "pipe": {**rows[E01]["pipe"], "coating_thickness_m": 0.05}}
    with pytest.raises(ValueError, match="coating"):
        pipelay_cases.line_type(row)


def test_loader_refuses_a_coating(tmp_path):
    directory = _copy(tmp_path)
    _edit(directory, lambda d: d["records"][0]["pipe"].update(coating_thickness_m=0.05))
    with pytest.raises(CatalogueValidationError, match="coating"):
        pipelay_cases.load_pipelay_installation(directory)


PIPE_INPUTS = ["outer_diameter_m", "inner_diameter_m", "steel_density_kg_m3",
               "youngs_modulus_pa", "poisson_ratio", "coating_thickness_m"]


@pytest.mark.parametrize("field", PIPE_INPUTS + ["seawater_density_kg_m3"])
@pytest.mark.parametrize("value", REFUSED, ids=repr)
def test_line_type_refuses_non_finite_boolean_and_non_real(rows, field, value):
    row = {**rows[E01], "pipe": dict(rows[E01]["pipe"])}
    target = row if field == "seawater_density_kg_m3" else row["pipe"]
    target[field] = value
    with pytest.raises((TypeError, ValueError), match=field):
        pipelay_cases.line_type(row)


@pytest.mark.parametrize("field", PIPE_INPUTS + ["seawater_density_kg_m3"])
def test_line_type_refuses_a_missing_column(rows, field):
    row = {**rows[E01], "pipe": dict(rows[E01]["pipe"])}
    del (row if field == "seawater_density_kg_m3" else row["pipe"])[field]
    with pytest.raises(ValueError, match=field):
        pipelay_cases.line_type(row)


@pytest.mark.parametrize("field, value", [
    ("outer_diameter_m", 0.0), ("inner_diameter_m", 0.0), ("inner_diameter_m", 0.25),
    ("steel_density_kg_m3", -7850.0), ("youngs_modulus_pa", 0.0), ("poisson_ratio", 0.5),
    ("poisson_ratio", 0.0), ("coating_thickness_m", -0.01), ("seawater_density_kg_m3", 0.0),
])
def test_line_type_refuses_values_outside_the_row_schema(rows, field, value):
    row = {**rows[E01], "pipe": dict(rows[E01]["pipe"])}
    (row if field == "seawater_density_kg_m3" else row["pipe"])[field] = value
    with pytest.raises(ValueError, match=field):
        pipelay_cases.line_type(row)


def test_line_type_accepts_numpy_integer_inputs(rows):
    row = {**rows[E01], "seawater_density_kg_m3": np.int64(1025),
           "pipe": {**rows[E01]["pipe"], "steel_density_kg_m3": np.int32(7850),
                    "youngs_modulus_pa": np.int64(212_000_000_000)}}
    pipe = pipelay_cases.line_type(row)
    assert pipe["steel_mass_kg_per_m"] == pytest.approx(86.9318, rel=1e-6)
    assert pipe["displaced_mass_kg_per_m"] == pytest.approx(50.3146, rel=1e-6)
    assert type(pipe["steel_mass_kg_per_m"]) is float


# Round 2, point 1: overlapping axes would overwrite a shared value.

def test_matrix_refuses_overlapping_tensioner_axes():
    winches = pipelay_cases.base_case_spec(E02, DIRECTORY)["structure"]["pipe_tensioners"]
    axes = {"structure.pipe_tensioners": [winches],
            "structure.pipe_tensioners.0.set_tension_n": [240_000, 120_000]}
    with pytest.raises(ValueError, match="overlap"):
        pipelay_cases.expand_matrix(E02, axes, DIRECTORY)


def test_matrix_refuses_overlapping_wave_axes():
    wave = pipelay_cases.base_case_spec(E01, DIRECTORY)["environment"]["wave"]
    with pytest.raises(ValueError, match="overlap"):
        pipelay_cases.expand_matrix(
            E01, {"environment.wave": [wave], "environment.wave.hs_m": [1.0, 2.0]}, DIRECTORY)


def test_matrix_first_winch_setpoint_alone_still_sums():
    # 120 + 240 = 360 kN; 240 + 240 = 480 kN; 300 + 240 = 540 kN.
    cases = pipelay_cases.expand_matrix(
        E02, {"structure.pipe_tensioners.0.set_tension_n": [np.int32(120_000), 240_000,
                                                             300_000]}, DIRECTORY)
    assert [c["structure"]["tensioner_set_tension_n"] for c in cases] == [
        360_000.0, 480_000.0, 540_000.0]


# Round 2, point 2: each winch connects to the pipe, once, within its length.

def _e02_winches():
    return pipelay_cases.base_case_spec(E02, DIRECTORY)["structure"]["pipe_tensioners"]


@pytest.mark.parametrize("arcs, message", [
    ([630.0], "beyond the pipe length"),   # E02 pipe is 620 m long
    ([], "at least one pipe connection"),
    ([[10.0]], "at least one pipe connection"),
    ([10.0, float("nan")], "finite"),
    ([10.0, -1.0], "non-negative"),
])
def test_matrix_refuses_bad_connection_arcs(arcs, message):
    if any(isinstance(a, float) and math.isnan(a) for a in arcs):
        winches = _e02_winches()
        winches[0]["pipe_arc_lengths_m"] = arcs
        with pytest.raises((ValueError, TypeError)):
            pipelay_cases.expand_matrix(E02, {"structure.pipe_tensioners": [winches]},
                                        DIRECTORY)
        return
    with pytest.raises(ValueError, match=message):
        pipelay_cases.expand_matrix(
            E02, {"structure.pipe_tensioners.0.pipe_arc_lengths_m": [arcs]}, DIRECTORY)


def test_matrix_accepts_connections_at_both_pipe_ends():
    cases = pipelay_cases.expand_matrix(
        E02, {"structure.pipe_tensioners.0.pipe_arc_lengths_m": [[0, np.int32(10), 620]]},
        DIRECTORY)
    assert cases[0]["structure"]["tensioner_set_tension_n"] == 480_000.0


def test_matrix_refuses_a_repeated_winch():
    winches = _e02_winches()
    with pytest.raises(ValueError, match="unique"):
        pipelay_cases.expand_matrix(
            E02, {"structure.pipe_tensioners": [[winches[0], winches[0]]]}, DIRECTORY)


def test_matrix_refuses_a_connection_beyond_a_varied_line_length():
    with pytest.raises(ValueError, match="beyond the pipe length"):
        pipelay_cases.expand_matrix(E02, {"structure.line_length_m": [25.0]}, DIRECTORY)


@pytest.mark.parametrize("value", [None, True, "620", float("nan")], ids=repr)
def test_tension_fields_refuses_a_bad_pipe_length(value):
    with pytest.raises((TypeError, ValueError), match="line_length_m"):
        pipelay_cases._tension_fields(_e02_winches(), value)


def test_tension_fields_refuses_a_winch_missing_its_arcs():
    winches = _e02_winches()
    del winches[1]["pipe_arc_lengths_m"]
    with pytest.raises(KeyError):
        pipelay_cases._tension_fields(winches, 620.0)


def test_loader_refuses_a_connection_beyond_the_pipe(tmp_path):
    directory = _copy(tmp_path)
    index = _index(E02)
    _edit(directory, lambda d: d["records"][index]["pipe_tensioners"][1].update(
        pipe_arc_lengths_m=[630.0]))
    with pytest.raises(CatalogueValidationError, match="beyond the pipe length"):
        pipelay_cases.load_pipelay_installation(directory)


def test_loader_refuses_an_empty_connection_list(tmp_path):
    directory = _copy(tmp_path)
    index = _index(E02)
    _edit(directory, lambda d: d["records"][index]["pipe_tensioners"][1].update(
        pipe_arc_lengths_m=[]))
    with pytest.raises(CatalogueValidationError, match="pipe_arc_lengths_m"):
        pipelay_cases.load_pipelay_installation(directory)


def test_tensioner_docstring_calls_one_winch_an_approximation():
    doc = pipelay_cases.slay_tensioner.__doc__
    assert "approximation" in doc and "very similar results" in doc
    assert "gives the same tension" not in doc


# Round 2 of the second reader, point 2: a whole-wave axis is held to the
# spreading rule even when it leaves out ``spectral_directions``.
_E03 = "e03-detailed-hinged-stinger"


def _e03_wave(**changes):
    wave = dict(pipelay_cases.base_case_spec(_E03, DIRECTORY)["environment"]["wave"])
    for key, value in changes.items():
        if value is _DROP:
            wave.pop(key)
        else:
            wave[key] = value
    return wave


_DROP = object()


@pytest.mark.parametrize("wave", [
    {"type": "JONSWAP", "hs_m": 1, "tz_s": 8, "direction_deg": 0, "spreading_exponent": -3},
    {"type": "JONSWAP", "hs_m": 1, "tz_s": 8, "direction_deg": 0, "spreading_exponent": 24.0},
], ids=["negative", "positive"])
def test_matrix_refuses_an_exponent_without_spectral_directions(wave):
    with pytest.raises(ValueError, match="spreading_exponent"):
        pipelay_cases.expand_matrix(_E03, {"environment.wave": [wave]}, DIRECTORY)


def test_matrix_refuses_the_e03_wave_without_its_direction_count():
    wave = _e03_wave(spectral_directions=_DROP)
    with pytest.raises(ValueError, match="spreading_exponent"):
        pipelay_cases.expand_matrix(_E03, {"environment.wave": [wave]}, DIRECTORY)


def test_matrix_refuses_a_wave_without_its_type():
    with pytest.raises(ValueError, match="no field 'type'"):
        pipelay_cases.expand_matrix(
            _E03, {"environment.wave": [_e03_wave(type=_DROP)]}, DIRECTORY)


@pytest.mark.parametrize("field", ["type", "jonswap_parameters"])
@pytest.mark.parametrize("value", ["", "  ", None, 1, np.int32(1), math.nan, True])
def test_matrix_refuses_malformed_wave_text(field, value):
    with pytest.raises((TypeError, ValueError), match=field):
        pipelay_cases.expand_matrix(
            _E03, {"environment.wave": [_e03_wave(**{field: value})]}, DIRECTORY)


def test_long_crested_four_key_wave_stays_valid():
    """A wave without a direction count is long-crested: one direction, no exponent."""
    wave = {"type": "JONSWAP", "hs_m": np.int32(1), "tz_s": 8, "direction_deg": 0}
    [case] = pipelay_cases.expand_matrix(_E03, {"environment.wave": [wave]}, DIRECTORY)
    assert case["environment"]["wave"] == wave


def test_wave_without_jonswap_parameters_is_accepted():
    """The JONSWAP parameters are optional: absent, the solver writer sets them."""
    wave = _e03_wave(jonswap_parameters=_DROP)
    [case] = pipelay_cases.expand_matrix(_E03, {"environment.wave": [wave]}, DIRECTORY)
    assert "jonswap_parameters" not in case["environment"]["wave"]
    assert case["environment"]["wave"]["spectral_directions"] == 5


def test_readme_table_gives_each_row_total_in_kn(rows):
    """Round 2, point 1: the README's Table 1 tension column equals data.json."""
    table = {}
    for line in (DIRECTORY / "README.md").read_text(encoding="utf-8").splitlines():
        cells = [c.strip() for c in line.strip().strip("|").split("|")]
        if len(cells) == 8 and cells[0].startswith("`e0"):
            table[cells[0].strip("`")] = cells[6]
    by_id = rows
    assert set(table) == set(by_id)
    for row_id, cell in table.items():
        total = by_id[row_id]["tensioner_set_tension_n"]
        expected = "not established" if total is None else f"{total / 1000.0:g}"
        assert cell == expected, row_id


def test_e02_tensioner_notes_speak_of_the_sum():
    notes = pipelay_cases.slay_tensioner("e02-hinged-stinger-piggyback", DIRECTORY)["notes"]
    assert not any("the source winch set tension in its" in note for note in notes)
    assert any("sum of the source winch set tensions" in note for note in notes)
