# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Tests for FEASpec and FEASpecRunner (APDL text only)."""

from __future__ import annotations

import ast
import copy
import warnings
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.ansys import fea_spec
from digitalmodel.ansys.bolt_analysis import BoltAnalysisGenerator
from digitalmodel.ansys.fea_spec import FEASpec, FEASpecRunner
from digitalmodel.ansys.pressure_vessel import PressureVesselGenerator

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "examples" / "ansys" / "fea-spec"
NAMES = ["pressure_vessel", "flange", "nozzle"]


def load(name: str) -> dict:
    with open(EXAMPLES / f"{name}.yml", encoding="utf-8") as f:
        return yaml.safe_load(f)


def spec_of(name: str) -> FEASpec:
    return FEASpec.from_yaml(EXAMPLES / f"{name}.yml")


@pytest.mark.parametrize("name", NAMES)
def test_example_specs_validate(name):
    with warnings.catch_warnings():
        warnings.simplefilter("error", UserWarning)
        assert spec_of(name).load_cases


@pytest.mark.parametrize("name", NAMES)
def test_yaml_roundtrip_is_lossless(name, tmp_path):
    first = spec_of(name)
    again = FEASpec.from_yaml(first.to_yaml(tmp_path / "out.yml"))
    assert again.model_dump() == first.model_dump()


def test_unknown_top_level_key_rejected():
    data = load("flange")
    data["bogus"] = 1
    with pytest.raises(ValidationError):
        FEASpec.model_validate(data)


def test_unknown_nested_key_rejected():
    data = load("flange")
    data["materials"][0]["bogus"] = 1
    with pytest.raises(ValidationError):
        FEASpec.model_validate(data)


def test_duplicate_material_ids_rejected():
    data = load("flange")
    data["materials"].append(copy.deepcopy(data["materials"][0]))
    with pytest.raises(ValidationError, match="duplicate material id"):
        FEASpec.model_validate(data)


def test_flange_material_id_must_exist():
    data = load("flange")
    data["geometry"]["flange"]["material_id"] = 9
    with pytest.raises(ValidationError, match="material_id 9"):
        FEASpec.model_validate(data)


def test_duplicate_load_case_names_rejected():
    data = load("nozzle")
    data["load_cases"][1]["name"] = "pressure"
    with pytest.raises(ValidationError, match="duplicate load case name"):
        FEASpec.model_validate(data)


def test_combination_unknown_case_rejected():
    data = load("nozzle")
    data["combinations"][0]["factors"]["missing"] = 1.0
    with pytest.raises(ValidationError, match="unknown load case 'missing'"):
        FEASpec.model_validate(data)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True])
def test_combination_bad_factor_rejected(bad):
    data = load("nozzle")
    data["combinations"][0]["factors"]["pressure"] = bad
    with pytest.raises(ValidationError):
        FEASpec.model_validate(data)


def test_non_finite_material_value_rejected():
    data = load("flange")
    data["materials"][0]["elastic_modulus_mpa"] = float("nan")
    with pytest.raises(ValidationError, match="NaN or infinity"):
        FEASpec.model_validate(data)


def test_units_other_than_mpa_rejected():
    data = load("flange")
    data["units"] = "SI"
    with pytest.raises(ValidationError):
        FEASpec.model_validate(data)


@pytest.mark.parametrize("bad", ["../x", "a/b"])
def test_output_basename_with_path_separator_rejected(bad):
    data = load("flange")
    data["output"]["basename"] = bad
    with pytest.raises(ValidationError, match="basename"):
        FEASpec.model_validate(data)


def test_line_break_in_text_rejected():
    data = load("flange")
    data["materials"][0]["name"] = "x\nSOLVE"
    with pytest.raises(ValidationError, match="line breaks"):
        FEASpec.model_validate(data)


@pytest.mark.parametrize("bad", ["N1 $ /CLEAR", "N1\r/CLEAR"])
def test_command_separator_in_text_rejected(bad):
    data = load("nozzle")
    data["geometry"]["vessel"]["nozzle_locations"][0]["nozzle_id"] = bad
    with pytest.raises(ValidationError):
        FEASpec.model_validate(data)


def test_command_separator_in_dict_key_rejected():
    data = load("nozzle")
    data["combinations"][0]["factors"]["a $ b"] = 1.0
    with pytest.raises(ValidationError, match="separator"):
        FEASpec.model_validate(data)


def test_nozzle_load_for_unknown_nozzle_rejected():
    data = load("nozzle")
    data["load_cases"][1]["nozzle_loads"][0]["nozzle_id"] = "N9"
    with pytest.raises(ValidationError, match="unknown nozzle"):
        FEASpec.model_validate(data)


def test_mesh_coarser_than_thickness_warns():
    data = load("flange")
    data["mesh"]["element_size_mm"] = 60.0  # thickness is 55.6 mm
    with pytest.warns(UserWarning, match="thickness"):
        FEASpec.model_validate(data)


def test_reasonable_mesh_emits_no_warning():
    with warnings.catch_warnings():
        warnings.simplefilter("error", UserWarning)
        FEASpec.model_validate(load("flange"))


def test_runner_emits_materials_and_element_types():
    deck = FEASpecRunner(spec_of("flange")).generate("bolt_up")
    assert "MP,EX,1,200000.0" in deck
    assert "ET,1,SOLID187" in deck


def test_runner_pressure_vessel_deck_contains_geometry_and_pressure():
    spec = spec_of("pressure_vessel")
    deck = FEASpecRunner(spec).generate("pressure")
    body = PressureVesselGenerator().generate_vessel_geometry(spec.geometry.vessel)
    assert body.split("\n", 1)[1] in deck  # all but the first /PREP7
    assert "SFA,1,1,PRES,10.0" in deck
    assert "SOLVE" in deck


def test_runner_flange_deck_contains_flange_geometry():
    spec = spec_of("flange")
    deck = FEASpecRunner(spec).generate("bolt_up")
    body = BoltAnalysisGenerator().generate_flange_model(spec.geometry.flange)
    assert body.split("\n", 1)[1] in deck  # all but the first /PREP7


def test_runner_nozzle_case_emits_nozzle_loads_and_scl():
    deck = FEASpecRunner(spec_of("nozzle")).generate("nozzle_load")
    assert "CMSEL,S,NOZZLE_N1_PILOT" in deck
    assert "F,ALL,FX,5000.0" in deck
    assert "PRSECT" in deck


def test_runner_block_order():
    deck = FEASpecRunner(spec_of("nozzle")).generate("nozzle_load")
    order = ["\n/PREP7", "\nMP,EX", "\nET,1,", "\nCYL4", "\nVMESH", "\nF,ALL,FX", "\n/SOLU",
             "\nSOLVE", "\n/POST1", "\nPRSECT"]
    pos = [deck.index(tok) for tok in order]
    assert pos == sorted(pos)
    assert deck.count("\n/PREP7") == 1  # duplicate from geometry block removed


def test_runner_nozzle_pilot_component_is_flagged():
    deck = FEASpecRunner(spec_of("nozzle")).generate("nozzle_load")
    assert "does not create the component(s) NOZZLE_N1_PILOT" in deck
    pressure = FEASpecRunner(spec_of("nozzle")).generate("pressure")
    assert "PILOT" not in pressure


def test_runner_combinations_only_as_comment():
    deck = FEASpecRunner(spec_of("nozzle")).generate("pressure")
    assert "! pressure_plus_nozzle: 1.0 x pressure + 1.0 x nozzle_load" in deck
    assert "LCDEF" not in deck and "LCOPER" not in deck


def test_runner_unknown_case_rejected():
    with pytest.raises(ValueError, match="unknown load case"):
        FEASpecRunner(spec_of("flange")).generate("nope")


def test_runner_one_deck_per_load_case_and_write(tmp_path):
    runner = FEASpecRunner(spec_of("nozzle"))
    paths = runner.write(tmp_path / "out")
    assert [p.name for p in paths] == [
        "nozzle_example_pressure.inp",
        "nozzle_example_nozzle_load.inp",
    ]
    for path in paths:
        case = path.stem.removeprefix("nozzle_example_")
        assert path.read_text(encoding="utf-8") == runner.generate(case)


def test_runner_deck_is_deterministic():
    runner = FEASpecRunner(spec_of("nozzle"))
    assert runner.generate("pressure") == runner.generate("pressure")


def test_fea_spec_imports_only_text_generators():
    tree = ast.parse(Path(fea_spec.__file__).read_text(encoding="utf-8"))
    imported = set()
    for node in ast.walk(tree):
        if isinstance(node, ast.ImportFrom) and node.module:
            imported.add(node.module)
        elif isinstance(node, ast.Import):
            imported |= {a.name for a in node.names}
    own = {m for m in imported if m.startswith("digitalmodel")}
    assert own == {
        "digitalmodel.ansys.apdl_generator",
        "digitalmodel.ansys.bolt_analysis",
        "digitalmodel.ansys.pressure_vessel",
        "digitalmodel.ansys.weld_assessment",
    }


def test_flange_is_meshed_with_its_own_material():
    data = load("flange")
    data["materials"].insert(0, {"mat_id": 7, "name": "Bolt_example"})
    deck = FEASpecRunner(FEASpec.model_validate(data)).generate("bolt_up")
    before_mesh = deck[:deck.index("\nVMESH")].splitlines()
    assert [line for line in before_mesh if line.startswith("MAT,")][-1] == "MAT,1"
