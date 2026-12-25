"""Curated solver-neutral case spec examples in data/case_spec_examples (#7287).

Each example is a case spec whose numeric values are either cited (dotted
path to a source and locator in sources.yml) or listed as example inputs.

Spot values, checked against MoorPy 1.3.0 ``library/MoorProps_default.yaml``
``lineProps.chain`` (BSD-3-Clause) at d = 0.076 m:
mass = 20.0e3 d^2 = 115.52 kg/m; volume-equivalent diameter = 1.80 d = 0.1368 m;
EA = 85.6e9 d^2 - 3.93e7 d^3 = 494408348.2432 N; Cd 1.333, Ca 1.0, Cd_ax 0.639,
Ca_ax 0.5. These are generic library curves, not a supplier's catalogue values.
"""

from __future__ import annotations

import copy
import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.parametrics.case_spec import full_factorial
from digitalmodel.parametrics.case_spec_examples import (
    DATA_DIR,
    CaseSpecExampleError,
    example_case,
    load_case_spec_examples,
)
from digitalmodel.parametrics.case_spec_moordyn import to_moordyn_input

D = 0.076  # m, nominal chain diameter


def test_chain_values_match_the_cited_moorpy_coefficients():
    seg = example_case("moordyn_chain76_single_line")["structure"]["lines"][0]["segments"][0]
    assert seg["mass_per_length_kg_m"] == pytest.approx(20.0e3 * D**2, rel=1e-12)
    assert seg["hydrodynamic_diameter_m"] == pytest.approx(1.80 * D, rel=1e-12)
    assert seg["axial_stiffness_kn"] * 1e3 == pytest.approx(85.6e9 * D**2 - 3.93e7 * D**3,
                                                           rel=1e-12)
    assert (seg["drag_coefficient"], seg["added_mass_coefficient"],
            seg["axial_drag_coefficient"], seg["axial_added_mass_coefficient"]) == (
        1.333, 1.0, 0.639, 0.5)


def test_every_example_loads_and_names_its_sources():
    examples = load_case_spec_examples()
    assert list(examples) == ["moordyn_chain76_single_line", "orcaflex_scr_a05_semisub_bare_pipe"]
    ex = examples["moordyn_chain76_single_line"]
    src = ex.value_sources["structure.lines.0.segments.0.mass_per_length_kg_m"]
    assert src["source_id"] == "M01"
    assert src["source"]["licence"] == "BSD-3-Clause"
    assert "environment.water_depth_m" in ex.example_inputs


def test_example_case_is_a_copy():
    a = example_case("moordyn_chain76_single_line")
    a["environment"]["water_depth_m"] = 1.0
    assert example_case("moordyn_chain76_single_line")["environment"]["water_depth_m"] == 150.0


def test_unknown_example_is_refused():
    with pytest.raises(CaseSpecExampleError, match="unknown example"):
        example_case("no_such_example")


def test_worked_matrix_writes_every_case_for_moordyn():
    base = example_case("moordyn_chain76_single_line")
    cases = full_factorial(base, {
        "structure.lines.0.fairlead.position_m.0": [740.0, 760.0, 780.0],
        "structure.lines.0.segments.0.number_of_segments": [40, 80],
    })
    assert len(cases) == 6
    assert len({c["case_id"] for c in cases}) == 6
    for case in cases:
        text = to_moordyn_input(case)
        assert "115.52" in text


def _copy_dataset(tmp_path: Path) -> Path:
    target = tmp_path / "case_spec_examples"
    shutil.copytree(DATA_DIR, target)
    return target


def _edit(directory: Path, change) -> None:
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    change(data["examples"][0])
    path.write_text(json.dumps(data), encoding="utf-8")


@pytest.mark.parametrize("change, message", [
    (lambda ex: ex["example_inputs"].remove("environment.water_depth_m"),
     "environment.water_depth_m has no source"),
    (lambda ex: ex["example_inputs"].append("structure.lines.0.segments.0.drag_coefficient"),
     "both cited and an example input"),
    (lambda ex: ex["value_sources"].update(
        {"environment.no_such_key": {"source_id": "M01", "locator": "x"}}),
     "not a numeric value"),
    (lambda ex: ex["value_sources"]["environment.water_density_kg_m3"].update(
        {"source_id": "M99"}), "M99 is not in sources.yml"),
    (lambda ex: ex["case"]["soil"].update({"seabed_friction": 0.1}),
     "seabed_friction"),
    (lambda ex: ex.update({"extra": 1}), "validation failed"),
])
def test_broken_examples_are_refused(tmp_path, change, message):
    directory = _copy_dataset(tmp_path)
    _edit(directory, change)
    with pytest.raises(CaseSpecExampleError, match=message):
        load_case_spec_examples(directory)


def test_duplicate_example_id_is_refused(tmp_path):
    directory = _copy_dataset(tmp_path)
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["examples"].append(copy.deepcopy(data["examples"][0]))
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CaseSpecExampleError, match="duplicate example id"):
        load_case_spec_examples(directory)
