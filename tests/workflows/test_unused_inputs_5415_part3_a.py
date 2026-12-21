"""Workflow inputs without effect, third part, group A (#5415, job PRO-107).

The open rows of docs/audits/unused-inputs-2026-12-20.csv for pipe-capacity,
viv-analysis, span-rectification, scour-assessment and fatigue-analysis are
inputs the method does not read. Each is named beside the result under
``inputs_not_used`` with the reason. Every test below fails on main 0c3b4e26:
there no ``inputs_not_used`` is returned and the helper modules do not exist.

viv_analysis.py and span_rectification.py are atlas source basis files
(parametric/refresh.py SOURCE_FILES) and cfg_workflows.py is pinned by the scour
implementation-map family, so their lists come from helper modules that the
engine arm attaches after the router.
"""

from __future__ import annotations

import copy
from pathlib import Path

import pytest
import yaml

from digitalmodel.engine import engine

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "examples/workflows"


def _example(name: str) -> dict:
    return yaml.safe_load((EXAMPLES / name / "input.yml").read_text(encoding="utf-8"))


def _run(cfg: dict, tmp_path: Path) -> dict:
    return engine(cfg=copy.deepcopy(cfg), embed=True, root_folder=str(tmp_path),
                  log_to_file=False)


def _named(result: dict, path: tuple) -> set[str]:
    for key in path:
        result = result[key]
    assert all(entry["reason"] for entry in result)
    return {entry["input"] for entry in result}


PIPE_CAPACITY = {
    "General.Water Depth",
    "General.Design_Life",
    "Fatigue.serviceLife",
    "Manufacturing.Weld_Factor",
    "Outer_Pipe.Material.WeldFactor",
    "Design[0].Temperature",
    "Design[0].Material.temperature_derating",
    "Design[0].BendingMoment",
    "Design[0].AxialForce",
    "Design[0].Torsion",
    "Design[0].Water_Depth",
    "DesignFactors.API STD 2RD-2013 Section 5.external_pressure",
    "DesignFactors.API STD 2RD-2013 Section 5.internal_pressure.k.API 5CT",
    "DesignFactors.API STD 2RD-2013 Section 5.internal_pressure.k.ASME",
}
FATIGUE = {"inputs.SN[0].thickness", "inputs.SN[1].thickness", "inputs.SN[2].thickness"}
VIV = {
    "inputs.seawater_density",
    "pipeline.length",
    "pipeline.crossection[0].WeldFactor",
    "pipeline.crossection[0].Manufacturing",
    "pipeline.crossection[0].external_fluid.pressure.reference_depth",
    "modes.eigen_values.clamped",
}
SPAN = {
    "span_rectification.pipe_span.span_length_m",
    "span_rectification.pipe_span.sag_m",
    "span_rectification.pipe_span.structural_damping",
    "span_rectification.pipe_span.hydrodynamic_damping",
    "span_rectification.pipe_span.gamma_k",
    "span_rectification.submerged_weight_N_m",
}
SCOUR = {"scour.pipeline.burial_ratio"}


def _viv_helper(result):
    from digitalmodel.subsea.viv_analysis.input_keys import tubular_inputs_not_used

    return tubular_inputs_not_used(result)


def _span_helper(result):
    from digitalmodel.subsea.pipeline.span_rectification_inputs import (
        span_rectification_inputs_not_used,
    )

    return span_rectification_inputs_not_used(result["span_rectification"])


def _scour_helper(result):
    from digitalmodel.geotechnical.scour_inputs import scour_inputs_not_used

    return scour_inputs_not_used(result["scour"])


@pytest.mark.parametrize("name, path, expected", [
    ("pipe-capacity", ("pipe_capacity", "inputs_not_used"), PIPE_CAPACITY),
    ("fatigue-analysis", ("fatigue_analysis", "inputs_not_used"), FATIGUE),
], ids=["pipe-capacity", "fatigue-analysis"])
def test_inputs_without_effect_are_named_beside_the_result(name, path, expected, tmp_path):
    assert _named(_run(_example(name), tmp_path), path) == expected


@pytest.mark.parametrize("name, helper, expected", [
    ("viv-analysis", _viv_helper, VIV),
    ("span-rectification", _span_helper, SPAN),
    ("scour-assessment", _scour_helper, SCOUR),
], ids=["viv-analysis", "span-rectification", "scour-assessment"])
def test_helper_names_inputs_the_result_does_not_use(name, helper, expected, tmp_path):
    entries = helper(_run(_example(name), tmp_path))
    assert all(entry["reason"] for entry in entries)
    assert {entry["input"] for entry in entries} == expected


@pytest.mark.parametrize("name, path, expected", [
    ("viv-analysis", ("viv", "inputs_not_used"), VIV),
    ("span-rectification", ("span_rectification", "inputs_not_used"), SPAN),
    ("scour-assessment", ("scour", "inputs_not_used"), SCOUR),
], ids=["viv-analysis", "span-rectification", "scour-assessment"])
def test_engine_names_helper_inputs_beside_the_result(name, path, expected, tmp_path):
    assert _named(_run(_example(name), tmp_path), path) == expected


def test_pipe_capacity_used_inputs_are_not_named(tmp_path):
    """Used inputs stay off the list: fluid densities and coupling enter Design[0].mass."""
    result = _run(_example("pipe-capacity"), tmp_path)
    named = _named(result, ("pipe_capacity", "inputs_not_used"))
    assert not any("Fluid" in item or "Coupling" in item for item in named)
    assert "DesignFactors.API STD 2RD-2013 Section 5.internal_pressure" not in named
    assert result["Design"][0]["mass"]["Coupling"] > 0.0


def test_viv_clamped_eigen_values_are_used_when_clamped_modes_run(tmp_path):
    cfg = _example("viv-analysis")
    cfg["modes"]["analysis"]["clamped_clamped"] = True
    named = {entry["input"] for entry in _viv_helper(_run(cfg, tmp_path))}
    assert "modes.eigen_values.clamped" not in named
    assert "pipeline.length" in named


def test_span_length_is_used_without_an_actual_span(tmp_path):
    cfg = _example("span-rectification")
    del cfg["span_rectification"]["actual_span_length_m"]
    result = _run(cfg, tmp_path)
    named = {entry["input"] for entry in _span_helper(result)}
    assert "span_rectification.pipe_span.span_length_m" not in named
    assert "span_rectification.pipe_span.sag_m" in named
    assert result["span_rectification"]["result"]["actual_span_m"] == (
        cfg["span_rectification"]["pipe_span"]["span_length_m"])
