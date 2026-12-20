"""Workflow inputs without effect, second part (#5415, job PRO-99).

Each of the 13 open pass/fail workflows of docs/audits/unused-inputs-2026-12-20.csv
now refuses a misspelled key in its block, naming it, and lists beside its result
the supplied inputs that its method does not read. Every test below fails on main
c22bac1b: there the misspelled key runs silently and no ``inputs_not_used`` is
returned.
"""

from __future__ import annotations

import copy
import importlib.util
import sys
from pathlib import Path

import pytest
import yaml

from digitalmodel.common.workflow_inputs import inputs_not_used, refuse_unknown_keys
from digitalmodel.engine import engine

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "examples/workflows"


def _example(name: str) -> dict:
    return yaml.safe_load((EXAMPLES / name / "input.yml").read_text(encoding="utf-8"))


def _run(cfg: dict, tmp_path: Path) -> dict:
    return engine(cfg=copy.deepcopy(cfg), embed=True, root_folder=str(tmp_path),
                  log_to_file=False)


def _put(cfg: dict, path: tuple, value) -> dict:
    target = cfg
    for key in path[:-1]:
        target = target[key]
    target[path[-1]] = value
    return cfg


def _get(result: dict, path: tuple):
    for key in path:
        result = result[key]
    return result


def test_shared_helper_names_unknown_keys_and_unused_inputs():
    with pytest.raises(ValueError, match=r"blk: unknown key\(s\) \['zz'\]; allowed: \['a', 'b'\]"):
        refuse_unknown_keys("blk", {"a": 1, "zz": 2}, ("a", "b"))
    refuse_unknown_keys("blk", {"a": 1}, ("a", "b"))
    refuse_unknown_keys("blk", None, ("a",))
    assert inputs_not_used("blk", {"a": 1, "c": 2}, {"a": "why", "b": "other"}) == [
        {"input": "blk.a", "reason": "why"}
    ]


# example folder, block path that receives the misspelled key
MISSPELLED = [
    ("dnv-os-f201-riser", ("code_check",)),
    ("free-span-f105", ("free_span",)),
    ("jacket-member-joint-checks", ("jacket_checks",)),
    ("jacket-member-joint-checks", ("jacket_checks", "joints", 0)),
    ("riser-fatigue", ("riser_fatigue",)),
    ("riser-fatigue", ("riser_fatigue", "segments", 0)),
    ("naval-arch-maneuvering-envelope", ("naval_arch",)),
    ("naval-arch-maneuvering-envelope", ("naval_arch", "maneuvering_envelope")),
    ("naval-arch-maneuvering-envelope", ("naval_arch", "maneuvering_envelope", "rudder")),
    ("propeller-rudder-interaction", ("propeller_rudder",)),
    ("propeller-rudder-interaction", ("propeller_rudder", "rudder")),
    ("pipeline-lateral-buckling", ("pipeline",)),
    ("pipeline-lateral-buckling", ("inputs",)),
    ("pipeline-upheaval-buckling", ("calculation",)),
    ("elastic-buckling", ("elastic_buckling",)),
    ("von-mises", ("von_mises",)),
    ("viv-parametric-screening", ("viv_parametric_screening",)),
    ("ffs-campaign-demo", ("ffs_campaign",)),
    ("ffs-campaign-demo", ("ffs_campaign", "components", 0)),
    ("artificial-lift-field-health", ("artificial_lift_field_health",)),
]


@pytest.mark.parametrize("name, block", MISSPELLED, ids=lambda v: ".".join(map(str, v)) if isinstance(v, tuple) else v)
def test_misspelled_key_is_refused_with_its_name(name, block, tmp_path):
    cfg = _example(name)
    _put(cfg, (*block, "zz_misspelled_key"), 1)
    with pytest.raises(ValueError, match="zz_misspelled_key"):
        _run(cfg, tmp_path)


# example folder, path to inputs_not_used in the result, inputs it must name
NOT_USED = [
    ("free-span-f105", ("free_span", "inputs_not_used"),
     {"free_span.submerged_weight_N_m"}),
    ("jacket-member-joint-checks", ("jacket_checks", "joints", 0, "inputs_not_used"),
     {"joints[JNT-T-01].geometry.gap", "joints[JNT-T-01].geometry.brace_wts[0]"}),
    ("riser-fatigue", ("riser_fatigue", "inputs_not_used"),
     {"riser_fatigue.segments[TDZ-sandwave].outer_diameter_mm",
      "riser_fatigue.segments[hangoff].outer_diameter_mm"}),
    ("naval-arch-maneuvering-envelope",
     ("naval_arch", "maneuvering_envelope", "result", "metadata", "inputs_not_used"),
     {"rudder.aspect_ratio", "loading_conditions[0].lateral_underwater_area_m2"}),
    ("propeller-rudder-interaction",
     ("propeller_rudder", "result", "metadata", "inputs_not_used"),
     {"rudder.area_m2", "rudder.aspect_ratio"}),
    ("pipeline-lateral-buckling", ("pipeline", "lateral_buckling", "inputs_not_used"),
     {"inputs.seawater_density", "pipeline.crossection[0].WeldFactor",
      "pipeline.crossection[0].Manufacturing",
      "pipeline.crossection[0].external_fluid.pressure.reference_depth"}),
    ("pipeline-upheaval-buckling", ("pipeline", "upheaval_buckling", "inputs_not_used"),
     {"inputs.seawater_density", "pipeline.tension.start", "pipeline.tension.end",
      "pipeline.soil.displacement_at_full_friction_mobilization",
      "pipeline.crossection[0].WeldFactor"}),
    ("elastic-buckling", ("elastic_buckling", "inputs_not_used"),
     {"elastic_buckling.material.rho", "elastic_buckling.material.nu",
      "elastic_buckling.elements[*].A",
      "elastic_buckling.loads[*].magnitude"}),
    ("von-mises", ("von_mises", "inputs_not_used"), {"von_mises.material.rho"}),
    ("artificial-lift-field-health", ("artificial_lift_field_health", "inputs_not_used"),
     {"wells[SIM-FIELD-ROD-PARTING-711].rod.diameter",
      "wells[SIM-FIELD-ROD-PARTING-711].pump.depth",
      "wells[SIM-FIELD-ROD-PARTING-711].surface_unit.gear_box_rating"}),
]


@pytest.mark.parametrize("name, path, expected", NOT_USED, ids=[row[0] for row in NOT_USED])
def test_inputs_without_effect_are_named_beside_the_result(name, path, expected, tmp_path):
    entries = _get(_run(_example(name), tmp_path), path)
    named = {entry["input"] for entry in entries}
    assert expected <= named
    assert all(entry["reason"] for entry in entries)


def test_ffs_repair_context_without_repair_verdict_is_named(tmp_path):
    cfg = _example("ffs-campaign-demo")
    # PIPE-01 is ACCEPT; a repair context given to it is not read.
    cfg["ffs_campaign"]["components"][0]["repair_context"] = copy.deepcopy(
        cfg["ffs_campaign"]["components"][2]["repair_context"]
    )
    named = {e["input"] for e in _run(cfg, tmp_path)["ffs_campaign"]["inputs_not_used"]}
    # PIPE-03 re-rates since #5415 (PRO-121), so its repair context is not read either.
    # Each field is named except the leak and through-wall states, which every
    # verdict reads (#5470, PRO-143).
    fields = ("pressure_psi", "defect_type", "service", "temperature_f", "repair_life_yr",
              "through_wall_within_repair_life", "axial_load")
    assert named == {f"ffs_campaign.components[{c}].repair_context.{f}"
                     for c in ("PIPE-01", "PIPE-03") for f in fields}


def test_propeller_rudder_flat_plate_method_uses_rudder_geometry(tmp_path):
    cfg = _example("propeller-rudder-interaction")
    cfg["propeller_rudder"]["method"] = "actuator_disk_flat_plate"
    result = _run(cfg, tmp_path)["propeller_rudder"]["result"]["metadata"]
    assert "inputs_not_used" not in result


def _sweep_module():
    spec = importlib.util.spec_from_file_location(
        "unused_inputs_sweep", ROOT / "scripts/audits/unused_inputs.py"
    )
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def test_sweep_strips_a_block_echoed_at_the_top_of_a_summary_file():
    """Review note on #5419: ``{**cfg['pile_capacity'], ...}`` hid unused inputs."""
    sweep = _sweep_module()
    cfg = {"basename": "pile_capacity",
           "pile_capacity": {"pile": {"wall_thickness_m": 0.05}, "zz_misspelled_key": 1}}
    summary = {"pile": {"wall_thickness_m": 0.05}, "zz_misspelled_key": 1, "capacity_kN": 12.0}
    assert sweep.echoes_removed(sweep.derived(summary, cfg), cfg) == {"capacity_kN": 12.0}
    # A computed value that shares an input's name but differs is kept.
    summary["pile"] = {"wall_thickness_m": 0.04}
    assert sweep.echoes_removed(summary, cfg)["pile"] == {"wall_thickness_m": 0.04}
