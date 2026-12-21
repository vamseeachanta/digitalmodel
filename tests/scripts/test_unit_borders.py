# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""A new unit change across a call border fails here until it is reviewed (#5434)."""

import importlib.util
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location(
    "unit_borders", ROOT / "scripts/audits/unit_borders.py")
borders = importlib.util.module_from_spec(SPEC)
sys.modules.setdefault("unit_borders", borders)  # dataclasses resolve the module
SPEC.loader.exec_module(borders)

# Reviewed borders: (caller file, argument, callee, parameter) -> reason.
REVIEWED = {
    ("src/digitalmodel/asset_integrity/riser_joint_ffs.py", "sigma_m",
     "_max_acceptable_crack_length_in", "sigma_m_mpa"):
        "sigma_m is the membrane stress in MPa; the suffix _m means membrane, not metres",
    ("src/digitalmodel/naval_architecture/workflow_calculations.py", "frequency_rad_s",
     "simple_heave_rao", "wave_freq_rad"):
        "wave_freq_rad is a circular frequency in rad/s; only the ratio to the natural frequency is used",
    ("src/digitalmodel/naval_architecture/workflow_calculations.py", "frequency_step_rad_s",
     "significant_motion", "freq_step_rad"):
        "freq_step_rad is the step in rad/s of the spectrum it integrates",
    ("src/digitalmodel/subsea/mooring_analysis/endpoint_geometry.py", "horizontal_span_m",
     "anchor_position", "horizontal_distance_ft"):
        "anchor_position is documented unit-agnostic and the fairlead is placed at 0; lengths stay in m",
}


def _key(border):
    return (border.caller.rsplit(":", 1)[0], border.argument,
            border.callee.split(" ", 1)[1], border.parameter)


def test_every_unit_change_at_a_call_border_is_reviewed():
    found = {_key(b): b for b in borders.scan()}
    new = sorted(set(found) - set(REVIEWED))
    assert not new, "unreviewed unit change(s): " + "; ".join(
        f"{found[k].caller} {k[1]} [{found[k].argument_unit}] -> {k[2]}({k[3]} "
        f"[{found[k].parameter_unit}])" for k in new)
    stale = sorted(set(REVIEWED) - set(found))
    assert not stale, f"reviewed border(s) no longer found: {stale}"


def test_suffix_parsing():
    assert borders.unit_of("submerged_weight_n_per_m") == "n_m"
    assert borders.unit_of("mass_te_m") == "te_m"
    assert borders.unit_of("diameter_mm") == "mm"
    assert borders.unit_of("time_s") is None  # bare _s also means plural
    assert borders.unit_of("mm") is None


def test_a_mpa_value_passed_as_kpa_is_reported(tmp_path):
    package = tmp_path / "src" / "pkg"
    package.mkdir(parents=True)
    (package / "a.py").write_text(
        "def load(pressure_kpa):\n    return pressure_kpa\n\n"
        "def caller(pressure_mpa):\n    return load(pressure_mpa)\n", encoding="utf-8")
    [found] = borders.scan(package)
    assert (found.argument_unit, found.parameter_unit, found.factor) == ("mpa", "kpa", 1000.0)


def test_later_definitions_resolve_named_and_positional_arguments(tmp_path):
    package = tmp_path / "src" / "pkg"
    package.mkdir(parents=True)
    (package / "a.py").write_text(
        "def caller(obj, data, more):\n"
        "    obj.load(0, obj.force_kn, *more, length_mm=data['length_m'])\n"
        "    ambiguous(obj.force_kn)\n"
        "def ambiguous(force_mn): pass\n", encoding="utf-8")
    (package / "b.py").write_text(
        "class Loader:\n"
        "    def load(self, label, force_mn, /, *, length_mm): pass\n"
        "def ambiguous(force_mn): pass\n", encoding="utf-8")
    assert [(b.argument, b.parameter, b.factor) for b in borders.scan(package)] == [
        ("force_kn", "force_mn", 0.001),
        ("length_m", "length_mm", 1000.0),
    ]
