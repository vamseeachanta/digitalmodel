"""Follow-up to #7024: ``inputs_not_passed`` lists every input the calculator ignores.

An input the legacy model receives but never reads (``corrosion_allowance``
and ``grade`` for every type; ``vessel_draft`` and ``min_tdp_offset`` for SCR) is listed,
so no result is read as having used it. Each leaf input either changes the
results or appears in the list. A lazy-wave hang-off angle at or above 90
degrees is refused, and a model changed after validation is checked again
before it runs.
"""

from __future__ import annotations

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.orcaflex.riser_config import PipeGrade
from digitalmodel.orcaflex.riser_input_schema import (
    run_riser_input,
    validate_riser_input,
)

TYPES = ["SCR", "SLWR", "TTR", "drilling", "flexible"]
SKIP = {"riser_type", "name", "output_dir"}


def _bump(value):
    if isinstance(value, bool):
        return not value
    if isinstance(value, PipeGrade):
        return PipeGrade.X80 if value != PipeGrade.X80 else PipeGrade.X65
    return value * 1.01 + 0.001


def _leaves(model):
    """Yield (block or None, field, value) for every input leaf of ``model``."""
    for key in type(model).model_fields:
        if key in SKIP:
            continue
        value = getattr(model, key)
        if hasattr(type(value), "model_fields"):
            for sub in type(value).model_fields:
                yield key, sub, getattr(value, sub)
        else:
            yield None, key, value


@pytest.mark.parametrize("riser_type", TYPES)
def test_every_leaf_changes_results_or_is_listed(riser_type):
    base = validate_riser_input({"riser_type": riser_type})
    report = run_riser_input(base)
    listed = set(report["inputs_not_passed"])
    silent = []
    for block, key, value in _leaves(base):
        data = base.model_dump(mode="json")
        target = data[block] if block else data
        target[key] = _bump(value).value if isinstance(value, PipeGrade) else _bump(value)
        changed = run_riser_input(validate_riser_input(data))["results"]
        if changed == report["results"] and not ({key, block} & listed):
            silent.append(f"{block}.{key}" if block else key)
    assert silent == []


@pytest.mark.parametrize("riser_type", TYPES)
def test_corrosion_allowance_and_grade_are_listed_for_every_type(riser_type):
    report = run_riser_input(validate_riser_input({"riser_type": riser_type}))
    assert {"corrosion_allowance", "grade"} <= set(report["inputs_not_passed"])


def test_scr_min_tdp_offset_above_result_is_listed_as_unused():
    report = run_riser_input(
        validate_riser_input({"riser_type": "SCR", "min_tdp_offset": 5000.0})
    )
    # 881.1 m is below the asked 5000 m: the list shall say the minimum is not checked.
    assert report["results"]["horizontal_offset_m"] == 881.1
    assert {"min_tdp_offset", "vessel_draft"} <= set(report["inputs_not_passed"])


def test_scr_list_exact():
    report = run_riser_input(validate_riser_input({"riser_type": "SCR"}))
    assert report["inputs_not_passed"] == [
        "vessel_draft", "grade", "corrosion_allowance", "environment",
        "analysis", "min_tdp_offset",
    ]


def test_ttr_list_exact():
    report = run_riser_input(validate_riser_input({"riser_type": "TTR"}))
    assert report["inputs_not_passed"] == [
        "hang_off_elevation", "vessel_draft", "grade", "corrosion_allowance",
        "environment", "analysis",
    ]


def test_missing_material_block_still_lists_corrosion_allowance():
    report = run_riser_input(validate_riser_input({"riser_type": "SLWR", "geometry": {}}))
    assert "corrosion_allowance" in report["inputs_not_passed"]


@pytest.mark.parametrize("riser_type", ["SLWR", "flexible"])
@pytest.mark.parametrize("angle", [90.0, 120.0, np.int64(90), 1e308])
def test_lazy_wave_angle_at_or_above_90_is_refused(riser_type, angle):
    with pytest.raises(ValidationError):
        validate_riser_input({"riser_type": riser_type, "hang_off_angle_deg": angle})


@pytest.mark.parametrize("riser_type", ["SLWR", "flexible"])
@pytest.mark.parametrize(
    "angle",
    [float("nan"), None, True, np.True_, np.timedelta64(10, "s"), complex(10, 0), "10", np.ma.masked],
)
def test_lazy_wave_angle_non_real_is_refused(riser_type, angle):
    with pytest.raises(ValidationError):
        validate_riser_input({"riser_type": riser_type, "hang_off_angle_deg": angle})


def test_lazy_wave_angle_below_90_runs():
    # Hang-off to sag drop = 1450 - 10 m, length = 1.1 * drop / cos(89 deg).
    report = run_riser_input(
        validate_riser_input({"riser_type": "SLWR", "hang_off_angle_deg": np.int32(89)})
    )
    assert report["results"]["upper_catenary_length_m"] == 90761.1


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), None, True, "1500"])
def test_model_changed_after_validation_is_refused(bad):
    model = validate_riser_input({"riser_type": "SCR"})
    model.geometry.water_depth = bad
    with pytest.raises(ValidationError):
        run_riser_input(model)


@pytest.mark.parametrize("bad", [None, True, {"riser_type": "SCR"}, 1500.0, "SCR"])
def test_non_model_is_refused(bad):
    with pytest.raises(TypeError):
        run_riser_input(bad)


def test_slwr_minimum_vertical_travel():
    model = validate_riser_input({"riser_type": "SLWR", "buoyancy_od": 1,
                                  "geometry": {"water_depth": 500, "hang_off_elevation": 0},
                                  "hog_bend_depth": 300, "sag_bend_clearance": 150})
    result = run_riser_input(model)["results"]
    assert result["total_riser_length_m"] >= 350 + 50 + 200


@pytest.mark.parametrize("kind", ["TTR", "SLWR"])
def test_buoyant_pipe_outside_sizing_domain(kind):
    pipe = {"outer_diameter": .4064, "wall_thickness": .0127,
            "contents_density": 0, "coating_thickness": 0}
    model = validate_riser_input({"riser_type": kind, "material": pipe,
                                  "geometry": {"water_depth": 200},
                                  **({"hog_bend_depth": 100} if kind == "SLWR" else {})})
    assert model.to_legacy().pipe.submerged_weight_per_m == pytest.approx(-94.66, abs=.01)
    with pytest.raises(ValueError, match="submerged weight"):
        run_riser_input(model)


def test_flexible_example_yaml_module_floats_the_coated_pipe():
    # Closing round #8860: the complete example file, not a synthetic input.
    from pathlib import Path
    import math

    from digitalmodel.orcaflex.riser_input_schema import load_riser_input

    path = Path(__file__).resolve().parents[2] / "examples" / "riser_input" / "riser_flexible.yml"
    model = load_riser_input(path)
    design = model.to_legacy()
    pipe = design.pipe
    coated_od = pipe.outer_diameter + 2 * pipe.coating_thickness  # 0.30 + 2 x 0.04 = 0.38 m
    assert coated_od == pytest.approx(0.38)

    def uplift(module_od):
        # (rho_sw - rho_module) g A_annulus - submerged pipe weight, N/m
        area = math.pi / 4 * (module_od ** 2 - coated_od ** 2)
        return ((pipe.seawater_density - design.buoyancy_density) * 9.80665 * area
                - pipe.submerged_weight_per_m)

    # 575 x 9.80665 x 0.218420 = 1231.63 N/m; minus 1007.98 N/m = +223.65 N/m
    assert design.buoyancy_od == 0.65
    assert design.net_uplift_per_m == pytest.approx(uplift(0.65), rel=1e-12)
    assert design.net_uplift_per_m == pytest.approx(223.65, abs=0.01)
    # The former 0.60 m module: 575 x 9.80665 x 0.169332 = 954.84; minus 1007.98 = -53.14 N/m
    assert uplift(0.60) == pytest.approx(-53.14, abs=0.01)
    assert run_riser_input(model)["results"]["net_uplift_per_m_N"] == 223.7
