# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Numeric-domain regressions for the synthetic-rope screening route."""

from copy import deepcopy
import csv
import math
from pathlib import Path
import re

import numpy as np
import pytest

from digitalmodel.synthetic_rope_mooring_fatigue.workflow import router


MODULE = "synthetic_rope_mooring_fatigue"
MODEL_FIELDS = [
    ("tn_curve", "intercept"),
    ("tn_curve", "slope"),
    ("tn_curve", "mean_load_knockdown"),
    ("creep", "reference_life_years"),
    ("creep", "load_ratio_ref"),
    ("creep", "decades_per_load_ratio"),
]
NUMERIC_FIELDS = [
    ("design_life_years",),
    ("dff",),
    ("creep_safety_factor",),
    *MODEL_FIELDS,
    ("min_tension", "min_ratio_allow"),
    ("lines", 0, "MBL_kN"),
    ("lines", 0, "mean_tension_kN"),
    ("lines", 0, "min_tension_kN"),
    ("lines", 0, "temperature_C"),
    ("lines", 0, "tension_range_bins", 0, "tension_range_kN"),
    ("lines", 0, "tension_range_bins", 0, "n_cycles"),
    *(("lines", 0, *path) for path in MODEL_FIELDS),
]


@pytest.fixture
def cfg(tmp_path):
    """Supply invented arithmetic inputs; these are not design coefficients.

    Hand calculation using agent-pack.md section 3's implemented expressions:
    MBL=10, mean=5, minimum=2; intercept=8, slope=2, knockdown=0.
    Ranges 2 and 4 give R=1/5 and 2/5, hence N=200 and 50.
    Counts 4 and 1 give D=4/200+1/50=1/25; life=2/(1/25)=50 years.
    Fatigue margin=50/(2*2)=12.5; creep=20*10**((0.5-0.5)*2)=20
    years, creep margin=20/(2*2)=5; compression=(2/10)/(1/10)=2.
    These exact rational results test arithmetic, not model qualification.
    """
    return {
        MODULE: {
            "design_life_years": 2.0,
            "dff": 2.0,
            "creep_safety_factor": 2.0,
            "tn_curve": {
                "intercept": 8.0,
                "slope": 2.0,
                "mean_load_knockdown": 0.0,
            },
            "creep": {
                "reference_life_years": 20.0,
                "load_ratio_ref": 0.5,
                "decades_per_load_ratio": 2.0,
            },
            "min_tension": {"min_ratio_allow": 0.1},
            "output_dir": str(tmp_path / "results"),
            "lines": [{
                "id": "test-line",
                "material": "POLYESTER",
                "MBL_kN": 10.0,
                "mean_tension_kN": 5.0,
                "min_tension_kN": 2.0,
                "temperature_C": -5.0,
                "tension_range_bins": [
                    {"tension_range_kN": 2.0, "n_cycles": 4.0},
                    {"tension_range_kN": 4.0, "n_cycles": 1.0},
                ],
            }],
        }
    }


def _field_parent(cfg, path):
    settings = cfg[MODULE]
    # Exercise line-specific models as well as the global models.
    settings["lines"][0]["tn_curve"] = deepcopy(settings["tn_curve"])
    settings["lines"][0]["creep"] = deepcopy(settings["creep"])
    parent = settings
    for key in path[:-1]:
        parent = parent[key]
    return parent


@pytest.mark.parametrize("path", NUMERIC_FIELDS, ids=lambda p: ".".join(map(str, p)))
@pytest.mark.parametrize(
    "invalid",
    [math.nan, math.inf, -math.inf, True, False, "nan", "inf", "-inf"],
    ids=["nan", "inf", "negative-inf", "true", "false", "text-nan", "text-inf",
         "text-negative-inf"],
)
def test_rejects_nonfinite_and_boolean_inputs(cfg, path, invalid):
    """Every numeric field must reject non-real magnitudes before writing CSV.

    Source: Python 3.11 Library Reference (2022), math.isfinite: NaN and both
    infinities are non-finite. Booleans are excluded by the audit requirement.
    """
    _field_parent(cfg, path)[path[-1]] = invalid
    with pytest.raises(ValueError, match=re.escape(path[-1])):
        router(cfg)
    assert not list(Path(cfg[MODULE]["output_dir"]).glob("*.csv"))


@pytest.mark.parametrize(
    "invalid", ["not-numeric", [], {}, 10**400],
    ids=["text", "list", "mapping", "integer-overflow"],
)
@pytest.mark.parametrize("path", NUMERIC_FIELDS, ids=lambda p: ".".join(map(str, p)))
def test_conversion_errors_name_the_field(cfg, path, invalid):
    """Invalid scalar conversion must retain the field name in ValueError."""
    _field_parent(cfg, path)[path[-1]] = invalid
    with pytest.raises(ValueError, match=re.escape(path[-1])):
        router(cfg)


def test_finite_inputs_preserve_hand_calculated_results(cfg):
    """Use the fixture's independent rational calculation as the oracle."""
    result = router(cfg)
    summary = result[MODULE]["lines"][0]
    # Oracle: cfg's docstring. Relative tolerance: module docs/agent-pack.md,
    # section 5, G2 (2026-10-17); this is arithmetic QA, not a design limit.
    expected = {
        "total_damage": 1 / 25,
        "fatigue_life_years": 50.0,
        "fatigue_margin": 12.5,
        "creep_life_years": 20.0,
        "creep_margin": 5.0,
        "compression_margin": 2.0,
    }
    for key, value in expected.items():
        assert summary[key] == pytest.approx(value, rel=1e-12, abs=0.0)
    assert summary["temperature_C"] == -5.0
    assert summary["governing_mechanism"] == "compression"
    assert summary["passes"] is True
    assert result["screening_status"] == "pass"


@pytest.mark.parametrize("per_line", [False, True], ids=["global", "per-line"])
def test_nonzero_model_coefficients_match_independent_calculation(cfg, per_line):
    """Exercise both coefficients with invented, non-neutral arithmetic inputs.

    Knockdown ln(4) at mean ratio 1/2 gives exp(-ln(4)/2)=1/2, so
    the effective intercept is 4 and allowable counts are 100 and 25.
    Damage=4/100+1/25=2/25; life=2/(2/25)=25; fatigue margin=25/4.
    Creep reference ratio 1/4 and coefficient 4 give exponent -1,
    life=20/10=2 years and margin=2/4=1/2, governing a failed screen.
    Relative tolerance follows agent-pack.md section 5, G2.
    """
    settings = cfg[MODULE]
    models = {
        "tn_curve": {**settings["tn_curve"], "mean_load_knockdown": math.log(4)},
        "creep": {
            **settings["creep"],
            "load_ratio_ref": 0.25,
            "decades_per_load_ratio": 4.0,
        },
    }
    target = settings["lines"][0] if per_line else settings
    target.update(models)
    output_dir = Path(settings["output_dir"])
    result = router(cfg)
    summary = result[MODULE]["lines"][0]
    expected = {
        "total_damage": 2 / 25,
        "fatigue_life_years": 25.0,
        "fatigue_margin": 25 / 4,
        "creep_life_years": 2.0,
        "creep_margin": 1 / 2,
        "compression_margin": 2.0,
    }
    for key, value in expected.items():
        assert summary[key] == pytest.approx(value, rel=1e-12, abs=0.0)
    with (output_dir / f"{MODULE}_{MODULE}.csv").open() as stream:
        rows = list(csv.DictReader(stream))
    assert [float(row["allowable_cycles"]) for row in rows] == pytest.approx(
        [100.0, 25.0], rel=1e-12, abs=0.0,
    )
    assert summary["governing_mechanism"] == "creep"
    assert summary["passes"] is False
    assert result["screening_status"] == "fail"


@pytest.mark.parametrize("path", NUMERIC_FIELDS, ids=lambda p: ".".join(map(str, p)))
def test_all_numeric_fields_accept_finite_numeric_strings(cfg, path):
    """Scalar conversion accepts numeric strings for every numeric field."""
    parent = _field_parent(cfg, path)
    parent[path[-1]] = str(parent[path[-1]])
    summary = router(cfg)[MODULE]["lines"][0]
    assert summary["total_damage"] == pytest.approx(1 / 25, rel=1e-12, abs=0.0)
    assert summary["creep_margin"] == pytest.approx(5.0, rel=1e-12, abs=0.0)
    assert summary["compression_margin"] == pytest.approx(2.0, rel=1e-12, abs=0.0)


@pytest.mark.parametrize("temperature", [None, 0.0, "-5.0"])
def test_optional_temperature_accepts_finite_values(cfg, temperature):
    """Temperature metadata permits omission, zero and negative finite values."""
    cfg[MODULE]["lines"][0]["temperature_C"] = temperature
    result = router(cfg)[MODULE]["lines"][0]
    expected = None if temperature is None else float(temperature)
    assert result["temperature_C"] == expected


def test_accumulated_damage_overflow_is_rejected(cfg):
    """Finite bins can overflow their sum: N=1 and D=1e308+1e308=+inf.

    Inputs here are an arithmetic stress case, not a physical load spectrum.
    With intercept=1, range/MBL=1 and knockdown=0, each bin has N=1.
    Python 3.11 Library Reference (2022), math.isfinite, excludes infinite sums.
    """
    settings = cfg[MODULE]
    settings["tn_curve"]["intercept"] = 1.0
    # A full-MBL range needs a trough at zero: mean 5 - half range 5 = minimum 0 (#2744).
    settings["lines"][0]["min_tension_kN"] = 0.0
    settings["lines"][0]["tension_range_bins"] = [
        {"tension_range_kN": 10.0, "n_cycles": 1e308},
        {"tension_range_kN": 10.0, "n_cycles": 1e308},
    ]
    with pytest.raises(ValueError, match="test-line total_damage"):
        router(cfg)


@pytest.mark.parametrize(
    ("changes", "field"),
    [
        ({"mean_tension_kN": 10.0}, "mean_tension_kN"),
        ({"mean_tension_kN": 12.0}, "mean_tension_kN"),
        ({"min_tension_kN": 6.0}, "min_tension_kN"),
        ({"min_tension_kN": 15.0}, "min_tension_kN"),
        ({"tension_range_bins": [{"tension_range_kN": 11.0, "n_cycles": 1.0}]},
         "tension_range_kN bin 0"),
        ({"tension_range_bins": [{"tension_range_kN": 2.0, "n_cycles": 1.0},
                                 {"tension_range_kN": 6.2, "n_cycles": 1.0}]},
         "tension_range_kN bin 1"),
    ],
    ids=["mean-equals-mbl", "mean-above-mbl", "min-above-mean", "min-above-mbl",
         "range-above-mbl", "trough-below-minimum"],
)
def test_inconsistent_tensions_are_refused(cfg, changes, field):
    """#2744 item 3: 0 <= min <= mean < MBL, range <= MBL, range/2 <= mean - min
    and mean + range/2 <= MBL.

    Fixture: MBL 10, mean 5, minimum 2, so a range above 2 x (5 - 2) = 6 puts the trough
    below the stated minimum tension. A minimum of 15 entered for 1.5 (the audit example)
    would otherwise give a passing compression margin.
    """
    cfg[MODULE]["lines"][0].update(changes)
    with pytest.raises(ValueError, match=re.escape(f"test-line {field}")):
        router(cfg)
    assert not list(Path(cfg[MODULE]["output_dir"]).glob("*.csv"))


def test_range_at_trough_limit_is_accepted(cfg):
    """A range of exactly 2 x (mean - min) = 6 reaches the minimum tension and is accepted."""
    cfg[MODULE]["lines"][0]["tension_range_bins"] = [{"tension_range_kN": 6.0, "n_cycles": 1.0}]
    assert router(cfg)[MODULE]["lines"][0]["total_damage"] > 0.0


def _one_bin_line(cfg, mbl, mean, minimum, rng):
    line = cfg[MODULE]["lines"][0]
    line.update({"MBL_kN": mbl, "mean_tension_kN": mean, "min_tension_kN": minimum,
                 "tension_range_bins": [{"tension_range_kN": rng, "n_cycles": 1.0}]})


def test_exact_trough_boundary_uses_the_stated_mean(cfg):
    """MBL 22, mean 15, minimum 12, range 6: the trough is exactly 12 and is accepted.

    (15 / 22) * 22 is 14.999999999999998, so a guard fed the reconstructed mean
    refused this valid bin (#5740 review item 1).
    """
    assert (15.0 / 22.0) * 22.0 != 15.0  # the round trip that used to be compared
    _one_bin_line(cfg, 22.0, 15.0, 12.0, 6.0)
    assert router(cfg)[MODULE]["lines"][0]["total_damage"] > 0.0


def test_trough_just_below_minimum_is_refused(cfg):
    _one_bin_line(cfg, 22.0, 15.0, 12.0, 6.0 * (1 + 1e-12))
    with pytest.raises(ValueError, match="trough would lie below"):
        router(cfg)


def test_decimal_trough_boundary_is_accepted(cfg):
    """MBL 1000, mean 500.2, minimum 500, range 0.4: the trough is exactly 500.

    In floating point 500.2 - 500 is 0.19999999999998863, below the half-range
    0.2, so the bin was refused (#5740 review round 2).
    """
    assert 500.2 - 500.0 < 0.4 / 2
    _one_bin_line(cfg, 1000.0, 500.2, 500.0, 0.4)
    assert router(cfg)[MODULE]["lines"][0]["total_damage"] > 0.0


def test_decimal_trough_just_below_minimum_is_refused(cfg):
    _one_bin_line(cfg, 1000.0, 500.2, 500.0, 0.4 * (1 + 1e-12))
    with pytest.raises(ValueError, match="trough would lie below"):
        router(cfg)


def test_decimal_peak_boundary_is_accepted(cfg):
    """MBL 100.6, mean 100.2, minimum 50, range 0.8: the peak is exactly 100.6.

    In floating point 100.2 + 0.4 is 100.60000000000001, above MBL.
    """
    assert 100.2 + 0.8 / 2 > 100.6
    _one_bin_line(cfg, 100.6, 100.2, 50.0, 0.8)
    assert router(cfg)[MODULE]["lines"][0]["total_damage"] > 0.0


def test_decimal_peak_just_above_mbl_is_refused(cfg):
    _one_bin_line(cfg, 100.6, 100.2, 50.0, 0.8 * (1 + 1e-12))
    with pytest.raises(ValueError, match="peak"):
        router(cfg)


def test_peak_above_mbl_is_refused(cfg):
    """MBL 10, mean 9, minimum 2, range 4: trough 7 >= 2, but the peak is 11 kN > MBL."""
    _one_bin_line(cfg, 10.0, 9.0, 2.0, 4.0)
    with pytest.raises(ValueError, match=r"test-line tension_range_kN bin 0 .*peak.*exceeds MBL_kN"):
        router(cfg)
    assert not list(Path(cfg[MODULE]["output_dir"]).glob("*.csv"))


def test_peak_exactly_at_mbl_is_accepted(cfg):
    """Mean 8 + range/2 2 = 10 = MBL: the peak reaches but does not exceed MBL."""
    _one_bin_line(cfg, 10.0, 8.0, 2.0, 4.0)
    assert router(cfg)[MODULE]["lines"][0]["total_damage"] > 0.0


def test_peak_just_above_mbl_is_refused(cfg):
    _one_bin_line(cfg, 10.0, 8.0, 2.0, 4.0 * (1 + 1e-12))
    with pytest.raises(ValueError, match="peak"):
        router(cfg)


@pytest.mark.parametrize("models", [(), ("tn_curve",), ("creep",)],
                         ids=["none", "tn-only", "creep-only"])
def test_unnamed_synthetic_fibre_needs_its_own_models(cfg, models):
    """#2744 item 4: SYNTHETIC may be nylon or HMPE, so it escalates like HMPE."""
    settings = cfg[MODULE]
    line = settings["lines"][0]
    line["material"] = "SYNTHETIC"
    for key in models:
        line[key] = deepcopy(settings[key])
    with pytest.raises(ValueError, match="SYNTHETIC requires a material-specific"):
        router(cfg)


def test_unnamed_synthetic_fibre_runs_on_its_own_models(cfg):
    settings = cfg[MODULE]
    line = settings["lines"][0]
    line.update(material="SYNTHETIC", tn_curve=deepcopy(settings["tn_curve"]),
                creep=deepcopy(settings["creep"]))
    summary = router(cfg)[MODULE]["lines"][0]
    assert summary["material"] == "SYNTHETIC"
    assert summary["total_damage"] == pytest.approx(1 / 25, rel=1e-12, abs=0.0)


def test_misspelled_block_key_is_refused(cfg):
    """A misspelled creep factor used to be accepted silently (#5415)."""
    cfg[MODULE]["creep_safety_factr"] = 10.0
    with pytest.raises(ValueError, match=r"unknown key\(s\) \['creep_safety_factr'\]"):
        router(cfg)


@pytest.mark.parametrize("path", NUMERIC_FIELDS, ids=lambda p: ".".join(map(str, p)))
@pytest.mark.parametrize(
    "invalid",
    [np.True_, np.False_, b"2", np.array([2.0]), np.ma.masked, complex(2, 0)],
    ids=["numpy-true", "numpy-false", "bytes", "one-element-array", "masked", "complex"],
)
def test_rejects_numpy_booleans_and_non_scalars(cfg, path, invalid):
    """#2744 item 1: NumPy booleans, bytes, arrays and masked entries are not magnitudes.

    On main, np.True_ was read as 1.0, np.False_ as 0.0, b"2" as 2.0 and
    np.array([2.0]) as 2.0, because float() accepts them.
    """
    _field_parent(cfg, path)[path[-1]] = invalid
    with pytest.raises(ValueError, match=re.escape(path[-1]) + " must be a finite number"):
        router(cfg)


@pytest.mark.parametrize(
    "path", [("tn_curve",), ("creep",), ("min_tension",), ("lines", 0),
             ("lines", 0, "tension_range_bins", 0), ("lines", 0, "tn_curve")],
    ids=lambda p: ".".join(map(str, p)),
)
def test_block_given_as_text_is_refused_with_value_error(cfg, path):
    """A block written as text used to raise AttributeError (#6731 review note)."""
    _field_parent(cfg, path)[path[-1]] = "8.0"
    with pytest.raises(ValueError, match="must be a mapping"):
        router(cfg)


@pytest.mark.parametrize(
    "convert", [np.int32, np.int64, np.float32, np.float64, np.array],
    ids=["int32", "int64", "float32", "float64", "zero-dim-array"],
)
def test_numpy_real_scalars_give_the_hand_results(cfg, convert):
    """Every input here is a whole number or a binary fraction, so each type is exact."""
    settings = cfg[MODULE]
    line = settings["lines"][0]
    settings["design_life_years"] = convert(2)
    line["MBL_kN"] = convert(10)
    line["mean_tension_kN"] = convert(5)
    line["min_tension_kN"] = convert(2)
    for item in line["tension_range_bins"]:
        item["tension_range_kN"] = convert(item["tension_range_kN"])
        item["n_cycles"] = convert(item["n_cycles"])
    summary = router(cfg)[MODULE]["lines"][0]
    assert summary["total_damage"] == pytest.approx(1 / 25, rel=1e-12, abs=0.0)
    assert summary["fatigue_margin"] == pytest.approx(12.5, rel=1e-12, abs=0.0)
    assert summary["compression_margin"] == pytest.approx(2.0, rel=1e-12, abs=0.0)


@pytest.mark.parametrize("model", ["tn_curve", "creep"])
@pytest.mark.parametrize("invalid", [None, False, np.False_, 0, "", [], {}])
def test_invalid_override_cannot_select_global_model(cfg, model, invalid):
    """Only an omitted line model can inherit the global values."""
    cfg[MODULE]["lines"][0][model] = invalid
    with pytest.raises(ValueError, match=model):
        router(cfg)


def test_lines_rejects_non_mapping_settings():
    from digitalmodel.synthetic_rope_mooring_fatigue.workflow import _lines

    with pytest.raises(ValueError, match="mapping"):
        _lines(None)


@pytest.mark.parametrize(
    ("path", "value"),
    [
        (("tn_curve", "slope"), 1e308),
        (("tn_curve", "mean_load_knockdown"), 1e308),
        (("tn_curve", "intercept"), 1e307),
        (("creep", "load_ratio_ref"), 200.0),
        (("creep", "load_ratio_ref"), 1e308),
        (("design_life_years",), 1e308),
        (("dff",), 1e308),
        (("creep_safety_factor",), 1e308),
        (("dff",), 5e-324),
        (("creep_safety_factor",), 5e-324),
        (("min_tension", "min_ratio_allow"), 5e-324),
    ],
)
def test_unrepresentable_screen_is_refused_before_csv(cfg, path, value):
    """Finite inputs can overflow powers, products or margins, or zero a divisor."""
    settings = cfg[MODULE]
    parent = settings if len(path) == 1 else settings[path[0]]
    parent[path[-1]] = value
    with pytest.raises(ValueError, match="test-line"):
        router(cfg)
    assert not list(Path(settings["output_dir"]).glob("*.csv"))
