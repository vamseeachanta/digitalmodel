"""#2744: synthetic-rope screening fails closed on omitted model values,
inconsistent tensions and the generic SYNTHETIC label; the atlas query states
its fatigue-only scope; the example lines carry hand-worked values."""

from __future__ import annotations

from copy import deepcopy
from pathlib import Path

import pytest
import yaml

from digitalmodel.synthetic_rope_mooring_fatigue.workflow import router

MODULE = "synthetic_rope_mooring_fatigue"
REPO = Path(__file__).resolve().parents[2]
EXAMPLE = REPO / "examples/workflows/synthetic-rope-mooring-fatigue/input.yml"
BASE_CONFIG = (REPO / "src/digitalmodel/base_configs/modules/"
               "synthetic_rope_mooring_fatigue/synthetic_rope_mooring_fatigue.yml")

# Non-default model values, so a value replaced by a packaged default is caught.
SETTINGS = {
    "design_life_years": 20.0,
    "dff": 40.0,
    "creep_safety_factor": 2.0,
    "tn_curve": {"intercept": 0.30, "slope": 12.0, "mean_load_knockdown": 0.5},
    "creep": {"reference_life_years": 50.0, "load_ratio_ref": 0.40,
              "decades_per_load_ratio": 5.0},
    "min_tension": {"min_ratio_allow": 0.10},
}
LINE = {
    "id": "line-a", "material": "POLYESTER", "MBL_kN": 10000.0,
    "mean_tension_kN": 3000.0, "min_tension_kN": 1500.0,
    "tension_range_bins": [{"tension_range_kN": 1000.0, "n_cycles": 1.0e5},
                           {"tension_range_kN": 2000.0, "n_cycles": 1.0e4}],
}


@pytest.fixture
def cfg(tmp_path):
    return {MODULE: {**deepcopy(SETTINGS), "output_dir": str(tmp_path / "results"),
                     "lines": [deepcopy(LINE)]}}


# -- item 2: no model values from the packaged base config ------------------


def test_base_config_holds_no_model_values():
    base = yaml.safe_load(BASE_CONFIG.read_text())[MODULE]
    assert set(base) == {"output_dir", "lines"}


@pytest.mark.parametrize("key", ["design_life_years", "dff", "creep_safety_factor",
                                 "tn_curve", "creep", "min_tension"])
def test_engine_path_omitted_model_value_raises(tmp_path, key):
    from digitalmodel.engine import engine

    data = yaml.safe_load(EXAMPLE.read_text())
    del data[MODULE][key]
    data[MODULE]["output_dir"] = str(tmp_path / "results")
    path = tmp_path / "input.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="is required"):
        engine(inputfile=str(path))


def test_summary_echoes_every_model_value(cfg):
    summary = router(cfg)[MODULE]
    assert summary["creep_safety_factor"] == 2.0
    assert summary["creep"] == SETTINGS["creep"]
    assert summary["min_ratio_allow"] == 0.10
    assert summary["tn_curve"] == SETTINGS["tn_curve"]
    assert "global models" in summary["models_scope"]
    line = summary["lines"][0]
    assert (line["tn_curve_source"], line["creep_source"]) == ("global", "global")


def test_non_default_inputs_give_hand_values(cfg):
    """Hand calculation with the non-default inputs above.

    lm = 3000/10000 = 0.30; aD_eff = 0.30 exp(-0.5 x 0.30) = 0.258212
    D = 1e5 x 0.1^12 / aD_eff + 1e4 x 0.2^12 / aD_eff = 3.87278e-7 + 1.58629e-4
    fatigue life = 20 / D; margin = life / (20 x 40)
    creep life = 50 x 10^((0.40 - 0.30) x 5) = 158.114 yr; margin = 158.114 / 40
    compression margin = (1500/10000) / 0.10 = 1.5
    """
    import math

    a_eff = 0.30 * math.exp(-0.5 * 0.30)
    damage = (1.0e5 * 0.1 ** 12 + 1.0e4 * 0.2 ** 12) / a_eff
    line = router(cfg)[MODULE]["lines"][0]
    assert line["total_damage"] == pytest.approx(damage, rel=1e-12)
    assert line["total_damage"] == pytest.approx(1.59016e-4, rel=1e-5)
    assert line["fatigue_margin"] == pytest.approx(20.0 / damage / 800.0, rel=1e-12)
    assert line["creep_life_years"] == pytest.approx(158.113883, rel=1e-8)
    assert line["creep_margin"] == pytest.approx(158.113883 / 40.0, rel=1e-8)
    assert line["compression_margin"] == pytest.approx(1.5, rel=1e-12)
    assert line["governing_mechanism"] == "compression"


def test_example_lines_match_hand_values(tmp_path):
    """Example input (DNV-OS-E301 Table F3 polyester aD 0.259, m 13.46).

    polyester-01: D = sum n R^m / aD = 1.9173e-6, fatigue margin 8,692.8,
    creep life 100 x 10^((0.30 - 0.20) x 6) = 398.107 yr, margin 5.308.
    polyester-02: creep life 100 x 10^((0.30 - 0.55) x 6) = 3.162 yr,
    margin 3.162 / 75 = 0.0422 -> creep governs and the line fails.
    """
    data = yaml.safe_load(EXAMPLE.read_text())
    data[MODULE]["output_dir"] = str(tmp_path / "results")
    summary = router(data)[MODULE]
    one, two = summary["lines"]
    assert one["total_damage"] == pytest.approx(1.9172978e-6, rel=1e-6)
    assert one["fatigue_margin"] == pytest.approx(8692.7897, rel=1e-6)
    assert one["creep_life_years"] == pytest.approx(398.107171, rel=1e-8)
    assert one["compression_margin"] == pytest.approx(1500.0 / 18000.0 / 0.05, rel=1e-12)
    assert one["passes"] is True
    assert two["creep_margin"] == pytest.approx(0.0421637, rel=1e-5)
    assert two["governing_mechanism"] == "creep"
    assert two["passes"] is False
    assert summary["screening_status"] == "fail"


def _review_r5_line(tmp_path, design_life):
    """Example input, polyester-01 only with the supplied models, DFF 60 and minimum
    1,500 kN; MBL 10,000 kN, mean 3,000 kN, one 3,000 kN bin at 47,500 cycles."""
    data = yaml.safe_load(EXAMPLE.read_text())
    settings = data[MODULE]
    settings["output_dir"] = str(tmp_path / "results")
    line = settings["lines"][0]
    line.update(MBL_kN=10000.0, mean_tension_kN=3000.0,
                tension_range_bins=[{"tension_range_kN": 3000.0, "n_cycles": 47500}])
    settings["lines"] = [line]
    settings["design_life_years"] = design_life
    return router(data)[MODULE]


def test_rope_fatigue_margin_is_dimensionless(tmp_path):
    """Review round 5, item 1. D = 47,500 x 0.3^13.46 / 0.259 = 0.0168052870131;
    margin 1 / (60 D) = 0.991751385, a fail. Life 25 / D = 1,487.627 yr < 1,500 yr;
    creep margin 100 / 75, compression 0.15 / 0.05 = 3."""
    summary = _review_r5_line(tmp_path, 25.0)
    line = summary["lines"][0]
    assert line["total_damage"] == pytest.approx(0.0168052870131, rel=1e-10)
    assert line["fatigue_margin"] == pytest.approx(0.991751385, rel=1e-9)
    assert line["fatigue_life_years"] == pytest.approx(1487.627077, rel=1e-9)
    assert line["creep_margin"] == pytest.approx(100.0 / 75.0, rel=1e-12)
    assert line["compression_margin"] == pytest.approx(3.0, rel=1e-12)
    assert line["passes"] is False
    assert summary["screening_status"] == "fail"


@pytest.mark.parametrize("life", [5e-324, 1e-310, 1e308], ids=["smallest", "subnormal", "huge"])
def test_rope_unreportable_life_is_refused(tmp_path, life):
    """At 5e-324 yr both lives rounded to 2.96e-322 yr and the line passed at margin 1.0."""
    with pytest.raises(ValueError, match="outside the normal float range"):
        _review_r5_line(tmp_path, life)


# Review R6.1: 10^((0.25 - 0.75) x 647) = 10^-323.5 rounded up to 2^-1074 before
# the 1e308 reference life scaled it, so creep life read 4.940656458e-16 yr and margin
# 4.94e-16 / (2 x 2e-16) = 1.235164115, pass. Exact: 10^-15.5 = 3.162277660e-16 yr and
# margin 0.790569415, fail. Fatigue margin 1 / (40 x 0.000199139825) = 125.54 and
# compression 0.15 / 0.10 = 1.5, so creep governs. The line must not pass.
def test_subnormal_creep_power_is_refused(cfg):
    s = cfg[MODULE]
    s["design_life_years"] = 2e-16
    s["lines"][0]["mean_tension_kN"] = 7500.0
    s["creep"].update(reference_life_years=1e308, load_ratio_ref=0.25,
                      decades_per_load_ratio=647.0)
    with pytest.raises(ValueError, match="creep load factor"):
        router(cfg)


# Review R7.1: with intercept 1e297 and slope 12, bin 0's allowable count
# 1e297 x 0.1^-12 = 1e309 overflowed to infinity, so its damage
# 1e308 x 0.1^12 / 1e297 = 0.1 became 0. Bin 1's 1e4 x 0.2^12 / 1e297 = 4.096e-302
# cleared the total check and the margin read 6.1035e299, pass. Exact: 1 / (40 x 0.1)
# = 0.25, fail. Each bin's allowable cycles and damage must be normal floats.
def test_overflowed_allowable_cycles_are_refused(cfg):
    s = cfg[MODULE]
    s["tn_curve"].update(intercept=1e297, mean_load_knockdown=0.0)
    s["lines"][0]["tension_range_bins"][0]["n_cycles"] = 1e308
    with pytest.raises(ValueError, match="bin 0 allowable cycles"):
        router(cfg)


# Rounding of range / MBL (up to 2^-53 relative) is multiplied by the slope in the
# allowable count. At slope 1e10 and range 9,999.999999999998 of MBL 10,000 the count
# (range / MBL)^-1e10 is near 1 but uncertain by about 1e10 x 1.1e-16 = 1.1e-6 relative.
def test_slope_that_amplifies_rounding_is_refused(cfg):
    s = cfg[MODULE]
    s["tn_curve"]["slope"] = 1e10
    s["lines"][0].update(mean_tension_kN=5000.0, min_tension_kN=0.0, tension_range_bins=[
        {"tension_range_kN": 9999.999999999998, "n_cycles": 1.0}])
    with pytest.raises(ValueError, match="slope"):
        router(cfg)


# Review R7.2: 3e-320 kN is 6,072 x 2^-1074; / 10,000 rounded to 2^-1074, equal to
# min_ratio_allow 5e-324, so compression read 1.0, pass. Exact: 0.6072, fail. A nonzero
# input below the normal float range has lost its digits and is refused.
@pytest.mark.parametrize("where, key, value", [
    ("line", "min_tension_kN", 3e-320),
    ("min_tension", "min_ratio_allow", 5e-324),
    ("line", "min_tension_kN", "1e-325"),
])
def test_subnormal_or_vanishing_input_is_refused(cfg, where, key, value):
    s = cfg[MODULE]
    target = s["lines"][0] if where == "line" else s[where]
    target[key] = value
    with pytest.raises(ValueError, match="normal float range|converts to zero"):
        router(cfg)


def test_minimum_ratio_that_underflows_is_refused(cfg):
    """1e-300 kN / 1e10 kN = 1e-310 is subnormal: refused, not compared."""
    s = cfg[MODULE]
    line = s["lines"][0]
    line.update(MBL_kN=1e10, mean_tension_kN=3e9, min_tension_kN=1e-300,
                tension_range_bins=[{"tension_range_kN": 1e9, "n_cycles": 1e5}])
    with pytest.raises(ValueError, match="minimum tension ratio"):
        router(cfg)


def test_zero_minimum_tension_is_a_compression_failure(cfg):
    cfg[MODULE]["lines"][0]["min_tension_kN"] = 0.0
    line = router(cfg)[MODULE]["lines"][0]
    assert line["compression_margin"] == 0.0
    assert line["governing_mechanism"] == "compression"
    assert line["passes"] is False


# Review R7.3: mean / MBL = 3,000 / 9,000 rounds to the float 0.3333333333333333,
# equal to load_ratio_ref, so the exponent was 0 and creep read 50 / 40 = 1.25, pass.
# On the stated decimals (0.3333333333333333 - 1/3) x 3e16 = -1, creep life 5 yr and
# margin 5 / 40 = 0.125, fail. Fatigue 43.668675, compression 1,500 / 9,000 / 0.1.
def test_creep_exponent_uses_the_stated_tensions(cfg):
    s = cfg[MODULE]
    s["lines"][0]["MBL_kN"] = 9000.0
    s["creep"].update(load_ratio_ref=0.3333333333333333, decades_per_load_ratio=3e16)
    line = router(cfg)[MODULE]["lines"][0]
    assert line["creep_life_years"] == pytest.approx(5.0, rel=1e-12)
    assert line["creep_margin"] == pytest.approx(0.125, rel=1e-12)
    assert line["fatigue_margin"] == pytest.approx(43.668675, rel=1e-7)
    assert line["compression_margin"] == pytest.approx(1500 / 9000 / 0.1, rel=1e-12)
    assert line["passes"] is False


# -- item 3: tension consistency --------------------------------------------


@pytest.mark.parametrize("field, value, match", [
    ("mean_tension_kN", 10000.0, "must be below MBL_kN"),
    ("mean_tension_kN", 12000.0, "must be below MBL_kN"),
    ("min_tension_kN", 3500.0, "must not exceed mean_tension_kN"),
])
def test_inconsistent_line_tensions_raise(cfg, field, value, match):
    cfg[MODULE]["lines"][0][field] = value
    with pytest.raises(ValueError, match=match) as err:
        router(cfg)
    assert "line-a" in str(err.value)


def test_range_above_mbl_raises(cfg):
    line = cfg[MODULE]["lines"][0]
    line["mean_tension_kN"] = 9000.0
    line["min_tension_kN"] = 0.0
    line["tension_range_bins"][1]["tension_range_kN"] = 18000.0
    with pytest.raises(ValueError, match=r"tension_range_kN bin 1 .*exceeds MBL_kN"):
        router(cfg)


def test_half_range_below_minimum_tension_raises(cfg):
    # mean - min = 1500 kN; a 3,200 kN range swings 1,600 kN below the mean.
    cfg[MODULE]["lines"][0]["tension_range_bins"][1]["tension_range_kN"] = 3200.0
    with pytest.raises(ValueError, match=r"bin 1 \(3200\): half the range exceeds"):
        router(cfg)


def test_typo_min_tension_from_audit_is_refused(cfg):
    """Audit example: 15,000 kN typed for 1,500 kN on a 3,600 kN mean line."""
    line = cfg[MODULE]["lines"][0]
    line.update(MBL_kN=18000.0, mean_tension_kN=3600.0, min_tension_kN=15000.0)
    with pytest.raises(ValueError, match="must not exceed mean_tension_kN"):
        router(cfg)


def test_half_range_equal_to_mean_minus_min_is_accepted(cfg):
    cfg[MODULE]["lines"][0]["tension_range_bins"][1]["tension_range_kN"] = 3000.0
    assert router(cfg)[MODULE]["lines"][0]["total_damage"] > 0.0


def _one_bin(cfg, mbl, mean, minimum, rng):
    cfg[MODULE]["lines"][0].update(
        MBL_kN=mbl, mean_tension_kN=mean, min_tension_kN=minimum,
        tension_range_bins=[{"tension_range_kN": rng, "n_cycles": 1.0e4}])


def test_review_boundary_uses_the_stated_mean(cfg):
    """Review case: MBL 18,000, mean 2,290, minimum 1,500, range 1,580 kN.

    Half the range is 790 = 2,290 - 1,500, so the trough sits exactly on the
    minimum and is accepted. (2,290 / 18,000) x 18,000 is 2,289.9999999999995;
    the guard fed that value reported "790 exceeds 790".
    """
    assert (2290.0 / 18000.0) * 18000.0 != 2290.0
    _one_bin(cfg, 18000.0, 2290.0, 1500.0, 1580.0)
    line = router(cfg)[MODULE]["lines"][0]
    # D = 1e4 x (1580/18000)^12 / (0.30 exp(-0.5 x 2290/18000))
    import math
    a_eff = 0.30 * math.exp(-0.5 * 2290.0 / 18000.0)
    assert line["total_damage"] == pytest.approx(
        1.0e4 * (1580.0 / 18000.0) ** 12 / a_eff, rel=1e-12)


def test_review_boundary_just_beyond_is_refused(cfg):
    _one_bin(cfg, 18000.0, 2290.0, 1500.0, 1580.0 * (1 + 1e-6))
    with pytest.raises(ValueError, match="trough would lie below"):
        router(cfg)


def test_boundary_comparison_is_rounding_aware(cfg):
    """MBL 1, mean 0.3, minimum 0.1, range 0.4 kN: 0.3 - 0.1 is 0.19999999999999998
    in floating point, below the half-range 0.2. The limits are compared in decimal
    on the stated values (the #5740 guard), so this exact boundary is accepted."""
    assert 0.3 - 0.1 < 0.4 / 2.0
    _one_bin(cfg, 1.0, 0.3, 0.1, 0.4)
    assert router(cfg)[MODULE]["lines"][0]["total_damage"] > 0.0


def test_review_boundary_beyond_by_1e12_is_refused(cfg):
    """No tolerance: a range larger by 1 + 1e-12 is refused (#5740 review round 2),
    which a 1e-9 relative tolerance would have accepted."""
    _one_bin(cfg, 18000.0, 2290.0, 1500.0, 1580.0 * (1 + 1e-12))
    with pytest.raises(ValueError, match="trough would lie below"):
        router(cfg)


def test_peak_above_mbl_is_refused(cfg):
    """MBL 10,000, mean 9,000, minimum 7,000, range 4,000: trough 7,000 is on the
    minimum, but the peak 11,000 kN exceeds MBL (same rule as #5740)."""
    _one_bin(cfg, 10000.0, 9000.0, 7000.0, 4000.0)
    with pytest.raises(ValueError, match=r"peak .* exceeds MBL_kN"):
        router(cfg)


def test_peak_exactly_at_mbl_is_accepted(cfg):
    _one_bin(cfg, 10000.0, 8000.0, 6000.0, 4000.0)
    assert router(cfg)[MODULE]["lines"][0]["total_damage"] > 0.0


# -- item 4: SYNTHETIC needs its own models ---------------------------------


@pytest.mark.parametrize("drop", ["tn_curve", "creep"])
def test_generic_synthetic_label_needs_line_models(cfg, drop):
    line = cfg[MODULE]["lines"][0]
    line["material"] = "SYNTHETIC"
    line["tn_curve"] = deepcopy(SETTINGS["tn_curve"])
    line["creep"] = deepcopy(SETTINGS["creep"])
    del line[drop]
    with pytest.raises(ValueError, match="SYNTHETIC requires a material-specific"):
        router(cfg)


# Line models distinct from the global SETTINGS, so a line that fell back to the
# global models would give other numbers.
LINE_TN = {"intercept": 0.25, "slope": 10.0, "mean_load_knockdown": 0.2}
LINE_CREEP = {"reference_life_years": 80.0, "load_ratio_ref": 0.35,
              "decades_per_load_ratio": 4.0}


def test_generic_synthetic_label_with_line_models_runs(cfg):
    """The line's own models set its damage and creep life (hand values).

    lm = 0.30; aD_eff = 0.25 exp(-0.2 x 0.30) = 0.235441
    D = (1e5 x 0.1^10 + 1e4 x 0.2^10) / aD_eff = 4.391756e-3
    fatigue margin = 20 / D / (20 x 40) = 5.692484
    creep life = 80 x 10^((0.35 - 0.30) x 4) = 126.791455 yr; margin = 126.791455 / 40
    With the global models it would be D = 1.59016e-4 and creep life 158.114 yr.
    """
    line = cfg[MODULE]["lines"][0]
    line["material"] = "SYNTHETIC"
    line["tn_curve"] = deepcopy(LINE_TN)
    line["creep"] = deepcopy(LINE_CREEP)
    summary = router(cfg)[MODULE]
    result = summary["lines"][0]
    assert result["material"] == "SYNTHETIC"
    assert result["total_damage"] == pytest.approx(4.391756e-3, rel=1e-6)
    assert result["fatigue_margin"] == pytest.approx(5.692484, rel=1e-6)
    assert result["creep_life_years"] == pytest.approx(126.791455, rel=1e-8)
    assert result["creep_margin"] == pytest.approx(126.791455 / 40.0, rel=1e-8)
    assert (result["tn_curve_source"], result["creep_source"]) == ("line", "line")
    # the summary's top-level models stay the global ones, and say so
    assert summary["tn_curve"] == SETTINGS["tn_curve"]
    assert summary["creep"] == SETTINGS["creep"]
    assert "global models" in summary["models_scope"]


def test_polyester_still_uses_global_models(cfg):
    assert router(cfg)[MODULE]["lines"][0]["material"] == "POLYESTER"


# -- item 5: atlas query scope ----------------------------------------------


def test_synthetic_rope_atlas_query_states_fatigue_only_scope(tmp_path):
    from digitalmodel.parametric.build import build_atlas_from_registry
    from digitalmodel.parametric.query import _HANDLERS

    atlas = build_atlas_from_registry("synthetic-rope-mooring-fatigue", atlas_root=tmp_path)
    result = _HANDLERS["synthetic_rope_mooring_fatigue"](atlas, {
        "MBL_kN": 18000.0, "dff": 60.0, "design_life_years": 25.0,
        "tension_range_bins": [{"tension_range_kN": 1080.0, "n_cycles": 450000},
                               {"tension_range_kN": 1620.0, "n_cycles": 180000},
                               {"tension_range_kN": 2160.0, "n_cycles": 50000}],
    })
    # polyester-02 bins pass on fatigue alone (margin about 2e5) while the full
    # workflow fails the line on creep; the query must say what it left out.
    assert result["screening_status"] == "pass"
    assert result["mechanisms_evaluated"] == ["fatigue"]
    assert result["mechanisms_not_evaluated"] == {"creep": "NOT_EVALUATED",
                                                  "compression": "NOT_EVALUATED"}
    assert result["screening_scope"] == "fatigue only"
    assert "Creep rupture and minimum tension are not evaluated" in result["disclaimer"]


def test_mooring_fatigue_query_has_no_rope_scope(tmp_path):
    """The scope wrapper is registered for the rope atlas only."""
    from digitalmodel.parametric.query import _HANDLERS, _handle_fatigue_bins

    assert _HANDLERS["mooring_fatigue"] is _handle_fatigue_bins
    assert _HANDLERS["synthetic_rope_mooring_fatigue"] is not _handle_fatigue_bins
