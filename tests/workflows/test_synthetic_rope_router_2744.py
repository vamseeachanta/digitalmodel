# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""#2744 router follow-ups: exact tension limits, unresolved range ratios and
the model values echoed in the workflow summary.

All inputs are invented arithmetic values, not design coefficients.
"""

from copy import deepcopy
import math
import sys

import numpy as np
import pytest

from digitalmodel.synthetic_rope_mooring_fatigue.workflow import router


MODULE = "synthetic_rope_mooring_fatigue"


@pytest.fixture
def cfg(tmp_path):
    """MBL 10, mean 5, min 2; bins of range 2 and 4 (trough 4 and 3, peak 6 and 7)."""
    return {
        MODULE: {
            "design_life_years": 2.0,
            "dff": 2.0,
            "creep_safety_factor": 2.0,
            "tn_curve": {"intercept": 8.0, "slope": 2.0, "mean_load_knockdown": 0.0},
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
                "tension_range_bins": [
                    {"tension_range_kN": 2.0, "n_cycles": 4.0},
                    {"tension_range_kN": 4.0, "n_cycles": 1.0},
                ],
            }],
        }
    }


def _line(cfg):
    return cfg[MODULE]["lines"][0]


# --- Review point 3: the limits are compared exactly, not to 28 digits ---------

def test_trough_below_a_tiny_minimum_is_refused(cfg):
    """Mean 3,000, min 1e-26, range 6,000: trough 3,000 - 3,000 = 0 < 1e-26 kN.

    A 28-digit Decimal subtraction rounds 3,000 - 1e-26 back to 3,000, so main
    accepted the bin.
    """
    line = _line(cfg)
    line.update(MBL_kN=10000.0, mean_tension_kN=3000.0, min_tension_kN=1e-26)
    line["tension_range_bins"] = [{"tension_range_kN": 6000.0, "n_cycles": 1.0}]
    with pytest.raises(ValueError, match="test-line tension_range_kN bin 0"):
        router(cfg)


def test_peak_above_mbl_by_a_tiny_amount_is_refused(cfg):
    """MBL 3000.0000000000005, mean 3,000, range 1.0000000000000002e-12.

    Peak = 3000 + 5.000000000000001e-13 = 3000.0000000000005000000000000001,
    above MBL by exactly 1e-28 kN; 28 digits round it to MBL exactly.
    """
    line = _line(cfg)
    line.update(MBL_kN=3000.0000000000005, mean_tension_kN=3000.0, min_tension_kN=0.0)
    line["tension_range_bins"] = [{"tension_range_kN": 1.0000000000000002e-12,
                                   "n_cycles": 1.0}]
    with pytest.raises(ValueError, match="the peak"):
        router(cfg)


@pytest.mark.parametrize("rng", [6.0, np.float64(6.0), np.int32(6)],
                         ids=["float", "float64", "int32"])
def test_trough_exactly_on_the_minimum_is_accepted(cfg, rng):
    """Mean 5, min 2, range 6: trough 5 - 3 = 2 kN, on the limit (inclusive)."""
    _line(cfg)["tension_range_bins"] = [{"tension_range_kN": rng, "n_cycles": 1.0}]
    router(cfg)


def test_peak_exactly_on_mbl_from_decimal_inputs_is_accepted(cfg):
    """MBL 0.3, mean 0.1 + 0.1, min 0, range 0.2: peak 0.2 + 0.1 = 0.3 = MBL.

    The mean is built the way a caller sums decimal steps; its float is
    0.2 exactly as stated (repr), so the peak is on the limit.
    """
    line = _line(cfg)
    line.update(MBL_kN=0.3, mean_tension_kN=0.1 + 0.1, min_tension_kN=0.0)
    line["tension_range_bins"] = [{"tension_range_kN": 0.2, "n_cycles": 1.0}]
    router(cfg)


# --- Review point 2: range / MBL must keep its precision ------------------------

def _underflow_case(cfg, rng):
    """Intercept 1, slope 0.5, MBL 1e24, 1e160 cycles, dff 40.

    True ratio 7e-324: D = 1e160 x sqrt(7e-324) = 0.026458, margin
    1 / (40 x 0.026458) = 2.5 / sqrt(7) = 0.9449, a fail. The float ratio is
    2^-1074 = 4.94e-324 and gave margin 1.1247, a pass. Creep margin 1e6 / 1
    and compression margin (2e23 / 1e24) / 0.1 = 2 keep fatigue governing.
    """
    settings = cfg[MODULE]
    settings.update(design_life_years=1.0, dff=40.0, creep_safety_factor=1.0)
    settings["tn_curve"] = {"intercept": 1.0, "slope": 0.5, "mean_load_knockdown": 0.0}
    settings["creep"] = {"reference_life_years": 1e6, "load_ratio_ref": 0.5,
                         "decades_per_load_ratio": 1.0}
    line = _line(cfg)
    line.update(MBL_kN=1e24, mean_tension_kN=5e23, min_tension_kN=2e23)
    line["tension_range_bins"] = [{"tension_range_kN": rng, "n_cycles": 1e160}]


def test_subnormal_range_ratio_is_refused(cfg):
    _underflow_case(cfg, 7e-300)
    with pytest.raises(ValueError, match="test-line tension_range_kN bin 0 .*normalised"):
        router(cfg)


def test_smallest_normal_range_ratio_is_accepted(cfg):
    """MBL 1, range 2.2250738585072014e-308 = sys.float_info.min: on the edge."""
    _underflow_case(cfg, sys.float_info.min)
    line = _line(cfg)
    line.update(MBL_kN=1.0, mean_tension_kN=0.5, min_tension_kN=0.2)
    line["tension_range_bins"][0]["n_cycles"] = 1.0
    row = router(cfg)[MODULE]["lines"][0]
    # D = 1 x sqrt(2^-1022) = 2^-511; margin = 1 / (40 x 2^-511).
    assert math.isclose(row["total_damage"], 2.0**-511, rel_tol=1e-12)


# --- Item 2: the summary echoes every model value and its origin ----------------

def test_summary_echoes_every_model_value(cfg):
    out = router(deepcopy(cfg))[MODULE]
    assert out["creep_safety_factor"] == 2.0
    assert out["creep"] == {"reference_life_years": 20.0, "load_ratio_ref": 0.5,
                            "decades_per_load_ratio": 2.0}
    assert out["min_ratio_allow"] == 0.1
    assert out["tn_curve"] == {"intercept": 8.0, "slope": 2.0, "mean_load_knockdown": 0.0}
    assert out["lines"][0]["tn_curve_source"] == "global"
    assert out["lines"][0]["creep_source"] == "global"


def test_line_models_are_marked_as_line(cfg):
    line = _line(cfg)
    line["tn_curve"] = {"intercept": 8.0, "slope": 2.0, "mean_load_knockdown": 0.0}
    line["creep"] = {"reference_life_years": 20.0, "load_ratio_ref": 0.5,
                     "decades_per_load_ratio": 2.0}
    summary = router(cfg)[MODULE]["lines"][0]
    assert summary["tn_curve_source"] == "line"
    assert summary["creep_source"] == "line"


@pytest.mark.parametrize("key, value", [
    ("dff", 0.5), ("creep_safety_factor", 0.5),
])
def test_refuse_invalid_factor(cfg, key, value):
    cfg[MODULE][key] = value
    with pytest.raises(ValueError, match=key):
        router(cfg)


@pytest.mark.parametrize("model, field, percent", [
    ("creep", "load_ratio_ref", 25), ("min_tension", "min_ratio_allow", 10),
])
def test_fraction_cannot_exceed_one(cfg, model, field, percent):
    cfg[MODULE][model][field] = percent
    with pytest.raises(ValueError, match=field):
        router(cfg)


def test_refuse_misspelled_line_model(cfg):
    _line(cfg)["crep"] = dict(cfg[MODULE]["creep"], load_ratio_ref=0.25)
    with pytest.raises(ValueError, match="crep"):
        router(cfg)


def test_failed_summary_publication_restores_both_csvs(cfg, monkeypatch):
    from pathlib import Path
    import os

    result = router(deepcopy(cfg))[MODULE]
    paths = [Path(result[k]) for k in ("results_csv", "summary_csv")]
    previous = [p.read_bytes() for p in paths]
    replace = os.replace

    def deny_summary(source, target):
        if Path(target) == paths[1]:
            raise PermissionError("summary locked")
        replace(source, target)

    monkeypatch.setattr(os, "replace", deny_summary)
    _line(cfg)["tension_range_bins"][0]["n_cycles"] = 1200
    with pytest.raises(PermissionError):
        router(cfg)
    assert [p.read_bytes() for p in paths] == previous


def test_failed_restore_keeps_previous_detail_and_names_it(cfg, monkeypatch):
    import errno
    from pathlib import Path
    import os
    from digitalmodel.synthetic_rope_mooring_fatigue import workflow

    result = router(deepcopy(cfg))[MODULE]
    paths = [Path(result[k]) for k in ("results_csv", "summary_csv")]
    previous = [p.read_bytes() for p in paths]
    replace = os.replace

    def no_space(*args, **kwargs):
        raise OSError(errno.ENOSPC, "No space left on device")

    def deny(source, target):
        if Path(target) == paths[1]:
            # Once publication has failed, recovery cannot create a new file.
            monkeypatch.setattr(workflow, "mkstemp", no_space)
            raise PermissionError("summary locked")
        if Path(target) == paths[0] and Path(source).name != paths[0].name:
            raise PermissionError("locked")
        replace(source, target)

    monkeypatch.setattr(os, "replace", deny)
    _line(cfg)["tension_range_bins"][0]["n_cycles"] = 1200
    with pytest.raises(OSError, match="previous detail table is kept at") as caught:
        router(cfg)
    kept = list(paths[0].parent.glob(paths[0].name + ".previous-*.csv"))
    assert len(kept) == 1 and str(kept[0]) in str(caught.value)
    assert kept[0].read_bytes() == previous[0]
    assert paths[1].read_bytes() == previous[1]


def test_no_space_for_backup_leaves_both_csvs_untouched(cfg, monkeypatch):
    import errno
    from pathlib import Path
    from digitalmodel.synthetic_rope_mooring_fatigue import workflow

    result = router(deepcopy(cfg))[MODULE]
    paths = [Path(result[k]) for k in ("results_csv", "summary_csv")]
    previous = [p.read_bytes() for p in paths]

    def no_space(*args, **kwargs):
        raise OSError(errno.ENOSPC, "No space left on device")

    monkeypatch.setattr(workflow, "mkstemp", no_space)
    _line(cfg)["tension_range_bins"][0]["n_cycles"] = 1200
    with pytest.raises(OSError) as caught:
        router(cfg)
    assert caught.value.errno == errno.ENOSPC
    assert [p.read_bytes() for p in paths] == previous
