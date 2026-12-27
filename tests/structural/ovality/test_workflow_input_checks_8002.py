"""Fix F1 of the ovality module report (#8002): router refuses non-number inputs.

On the reviewed revision ``router`` read NaN, infinity and booleans through
``float()`` without a finiteness check, so a NaN nominal diameter or allowable
produced a CSV row and a verdict.
"""
import math

import pytest

from digitalmodel.structural.ovality.workflow import router


def _cfg(tmp_path, **settings):
    return {"_config_dir_path": str(tmp_path), "basename": "case",
            "pipe_ovality": {"output_dir": "out", **settings}}


@pytest.mark.parametrize("settings", [
    {"nominal_OD": math.nan, "max_OD": 1.0, "min_OD": 0.9},
    {"nominal_OD": math.inf, "max_OD": 1.0, "min_OD": 0.9},
    {"nominal_OD": True, "max_OD": 1.0, "min_OD": 0.9},
    {"nominal_OD": "0.3", "max_OD": 1.0, "min_OD": 0.9},
    {"nominal_OD": 1.0, "max_OD": math.inf, "min_OD": 0.9},
    {"nominal_OD": 1.0, "max_OD": 1.0, "min_OD": math.nan},
    {"nominal_OD": 1.0, "max_OD": 1.0, "min_OD": 0.9, "allowable": math.nan},
    {"nominal_OD": 1.0, "max_OD": 1.0, "min_OD": 0.9, "allowable": math.inf},
    {"nominal_OD": 1.0, "ovality_fraction": math.nan},
    {"nominal_OD": 1.0, "ovality_fraction": math.inf},
    {"nominal_OD": 1.0, "ovality_fraction": False},
    {"nominal_OD": 10**400, "ovality_fraction": 0.01},
], ids=lambda s: ",".join(f"{k}={v!r}"[:24] for k, v in s.items() if k != "output_dir"))
def test_non_number_input_is_refused_and_writes_nothing(tmp_path, settings):
    with pytest.raises(ValueError, match="pipe_ovality .* must be a finite number"):
        router(_cfg(tmp_path, **settings))
    assert not (tmp_path / "out").exists()


def test_fraction_of_two_or_more_is_refused(tmp_path):
    # min_OD = D (1 - O/2) is zero or negative for O >= 2.
    with pytest.raises(ValueError, match="less than 2"):
        router(_cfg(tmp_path, nominal_OD=1.0, ovality_fraction=2.0))


def test_valid_inputs_still_give_the_hand_value(tmp_path):
    out = router(_cfg(tmp_path, nominal_OD=0.32385, max_OD=0.325, min_OD=0.3227, allowable=0.03))
    assert out["pipe_ovality"]["out_of_roundness"] == pytest.approx(0.0023 / 0.32385, rel=1e-12)
    assert out["pipe_ovality"]["passes"] is True
