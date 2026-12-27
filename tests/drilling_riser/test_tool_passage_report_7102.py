"""tool_passage worked by hand for the drilling_riser module report, revision E (#7102)."""

import math

import numpy as np
import pytest

from digitalmodel.drilling_riser.tool_passage import (
    DEFAULT_MARGIN_M,
    annular_clearance_mm,
    minimum_riser_id_required,
    spacing_requirement_m,
)


def test_hand_values():
    # (480.0 - 450.0) / 2 = 15.0 mm radial.
    assert annular_clearance_mm(480.0, 450.0) == 15.0
    # 450.0 + 2 x 12.7 = 475.4 mm.
    assert minimum_riser_id_required(450.0, 12.7) == pytest.approx(475.4, abs=1e-12)
    # 1.2 + 9.0 + 1.5 (module default) = 11.7 m.
    assert DEFAULT_MARGIN_M == 1.5
    assert spacing_requirement_m(1.2, 9.0) == pytest.approx(11.7, abs=1e-12)


def test_oversize_tool_gives_negative_clearance():
    # F11 (fixed, revision V): the sign is kept; tool_passage_check compares it with a criterion.
    assert annular_clearance_mm(480.0, 490.0) == -5.0


@pytest.mark.parametrize("call", [
    lambda: minimum_riser_id_required(1.0e308, 1.0e308),
    lambda: spacing_requirement_m(1.0e308, 1.0e308, 1.0e308),
])
def test_overflow_is_refused_not_infinite(call):
    # F10: finite inputs whose sum leaves the float range returned inf.
    with pytest.raises(ValueError, match="float range"):
        call()


def test_results_are_python_floats_for_numpy_inputs():
    value = minimum_riser_id_required(np.float32(450.0), np.float32(12.5))
    assert type(value) is float and math.isfinite(value)
    # float32 inputs are widened before the sum: 3e38 + 2 x 3e38 = 9e38 mm, finite.
    wide = minimum_riser_id_required(np.float32(3.0e38), np.float32(3.0e38))
    assert type(wide) is float and wide == pytest.approx(9.0e38, rel=1e-6)
