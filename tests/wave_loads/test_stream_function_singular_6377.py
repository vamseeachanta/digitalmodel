"""Issue #6377: a singular Newton Jacobian near breaking must surface as the
documented ``RuntimeError`` ("did not converge"), not ``numpy.linalg.LinAlgError``.

Cases are the two waves named in the issue: H = 15 m, d = 20 m, T = 12 s
(H/H_b = 1.023 by ``select_theory``) and the 1 m/s following-current apparent
period T = 12.93 s (H/H_b = 0.9945, stream-function region).
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.wave_loads import lookup
from digitalmodel.wave_loads.theory import StreamFunctionWave, make_wave, select_theory


@pytest.mark.parametrize("period", [12.0, 12.93])
def test_singular_jacobian_raises_runtime_error(period):
    with pytest.raises(RuntimeError, match="did not converge"):
        make_wave("stream_function", 15.0, period, 20.0)


def test_singular_jacobian_error_is_not_linalg_error():
    with pytest.raises(RuntimeError) as info:
        StreamFunctionWave(15.0, 12.0, 20.0)
    assert not isinstance(info.value, np.linalg.LinAlgError)
    assert isinstance(info.value.__cause__, np.linalg.LinAlgError)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), 0.0, -1.0, None, True, np.True_, "2", "abc"])
def test_bad_height_refused_with_value_error(bad):
    # A convergent wave (H=2, T=10, d=50), so the ValueError comes from the input
    # check and not from a LinAlgError (a ValueError subclass) in the solver.
    with pytest.raises(ValueError, match="height must be"):
        StreamFunctionWave(bad, 10.0, 50.0)


def test_numpy_integer_inputs_accepted():
    w = StreamFunctionWave(np.int32(2), np.int32(10), np.int32(50))
    assert w.residual < 1e-8


def test_lookup_row_reports_no_convergence():
    # T = 12.93 s is in the stream-function region (H/H_b = 0.9945);
    # T = 12 s is in the breaking region (H/H_b = 1.0232) and is never solved.
    assert select_theory(15.0, 12.93, 20.0).region == "stream_function"
    row = lookup.build_row(15.0, 12.93, 20.0)
    assert row["method"] == "no convergence"
    assert row["wavelength_m"] == ""
