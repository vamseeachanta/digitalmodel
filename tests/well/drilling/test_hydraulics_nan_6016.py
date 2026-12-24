"""WellboreHydraulics refuses non-finite inputs (#6016).

NaN fails every comparison, so the old ``<=`` checks let it through and the
object returned NaN velocity, annular loss and ECD.
"""

import math

import numpy as np
import pytest

from digitalmodel.well.drilling.hydraulics import WellboreHydraulics

BASE = dict(
    pipe_od=5.0, pipe_id=4.276, hole_diameter=8.5, mud_weight=10.0,
    flow_rate=400.0, tvd=10000.0, plastic_viscosity=20.0, yield_point=10.0,
)


@pytest.mark.parametrize("name", sorted(BASE))
@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, np.float32("nan")])
def test_non_finite_input_refused(name, bad):
    with pytest.raises(ValueError, match=name):
        WellboreHydraulics(**{**BASE, name: bad})


def test_benchmark_nan_depth_case_refused():
    # Benchmark case hydraulics-nan-depth-refused: TVD = NaN used to give ECD = NaN.
    with pytest.raises(ValueError, match="tvd"):
        WellboreHydraulics(**{**BASE, "tvd": float("nan")}).ecd(200.0)


@pytest.mark.parametrize("name", ["pipe_od", "pipe_id", "hole_diameter"])
def test_non_positive_diameter_refused(name):
    with pytest.raises(ValueError, match=name):
        WellboreHydraulics(**{**BASE, name: 0.0})


@pytest.mark.parametrize("name", ["mud_weight", "tvd", "flow_rate"])
def test_none_and_text_refused(name):
    for bad in (None, "10"):
        with pytest.raises(TypeError, match=name):
            WellboreHydraulics(**{**BASE, name: bad})


def test_numpy_integer_inputs_accepted():
    ints = {k: np.int32(v) for k, v in BASE.items() if float(v).is_integer()}
    hyd = WellboreHydraulics(**{**BASE, **ints})
    ref = WellboreHydraulics(**BASE)
    assert isinstance(hyd.tvd, float)
    assert hyd.ecd(hyd.pressure_drop_annulus()) == pytest.approx(
        ref.ecd(ref.pressure_drop_annulus()), rel=1e-12
    )


def test_ecd_refuses_nan_annular_loss():
    hyd = WellboreHydraulics(**BASE)
    with pytest.raises(ValueError, match="annular_pressure_loss"):
        hyd.ecd(float("nan"))


def test_zero_flow_still_allowed():
    hyd = WellboreHydraulics(**{**BASE, "flow_rate": 0, "plastic_viscosity": 0, "yield_point": 0})
    assert hyd.annular_velocity() == 0.0
    assert hyd.ecd(hyd.pressure_drop_annulus()) == 10.0
