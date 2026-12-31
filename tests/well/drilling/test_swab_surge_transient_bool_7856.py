"""Report finding F7 (#7856): transient_pressure refuses boolean trip speeds.

``SwabSurge.evaluate`` and ``max_safe_trip_speed`` refuse a boolean speed
through ``common.validate.finite``; ``transient_pressure`` accepted ``True``
as 1 ft/min and returned 1.475 psi for the section below.
"""

import numpy as np
import pytest

from digitalmodel.well.drilling.swab_surge import SwabSurge

SECTION = dict(
    pipe_od=5.0, pipe_id=4.0, hole_diameter=8.5, mud_weight=14.0,
    tvd=20000.0, plastic_viscosity=20.0, yield_point=15.0,
)
ACOUSTIC = dict(wave_speed_ft_s=4000.0, column_length_ft=20000.0)


@pytest.mark.parametrize("flag", [True, False, np.bool_(True)])
@pytest.mark.parametrize("position", ["initial", "final"])
def test_transient_pressure_refuses_boolean_trip_speed(flag, position):
    speeds = [flag, 0.0] if position == "initial" else [60.0, flag]
    with pytest.raises(TypeError, match="trip_speed_ft_min"):
        SwabSurge(**SECTION).transient_pressure(*speeds, **ACOUSTIC)


def test_transient_pressure_still_refuses_non_finite_and_keeps_values():
    calc = SwabSurge(**SECTION)
    with pytest.raises(ValueError, match="finite"):
        calc.transient_pressure(float("nan"), 0.0, **ACOUSTIC)
    assert calc.transient_pressure(1.0, 0.0, **ACOUSTIC) == pytest.approx(
        1.4754605943238148, rel=1e-12)
