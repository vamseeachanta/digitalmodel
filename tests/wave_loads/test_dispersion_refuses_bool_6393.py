"""#6393: dispersion solvers refuse a boolean instead of reading it as 0 or 1.

The capytaine screening solver, motion_forecast.reconstruct.wavenumber and
wave_loads.theory.apparent_period already refuse booleans on main (#6578,
#6559, #6554) and are tested there.
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.capytaine.screening import finite_depth_wave_number
from digitalmodel.hydrodynamics.diffraction.long_wave_limits import wavenumber as lwl_wavenumber
from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
    wave_number as fs_wave_number,
)
from digitalmodel.solvers.openfoam.validation.wave_tank import dispersion_wavenumber
from digitalmodel.wind_energy.waves import wave_number as wind_wave_number

CALLS = {
    "long_wave_limits omega": lambda b: lwl_wavenumber(b, 10.0),
    "long_wave_limits depth": lambda b: lwl_wavenumber(1.0, b),
    "long_wave_limits gravity": lambda b: lwl_wavenumber(1.0, 10.0, b),
    "wind_energy period": lambda b: wind_wave_number(b, 10.0),
    "openfoam period": lambda b: dispersion_wavenumber(b, 10.0),
    "openfoam depth": lambda b: dispersion_wavenumber(10.0, b),
    "forward_speed depth": lambda b: fs_wave_number(np.array([1.0]), b),
    "forward_speed g": lambda b: fs_wave_number(np.array([1.0]), 10.0, b),
}


@pytest.mark.parametrize("flag", [True, False, np.bool_(True)], ids=["true", "false", "numpy_bool"])
@pytest.mark.parametrize("name", sorted(CALLS))
def test_boolean_refused(name, flag):
    with pytest.raises(ValueError, match="not a boolean"):
        CALLS[name](flag)


def test_numbers_still_accepted_and_unchanged():
    # T 10 s, h 50 m: k 0.041541 1/m, the worked case of #5056 (g 9.80665).
    omega = 2.0 * math.pi / 10.0
    assert lwl_wavenumber(np.float32(omega), np.int32(50)) == pytest.approx(0.041541, abs=1e-6)
    assert lwl_wavenumber(omega, math.inf) == pytest.approx(omega**2 / 9.80665)
    assert wind_wave_number(np.int32(10), 50.0) == pytest.approx(0.041541, abs=1e-6)
    # g 9.81 variants agree with the capytaine solver.
    k_cs = finite_depth_wave_number(10.0, 50.0, 9.81)
    assert dispersion_wavenumber(np.int32(10), np.int32(50)) == pytest.approx(k_cs, rel=1e-9)
    assert float(fs_wave_number(np.array([omega]), np.int32(50))[0]) == pytest.approx(k_cs, rel=1e-8)
