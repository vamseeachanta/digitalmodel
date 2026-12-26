"""Code-review fixes in viv_screening found by the module report (#7121).

F1: ``InLineResponse.maximum_amplitude`` takes a range of reduced velocity
V_R = U / (f_n D). Reversed bounds gave the amplitude at the wrong end of the
range, below the true peak (DNV-RP-F105, February 2006, Figure 4-2).
F2: ``n_modes`` refused a NumPy integer, which is a valid count (#6234).
"""

import copy

import numpy as np
import pytest

from digitalmodel.viv_screening import in_line_f105
from digitalmodel.viv_screening.inputs import parse_inputs

CASE = {
    "viv_screening": {
        "design_life_years": 20.0,
        "dff": 3.0,
        "sn_curve": {"curve": "F1", "environment": "seawater_cp"},
        "structure": {
            "length_m": 60.0,
            "outer_diameter_m": 0.2731,
            "inner_diameter_m": 0.2287,
            "youngs_modulus_Pa": 2.07e11,
            "mass_per_length_kg_m": 180.0,
            "effective_tension_N": 0.0,
            "boundary": "pinned_pinned",
        },
        "environment": {
            "kinematic_viscosity_m2_s": 1.19e-6,
            "mass_ratio": 1.8,
            "damping_ratio": 0.01,
            "current": {"speed_m_s": 0.22},
            "exposure_fraction": 0.05,
        },
        "unit_modal_stress_MPa": 45.0,
    }
}


def test_maximum_amplitude_refuses_reversed_range():
    model = in_line_f105.build("normal", "well_defined", 1.8, 0.01)
    # Over V_R 1 to 5 the peak is A_Y,1/D, reached inside the range.
    assert model.maximum_amplitude(1.0, 5.0) == pytest.approx(model.a_1, rel=1e-12)
    with pytest.raises(ValueError, match="v_r_low"):
        model.maximum_amplitude(5.0, 1.0)


@pytest.mark.parametrize("bad", [float("nan"), float("inf")])
def test_maximum_amplitude_refuses_non_finite_bound(bad):
    model = in_line_f105.build("normal", "well_defined", 1.8, 0.01)
    with pytest.raises(ValueError, match="finite"):
        model.maximum_amplitude(1.0, bad)


@pytest.mark.parametrize("np_int", (np.int32, np.int64))
def test_n_modes_accepts_numpy_integer(np_int):
    cfg = copy.deepcopy(CASE)
    cfg["viv_screening"]["n_modes"] = np_int(4)
    settings, _, _ = parse_inputs(cfg)
    assert settings["n_modes"] == 4
    assert type(settings["n_modes"]) is int


@pytest.mark.parametrize("bad", [True, 0, 3.0, np.float64(3.0), "3"])
def test_n_modes_still_refuses_non_integer(bad):
    cfg = copy.deepcopy(CASE)
    cfg["viv_screening"]["n_modes"] = bad
    with pytest.raises(ValueError, match="n_modes"):
        parse_inputs(cfg)
