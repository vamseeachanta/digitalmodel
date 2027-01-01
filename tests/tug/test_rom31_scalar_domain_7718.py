"""Input domain and table edges of the ROM 3.1-99 tug helpers (issue 7718).

Every numeric input is a finite real scalar: a Python or NumPy integer or float,
also inside a 0-d array (checked with ``digitalmodel.common.validate``).
Booleans, text, None, complex, datetime and timedelta values, masked and
multi-element arrays are refused with ValueError naming the input. A value on
a table edge, built from decimal inputs the way a caller builds it, counts as
on the edge (``digitalmodel.common.limits.within_limit``, 1e-9 relative).
Comparators are the same call with plain floats, or the printed edge rows.
"""

import datetime

import numpy as np
import pytest

from digitalmodel.tug import rom31_beam_coefficients as rom
from digitalmodel.tug.rom31_bollard_pull import bollard_pull_from_brake_power

KW_PER_CV = 0.73549875  # 75 kgf m/s, as callers convert CV to kW
SHIP = dict(wind_lateral_area_m2=3000.0, ship_length_overall_m=210.0, superstructure="aft",
            loading="full_load", current_transverse_factor=2.0,
            length_between_perpendiculars_m=200.0, beam_m=32.0, draft_m=12.0)
CASES = {  # function, plain-float inputs, the input probed (its value is an integer)
    "depth": (rom.current_transverse_factor, dict(water_depth_m=24.0, draft_m=12.0), "water_depth_m"),
    "wind": (rom.beam_wind_force_t, dict(wind_speed_m_s=20.0, lateral_area_m2=3000.0), "wind_speed_m_s"),
    "current": (rom.beam_current_force_t, dict(current_speed_m_s=1.0, length_between_perpendiculars_m=200.0,
                beam_m=32.0, draft_m=12.0, transverse_factor=2.0), "transverse_factor"),
    "beam": (rom.beam_coefficients, SHIP, "draft_m"),
    "power": (bollard_pull_from_brake_power, dict(brake_power_kw=1500.0, propeller="schottel"),
              "brake_power_kw"),
}
NUMPY_FORMS = [np.int32, np.int64, np.uint16, np.float32, np.float64, lambda v: np.array(v)]
BAD = [np.bool_(True), True, None, "12", b"12", complex(12, 0), np.complex128(12),
       np.timedelta64(12, "s"), datetime.timedelta(seconds=12), datetime.datetime(2026, 1, 12),
       np.ma.masked_array(12.0, mask=True), np.array([12.0, 12.0]), np.array([12.0]),
       float("nan"), np.float32("nan"), float("inf"), 10**400]


@pytest.mark.parametrize("case", sorted(CASES))
@pytest.mark.parametrize("form", NUMPY_FORMS)
def test_numpy_scalars_give_the_plain_float_result(case, form):
    fn, kw, name = CASES[case]
    assert fn(**{**kw, name: form(int(kw[name]))}) == fn(**kw)


@pytest.mark.parametrize("case", sorted(CASES))
@pytest.mark.parametrize("bad", BAD, ids=lambda v: type(v).__name__)
def test_non_real_inputs_are_refused_naming_the_input(case, bad):
    fn, kw, name = CASES[case]
    with pytest.raises(ValueError, match=rf"\b{name} must"):
        fn(**{**kw, name: bad})


@pytest.mark.parametrize("case, name", [("wind", "wind_speed_m_s"), ("current", "current_speed_m_s"),
                                        ("power", "brake_power_kw"), ("beam", "beam_m")])
def test_overflow_is_a_value_error_not_an_inf(case, name):
    fn, kw, _ = CASES[case]
    with pytest.raises(ValueError, match="not finite"):
        fn(**{**kw, name: 1e308, **({"draft_m": 1e-300} if case == "beam" else {})})


@pytest.mark.parametrize("depth, draft, expected", [
    (0.36, 0.1 * 3, 5.46),             # 1.1999999999999997: the 1.2 row
    (2.1, 0.3, 1.06),                  # 7.000000000000001: the assumed 7.0 endpoint
    (0.7 * 3, 0.3, 1.06),              # 6.999999999999999
])
def test_depth_ratio_on_a_graph_end_uses_that_row(depth, draft, expected):
    out = rom.current_transverse_factor(water_depth_m=depth, draft_m=draft)
    assert out["status"] == "assumed"
    assert out["value"] == pytest.approx(expected, rel=1e-6)
    assert out["uncertainty"] == (0.06 if expected == 1.06 else 0.10)


def test_depth_equal_to_the_draft_by_rounding_is_not_refused():
    out = rom.current_transverse_factor(water_depth_m=0.3, draft_m=0.1 * 3)  # ratio 0.9999999999999999
    assert out["status"] == "not established"


@pytest.mark.parametrize("kw", [
    dict(wind_form_factor=2.47 / 1.9),                 # 1.3000000000000003
    dict(wind_form_factor=0.3 / (0.1 * 3)),            # 0.9999999999999998
    dict(current_transverse_factor=0.3 / (0.1 * 3)),   # 0.9999999999999998
    dict(current_transverse_factor=6.0), dict(wind_form_factor=1.3),
])
def test_form_factors_on_the_table_limits_are_accepted(kw):
    assert rom.beam_coefficients(**{**SHIP, **kw})["holding_load_factor"] == 1.25


@pytest.mark.parametrize("kw", [dict(wind_form_factor=1.3 * (1 + 1e-6)),
                                dict(current_transverse_factor=6.0 * (1 + 1e-6))])
def test_form_factors_past_the_limits_are_refused(kw):
    with pytest.raises(ValueError, match="within"):
        rom.beam_coefficients(**{**SHIP, **kw})


@pytest.mark.parametrize("cv, scale, band", [
    (500, 1 - 1e-12, "500-2000"), (2000, 1 + 1e-12, "500-2000"), (4000, 1 + 1e-12, "2000-4000"),
    (500, 1.0, "500-2000"), (2000, 1.0, "500-2000"), (4000, 1.0, "2000-4000"),
])
def test_power_on_a_band_edge_uses_that_band(cv, scale, band):
    out = bollard_pull_from_brake_power(brake_power_kw=cv * KW_PER_CV * scale, propeller="schottel")
    assert out["status"] == "assumed" and out["band_cv"] == band
    assert any("edge of both bands" in g for g in out["gaps"]) == (cv == 2000)


@pytest.mark.parametrize("end", [0, 1])
def test_toolkit_pull_on_a_rom_range_end_is_within_it(monkeypatch, end):
    # A toolkit factor equal to the ROM K_PF end in t/kW gives a pull on that end.
    from digitalmodel.tug import rom31_bollard_pull as rbp
    k = rbp.KPF_TABLE["schottel"]["500-2000"][end]
    monkeypatch.setitem(rbp.BP_FACTOR_T_PER_KW, rbp.Propulsion.ASD, k / rbp.W_PER_CV)
    for cv in range(500, 2001, 7):
        out = bollard_pull_from_brake_power(brake_power_kw=cv * KW_PER_CV, propeller="schottel")
        assert out["toolkit"]["within_rom_range"], cv


@pytest.mark.parametrize("cv", [500 * (1 - 1e-6), 4000 * (1 + 1e-6)])
def test_power_past_the_table_is_not_established(cv):
    out = bollard_pull_from_brake_power(brake_power_kw=cv * KW_PER_CV, propeller="schottel")
    assert out["status"] == "not established" and out["band_cv"] is None
