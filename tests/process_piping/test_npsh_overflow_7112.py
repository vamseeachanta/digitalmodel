"""npsh refuses overflow with ValueError instead of OverflowError or inf (#7112, F11)."""

import pytest

from digitalmodel.process_piping.npsh import check_suction, npsh_available, total_dynamic_head

SUCTION = dict(surface_pressure_pa_abs=101325.0, vapour_pressure_pa_abs=2339.0,
               density_kg_m3=998.0, surface_height_m=2.0, suction_loss_m=0.5)
CHECK = dict(npshr_m=3.0, required_ratio=1.1, required_ratio_basis="synthetic test margin")
TDH = dict(source_pressure_pa=0.0, destination_pressure_pa=5.0e5, density_kg_m3=1000.0,
           source_elevation_m=0.0, destination_elevation_m=20.0,
           suction_loss_m=1.0, discharge_loss_m=3.0)


@pytest.mark.parametrize("key", sorted(SUCTION))
def test_npsha_integer_too_large_for_a_float_is_a_value_error(key):
    # F11: surface_height_m=10**400 raised OverflowError: int too large to convert to float.
    with pytest.raises(ValueError, match=key):
        npsh_available(**{**SUCTION, key: 10**400})


@pytest.mark.parametrize("key", sorted(TDH))
def test_tdh_integer_too_large_for_a_float_is_a_value_error(key):
    # F11: an elevation or pressure of 10**400 raised OverflowError.
    with pytest.raises(ValueError, match=key):
        total_dynamic_head(**{**TDH, key: 10**400})


def test_npsha_overflow_is_refused():
    # F11: a 1e-305 kg/m3 density returned NPSHa = inf.
    with pytest.raises(ValueError, match="overflow"):
        npsh_available(**{**SUCTION, "density_kg_m3": 1e-305})


def test_check_suction_overflow_is_refused():
    # F11: the same input raised OverflowError: cannot convert Infinity to integer ratio.
    with pytest.raises(ValueError, match="overflow"):
        check_suction(**{**SUCTION, "density_kg_m3": 1e-305}, **CHECK)


@pytest.mark.parametrize("change", [
    {"density_kg_m3": 1e-320},  # pressure head inf; TDH was returned as inf
    {"destination_velocity_m_s": 1e200},  # v**2 raised OverflowError (34, 'Numerical result out of range')
    {"destination_velocity_m_s": 1e200, "source_velocity_m_s": 1e200},
])
def test_tdh_overflow_is_refused(change):
    with pytest.raises(ValueError, match="overflow"):
        total_dynamic_head(**{**TDH, **change})


def test_ordinary_values_are_unchanged():
    # Hand values: NPSHa = (101325 - 2339)/(998 x 9.80665) + 2.0 - 0.5;
    # TDH = 5e5/(1000 x 9.80665) + 20 + 1 + 3.
    g = 9.80665
    assert npsh_available(**SUCTION) == pytest.approx((101325.0 - 2339.0) / (998.0 * g) + 1.5, rel=1e-12)
    assert check_suction(**SUCTION, **CHECK).acceptable is True
    assert total_dynamic_head(**TDH).tdh_m == pytest.approx(5.0e5 / (1000.0 * g) + 24.0, rel=1e-12)
