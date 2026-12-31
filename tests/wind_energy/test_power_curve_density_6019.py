"""PowerCurve.at_density below the reference table (issue #6019).

Site power at V equals reference power at V_eq = V (rho / rho_ref)^(1/3)
(IEC 61400-12-1 normalisation). For rho < rho_ref the first table point maps
below the reference table, where the reference power is zero.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.wind_energy.power_curve import PowerCurve


@pytest.fixture()
def generic():
    return PowerCurve.generic(5000, 126, 90)  # Cp 0.45, rho_ref 1.225, cut-in 3 m/s


# factor (1.1 / 1.225)^(1/3) = 0.964759060; site cut-in 3 / 0.964759060 = 3.110 m/s
FACTOR_11 = (1.1 / 1.225) ** (1.0 / 3.0)


def test_table_starts_at_site_cut_in(generic):
    assert generic.power_kw[0] == pytest.approx(92.79, abs=0.01)  # reference value
    site = generic.at_density(1.1)
    assert site.wind_speed[0] == pytest.approx(3.110, abs=0.001)
    # at the site cut-in V_eq is 3 m/s, so the power is the reference 92.79 kW
    assert site.power_kw[0] == pytest.approx(92.79, abs=0.01)
    assert site.cut_in == pytest.approx(3.110, abs=0.001)


def test_returned_curve_is_zero_below_site_cut_in(generic):
    # second reader, round 2: 3.05 m/s maps to V_eq 2.942515 m/s, below the table
    site = generic.at_density(1.1)
    assert generic.power(3.05 * FACTOR_11) == 0.0
    assert site.power(3.0) == 0.0
    assert site.power(3.05) == 0.0
    assert site.power(3.109) == 0.0
    assert site.aep_mwh_from_series([3.05]) == 0.0


def test_returned_curve_positive_just_above_site_cut_in(generic):
    site = generic.at_density(1.1)
    # 3.11 m/s: V_eq 3.000401, reference 92.7926 + 0.000401 x 100.74 kW/(m/s) = 92.833 kW
    assert site.power(3.11) == pytest.approx(92.833, abs=0.001)
    # 3.2 m/s, inside the old 3.0-3.25 gap: V_eq 3.087229 gives 101.580 kW
    assert site.power(3.2) == pytest.approx(101.580, abs=0.001)


def test_returned_curve_matches_reference_at_equivalent_speed(generic):
    site = generic.at_density(1.1)
    u = np.linspace(0.0, 25.0, 5001)
    u = u[np.abs(u - site.wind_speed[0]) > 1e-6]
    np.testing.assert_allclose(site.power(u), generic.power(u * FACTOR_11), atol=1e-9)


def test_controls_unchanged(generic):
    site = generic.at_density(1.1)
    assert site.power(8.0) == pytest.approx(1580.62, abs=0.01)  # V_eq 7.718072
    assert site.power(11.5) == pytest.approx(4695.22, abs=0.01)  # V_eq 11.094729
    assert site.power_kw.max() <= 5000.0


def test_reference_density_is_identity(generic):
    same = generic.at_density(1.225)
    np.testing.assert_allclose(same.wind_speed, generic.wind_speed)
    np.testing.assert_allclose(same.power_kw, generic.power_kw)


@pytest.mark.parametrize("rho", [np.float32(1.1), np.int32(1), 1])
def test_numpy_and_integer_density(generic, rho):
    site = generic.at_density(rho)
    assert site.power(3.0) == 0.0  # V_eq 2.894277 (1.1) or 2.803771 (1) m/s
    assert site.wind_speed[0] > 3.0
    assert np.all(np.isfinite(site.power_kw))


@pytest.mark.parametrize("rho", [math.nan, math.inf, 0.0, -1.1])
def test_invalid_density_raises(generic, rho):
    with pytest.raises(ValueError, match="density"):
        generic.at_density(rho)


def test_density_too_low_to_reach_cut_in_raises(generic):
    # cut-in 3 / factor > 25 m/s needs factor < 0.12, rho < 1.225 x 0.12^3 = 0.0021
    with pytest.raises(ValueError, match="density"):
        generic.at_density(0.001)


def test_nan_speed_gives_zero_power(generic):
    site = generic.at_density(1.1)
    assert np.all(site.power(np.array([np.nan, np.inf, 3.05])) == 0.0)


# --- after-merge read of #6164 -------------------------------------------------
# Reference curve: P = min(5000, 3.436762955 V^3) kW, with
# 0.5 x 1.225 x pi x 63^2 x 0.45 / 1000 = 3.436762955 kW/(m/s)^3.
# Above rated Ct = 0.8 (U_r / U)^3 with U_r^3 = 5000 / 3.436762955 = 1454.85 (m/s)^3,
# so Ct(25) = 0.8 x 1454.85 / 15625 = 0.074488699.
CT_25 = 0.074488699


def test_cut_out_kept_when_mapped_point_rounds_just_below_it(generic):
    # factor 0.9900000000277633: the mapped 24.75 m/s point lands 7.011e-10 m/s
    # below 25; the site table must still end at the exact cut-out.
    rho = 1.1886162751
    site = generic.at_density(rho)
    assert site.cut_out == 25.0
    # V_eq = 25 x 0.99 = 24.750000000694 m/s, above rated, so 5000 kW
    assert site.power(25.0) == pytest.approx(5000.0, abs=1e-6)
    assert site.thrust_coefficient(25.0) == pytest.approx(CT_25, abs=1e-9)
    # one record at rated: 5000 kW x 8760 h / 1000 = 43800 MWh
    assert site.aep_mwh_from_series([25.0]) == pytest.approx(43800.0, abs=1e-6)


def test_density_limit_keeps_both_endpoints(generic):
    # site cut-in reaches cut-out at rho = 1.225 x (3 / 25)^3 = 0.0021168 kg/m3;
    # in floating point the cut-in is 24.999999999999996 m/s, just below 25.
    site = generic.at_density(0.0021168)
    assert site.cut_out == 25.0
    # V_eq = 25 x 0.12 = 3 m/s, so the reference power 3.436762955 x 27 = 92.792600 kW
    assert site.power(25.0) == pytest.approx(92.792600, abs=1e-6)
    assert site.thrust_coefficient(25.0) == pytest.approx(CT_25, abs=1e-9)


@pytest.mark.parametrize("rho", list(np.linspace(0.0022, 1.225, 409)) + [1.1886162751])
def test_endpoints_exact_over_density_sweep(generic, rho):
    # for rho <= rho_ref every site speed maps inside the reference table, so the
    # site power at cut-out equals the reference power at the equivalent speed
    site = generic.at_density(rho)
    factor = (rho / generic.rho_ref) ** (1.0 / 3.0)
    assert site.cut_out == generic.cut_out
    assert np.all(np.diff(site.wind_speed) > 0.0)
    assert site.power(25.0) == pytest.approx(float(generic.power(25.0 * factor)), abs=1e-6)
    assert site.thrust_coefficient(25.0) == pytest.approx(CT_25, abs=1e-9)


@pytest.mark.parametrize("rho", [np.int64(1), np.float64(1.1886162751), np.float32(1.1)])
def test_numpy_scalar_density_keeps_cut_out(generic, rho):
    assert generic.at_density(rho).cut_out == 25.0


def test_high_density_keeps_actual_speed_cut_out(generic):
    # Documented bound: for rho > rho_ref the site table still ends at the actual
    # cut-out, 25 m/s. At 1.3 kg/m3, 24.8 m/s has V_eq 24.8 (1.3/1.225)^(1/3) =
    # 25.296131 m/s, beyond the reference table, where the reference gives zero;
    # the site curve keeps rated power there.
    site = generic.at_density(1.3)
    v_eq = 24.8 * (1.3 / 1.225) ** (1.0 / 3.0)
    assert v_eq == pytest.approx(25.296131, abs=1e-6)
    assert generic.power(v_eq) == 0.0
    assert site.power(24.8) == pytest.approx(5000.0, abs=1e-9)
    assert site.cut_out == 25.0


@pytest.mark.parametrize("series", [[], [np.nan], [np.nan, np.inf, -np.inf]])
def test_series_with_no_finite_record_raises(generic, series):
    # a fully missing speed column has no mean; refuse it instead of NaN
    with pytest.raises(ValueError, match="finite"):
        generic.aep_mwh_from_series(np.array(series, dtype=float))


def test_csv_missing_column_raises(tmp_path):
    path = tmp_path / "no_ct.csv"
    path.write_text("wind_speed_ms,power_kw\n3,100\n4,200\n", encoding="utf-8")
    with pytest.raises((KeyError, ValueError), match="ct"):
        PowerCurve.from_csv(path, 126.0, 90.0)
