"""Wave lookup table checked against a published worked job (#5003).

Source: R. G. Dean, "Evaluation and Development of Water Wave Theories for
Engineering Application", U.S. Army Coastal Engineering Research Center,
Special Report No. 1, November 1974 (public domain; Vol. I and Vol. II on
archive.org, ids ``evaluationdevelo01dean`` and ``evaluationdevelo02dean``).
Dean's examples use L0 = 5.12 T^2 ft (Vol. I, p. 58 and 90), i.e. g = 32.17 ft/s^2
= 9.8054 m/s^2; the module uses 9.80665 m/s^2 (0.013 % apart). The checks are
dimensionless. Case 7-B is set by h/L0, so g cancels there; Example 7-a is
built from feet and seconds, so g enters at the 0.013 % level and moves no
checked value.

Dimensionless values (Dean Vol. I, Tables D and E; ``lookup.dean_scales``):
    F_D' = F_D / (rho Cd D (H/T)^2 h / 2)      M_D' = M_D / (rho Cd D (H/T)^2 h^2 / 2)
    F_I' = F_I / (rho Cm pi D^2 (H/T^2) h / 4)  M_I' = M_I / (rho Cm pi D^2 (H/T^2) h^2 / 4)

Example 7-a (Vol. I, p. 90-93): H = 44 ft, T = 10 s, h = 160 ft
(h/L0 = 0.313, H/L0 = 0.0859). "Fp from the actual [stream-function]
solution was found to be 5.04"; Dean's interpolation from his tables gave 5.21
(0.744 x 4.90 + 0.256 x 6.10 = 5.207, "about 3.4 percent" above 5.04).

Case 7-B (Vol. II, p. 341-352): h/L0 = 0.2, H = 0.5 H_b. The tables do not
print H/L0; H/L0 = 0.06247 is the height whose stream-function crest gives
Dean's eta/H = 0.593 at theta = 0. Surface rows at theta = 0: F_D' 8.601,
M_D' 6.988; Table XI L/L0 = 0.931. Inertia (Tables VI, VIII) by theta (deg):
    theta   10     20     30     50      75      100     "130"
    F_I'  3.679  6.995  9.696  12.959  13.607  11.767  6.360
    M_I'  2.691  5.018  6.753  8.352   7.879   6.183   2.998
The column printed "130.0" matches theta = 140 deg in every row (eta/H -0.345,
F_I', M_I' and the S/h rows); it is treated as a label error in the print.

Example 1 (Vol. I, p. 58-71): h = 41 ft, H = 31.78 ft, T = 20 s, a breaking
wave (H/h = 0.775). The order-18 solver does not converge there, so the
generator writes "no convergence" rather than a load.
"""

from __future__ import annotations

import csv
import datetime
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.wave_loads import lookup
from digitalmodel.wave_loads.theory import G, StreamFunctionWave

FT = 0.3048
RHO = 1025.0
CSV_PATH = Path(__file__).resolve().parents[2] / "docs" / "domains" / "wave" / "wave-unit-member-lookup.csv"

L0_10S = G * 10.0**2 / (2.0 * math.pi)
CASE_7B = {"height": 0.06247 * L0_10S, "period": 10.0, "depth": 0.2 * L0_10S}
DEAN_7B_INERTIA = {10: (3.679, 2.691), 20: (6.995, 5.018), 30: (9.696, 6.753), 50: (12.959, 8.352),
                   75: (13.607, 7.879), 100: (11.767, 6.183), 140: (6.360, 2.998)}


def _dimensionless(row: dict[str, str], h: float, t: float, d: float) -> dict[str, float]:
    scales = lookup.dean_scales(h, t, d)
    return {k: float(row[k]) / v for k, v in scales.items()}


def _inertia_total_acceleration(wave: StreamFunctionWave, theta: float, key: str = "Dudt") -> tuple[float, float]:
    """Dean's inertia force and moment (Du/Dt), dimensionless, at phase ``theta``.

    ``key="dudt"`` gives the same integral with the local acceleration du/dt.
    """
    x, w = np.polynomial.legendre.leggauss(64)
    d = wave.depth
    top = wave.top(theta)
    half = 0.5 * (top + d)
    z = half * x + 0.5 * (top - d)
    f = RHO * math.pi / 4.0 * wave.kinematics_full(theta, z)[key]
    scales = lookup.dean_scales(wave.height, wave.period, d)
    return (half * np.sum(w * f) / 1e3 / scales["inertia_shear_kN"],
            half * np.sum(w * f * (z + d)) / 1e3 / scales["inertia_otm_kNm"])


def test_dean_scales_hand_values():
    # H 2 m, T 10 s, h 50 m: 1025 x 0.04 x 50 / 2 = 1025 N; 1025 pi 0.02 x 50 / 4 = 805.033 N.
    s = lookup.dean_scales(2.0, 10.0, 50.0)
    assert s["drag_shear_kN"] == pytest.approx(1.025, rel=1e-12)
    assert s["drag_otm_kNm"] == pytest.approx(51.25, rel=1e-12)
    assert s["inertia_shear_kN"] == pytest.approx(0.8050331, rel=1e-6)
    assert s["inertia_otm_kNm"] == pytest.approx(40.251658, rel=1e-6)
    assert lookup.dean_scales(np.int32(2), np.int64(10), np.int32(50)) == s


@pytest.mark.parametrize("bad", [True, np.bool_(True), None, "2", 2 + 0j, float("nan"), float("inf"), 0.0, -1.0,
                                 np.ma.masked, np.timedelta64(1, "s"), datetime.timedelta(1),
                                 datetime.datetime(2026, 1, 1)])
@pytest.mark.parametrize("arg", range(4))
def test_dean_scales_refuses_bad_inputs(bad, arg):
    args = [2.0, 10.0, 50.0, RHO]
    args[arg] = bad
    with pytest.raises((TypeError, ValueError)):
        lookup.dean_scales(*args)


def test_example_7a_generator_reproduces_dean_stream_function():
    h, t, d = 44 * FT, 10.0, 160 * FT
    row = lookup.build_row(h, t, d)
    assert row["method"] == "stream_function"
    assert _dimensionless(row, h, t, d)["drag_shear_kN"] == pytest.approx(5.04, rel=2e-3)


def test_committed_table_interpolated_to_example_7a():
    """Rows H 10 and 15 m, T 10 s, d 50 m (h/L0 = 0.320), linear in H to H/L0 = 0.0859.

    Gives F_D' = 4.890, 3.0 % below Dean's 5.04; Dean's own interpolation was 3.4 % above.
    """
    with open(CSV_PATH, newline="", encoding="utf-8") as fh:
        rows = {(r["height_m"], r["period_s"], r["depth_m"]): r for r in csv.DictReader(fh)}
    fd = {hh: _dimensionless(rows[(str(hh), "10", "50")], hh, 10.0, 50.0)["drag_shear_kN"] for hh in (10, 15)}
    h_design = 0.0859 * L0_10S
    value = fd[10] + (fd[15] - fd[10]) * (h_design - 10.0) / 5.0
    assert value == pytest.approx(4.890, abs=2e-3)
    assert abs(value / 5.04 - 1.0) < 0.05


def test_case_7b_drag_and_wavelength_match_dean():
    row = lookup.build_row(*CASE_7B.values())
    wave = StreamFunctionWave(**CASE_7B)
    assert wave.top(0.0) / CASE_7B["height"] == pytest.approx(0.593, abs=1e-3)
    assert float(row["wavelength_m"]) / L0_10S == pytest.approx(0.931, abs=1e-3)
    nd = _dimensionless(row, *CASE_7B.values())
    assert nd["drag_shear_kN"] == pytest.approx(8.601, rel=1e-3)
    assert nd["drag_otm_kNm"] == pytest.approx(6.988, rel=1e-3)


@pytest.mark.parametrize("deg", sorted(DEAN_7B_INERTIA))
def test_case_7b_inertia_matches_dean_with_total_acceleration(deg):
    wave = StreamFunctionWave(**CASE_7B)
    f, m = _inertia_total_acceleration(wave, math.radians(deg))
    assert f == pytest.approx(DEAN_7B_INERTIA[deg][0], rel=1e-3)
    assert m == pytest.approx(DEAN_7B_INERTIA[deg][1], rel=1e-3)


def test_case_7b_table_inertia_uses_local_acceleration():
    """The table's inertia maxima (du/dt) sit 4.8 % (force) and 5.7 % (moment) above Dean's tabulated peaks."""
    nd = _dimensionless(lookup.build_row(*CASE_7B.values()), *CASE_7B.values())
    assert nd["inertia_shear_kN"] / 13.607 == pytest.approx(1.048, abs=2e-3)
    assert nd["inertia_otm_kNm"] / 8.352 == pytest.approx(1.057, abs=2e-3)


def test_example_1_breaking_wave_is_not_tabulated():
    row = lookup.build_row(31.78 * FT, 20.0, 41 * FT)
    assert row["chart_region"] == "stream_function"
    assert row["method"] == "no convergence"
    assert row["drag_shear_kN"] == ""


@pytest.mark.parametrize("extreme", [5e-324, 1e308])
@pytest.mark.parametrize("arg", range(4))
def test_dean_scales_refuses_inputs_whose_scales_underflow_or_overflow(extreme, arg):
    # Finite positive inputs whose constants come out 0 or inf (or raise
    # ZeroDivisionError / OverflowError) are refused with ValueError.
    args = [2.0, 10.0, 50.0, RHO]
    args[arg] = extreme
    with pytest.raises(ValueError):
        lookup.dean_scales(*args)


def test_dean_scales_accepts_other_numpy_scalars():
    s = lookup.dean_scales(2.0, 10.0, 50.0)
    assert lookup.dean_scales(np.uint8(2), np.float32(10), np.int16(50), np.float64(RHO)) == s


def _peak(wave: StreamFunctionWave, key: str, lo: float, hi: float) -> tuple[float, float, float, float]:
    """Continuous force and moment peaks (0.25 deg grid on [lo, hi] deg) and their phases."""
    th = np.arange(lo, hi + 1e-9, 0.25)
    vals = np.array([_inertia_total_acceleration(wave, math.radians(t), key) for t in th])
    i, j = int(vals[:, 0].argmax()), int(vals[:, 1].argmax())
    return vals[i, 0], th[i], vals[j, 1], th[j]


def _acceleration_effect() -> tuple[float, float]:
    """Peak-to-peak du/dt over Du/Dt inertia for Case 7-B (force, moment)."""
    wave = StreamFunctionWave(**CASE_7B)
    f_tot, f_deg, m_tot, m_deg = _peak(wave, "Dudt", 45.0, 85.0)
    # Dean's sampled phases (50 and 75 deg) miss the continuous Du/Dt peaks.
    assert (f_tot, f_deg) == (pytest.approx(13.737, abs=1e-3), 67.25)
    assert (m_tot, m_deg) == (pytest.approx(8.428, abs=1e-3), 56.25)
    assert f_tot / 13.607 == pytest.approx(1.0096, abs=1e-4)
    assert m_tot / 8.352 == pytest.approx(1.0091, abs=1e-4)
    # The table's du/dt columns are the continuous du/dt peaks (0.25 deg grid within 1e-4).
    nd = _dimensionless(lookup.build_row(*CASE_7B.values()), *CASE_7B.values())
    f_loc, _, m_loc, _ = _peak(wave, "dudt", 45.0, 85.0)
    assert nd["inertia_shear_kN"] == pytest.approx(f_loc, rel=1e-4)
    assert nd["inertia_otm_kNm"] == pytest.approx(m_loc, rel=1e-4)
    return nd["inertia_shear_kN"] / f_tot, nd["inertia_otm_kNm"] / m_tot


def test_case_7b_acceleration_effect_peak_to_peak():
    """du/dt over Du/Dt, continuous peak against continuous peak: +3.8 % force, +4.8 % moment.

    14.258 / 13.737 = 1.0379 and 8.830 / 8.428 = 1.0477. Against Dean's sampled
    maxima (13.607, 8.352) the ratios are 1.048 and 1.057, about one point higher.
    """
    force, moment = _acceleration_effect()
    assert force == pytest.approx(1.038, abs=5e-4)
    assert moment == pytest.approx(1.048, abs=5e-4)


def test_published_acceleration_effect_is_peak_to_peak():
    """The changelog and README give the acceleration effect as the peak-to-peak ratio."""
    force, moment = _acceleration_effect()
    f, m = f"{(force - 1) * 100:.1f}", f"{(moment - 1) * 100:.1f}"
    root = CSV_PATH.parents[3]
    changelog = (root / "changelog.d" / "5003-wave-worked-job.md").read_text(encoding="utf-8")
    readme = " ".join((CSV_PATH.parent / "README.md").read_text(encoding="utf-8").split())
    changelog = " ".join(changelog.split())
    assert f"Du/Dt (Case 7-B peaks +{f} % force, +{m} % moment" in changelog
    assert f"{f} % (force) and {m} % (moment) above Dean's Du/Dt" in readme
    assert f"| +{f} % / +{m} % |" in readme
