"""Ice-strengthened frames, Finnish-Swedish Ice Class Rules 2021 sections 4.4.2 and 4.4.3 (#619)."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.naval_architecture.ice_frames import fsicr_frame_scantlings

# Ship of the section 4.2 tests: 10 000 t, 8 000 kW, k = 8.944272 (k <= 12).


def test_transverse_bow_ia_worked_example():
    # la = s = 0.4 m -> ca = 1.0; p = 0.498328*1.0*1.0*5.6 = 2.790638 MPa; h = 0.30 m.
    # m0 = 6: mt = 7*6/(7 - 5*0.30/2.5) = 42/6.4 = 6.5625.
    # Z = 2.790638*0.4*0.30*2.5/(6.5625*235)*1e6 = 542.860 cm3   (4.7)
    # A = sqrt(3)*1.2*2.790638*0.30*0.4/(2*235)*1e4 = 14.8091 cm2 (4.8)
    r = fsicr_frame_scantlings(
        "IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4, 2.5, boundary_factor=6.0)
    assert r.pressure.ca == 1.0
    assert r.pressure.pressure_MPa == pytest.approx(2.790638, rel=1e-6)
    assert r.mt == pytest.approx(6.5625, rel=1e-12)
    assert r.section_modulus_cm3 == pytest.approx(542.860, rel=1e-6)
    assert r.shear_area_cm2 == pytest.approx(14.8091, rel=1e-5)


def test_longitudinal_midbody_ia_worked_example():
    # la = l = 2.4 m -> ca = sqrt(0.6/2.4) = 0.5; p = 0.285554*0.85*0.5*5.6 = 0.679619 MPa.
    # f4 = 1 - 0.2*0.30/0.35 = 0.828571; m = 13.3 (default).
    # Z = 0.828571*0.679619*0.30*2.4^2/(13.3*235)*1e6 = 311.329 cm3        (4.9)
    # A = sqrt(3)*0.828571*2.16*0.679619*0.30*2.4/(2*235)*1e4 = 32.2734 cm2 (4.10)
    r = fsicr_frame_scantlings("IA", "midbody", "longitudinal", 10_000.0, 8_000.0, 0.35, 2.4)
    assert r.pressure.ca == pytest.approx(0.5, rel=1e-12)
    assert r.boundary_factor == 13.3
    assert r.f4 == pytest.approx(0.828571, rel=1e-6)
    assert r.section_modulus_cm3 == pytest.approx(311.329, rel=1e-6)
    assert r.shear_area_cm2 == pytest.approx(32.2734, rel=1e-5)


@pytest.mark.parametrize("m0", [7, 6.0, 5.7, 5, np.int32(7), 0.57 * 10])
def test_table_4_7_values_accepted(m0):
    r = fsicr_frame_scantlings(
        "IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4, 2.5, boundary_factor=m0)
    assert r.mt == pytest.approx(7 * float(m0) / 6.4, rel=1e-12)


@pytest.mark.parametrize("m0", [None, 6.5, 4.0, 13.3, 0.0, -6.0, math.nan, True, "6"])
def test_transverse_needs_table_4_7_m0(m0):
    with pytest.raises((TypeError, ValueError)):
        fsicr_frame_scantlings(
            "IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4, 2.5, boundary_factor=m0)


def test_longitudinal_smaller_m_accepted_larger_refused():
    base = fsicr_frame_scantlings("IA", "midbody", "longitudinal", 10_000.0, 8_000.0, 0.35, 2.4)
    end = fsicr_frame_scantlings(
        "IA", "midbody", "longitudinal", 10_000.0, 8_000.0, 0.35, 2.4, boundary_factor=10.0)
    assert end.section_modulus_cm3 == pytest.approx(base.section_modulus_cm3 * 1.33)
    assert end.shear_area_cm2 == base.shear_area_cm2
    with pytest.raises(ValueError, match="13.3"):
        fsicr_frame_scantlings(
            "IA", "midbody", "longitudinal", 10_000.0, 8_000.0, 0.35, 2.4, boundary_factor=13.4)


def test_mt_edge_h_over_l_1_4_refused():
    # 7 - 5 h/l reaches zero at h/l = 1.4; IA h = 0.30 m, l = 0.3/1.4.
    # Built as callers would, l = 3 * 0.1 / 1.4 lands within rounding of the edge.
    with pytest.raises(ValueError, match="1.4"):
        fsicr_frame_scantlings(
            "IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4, 3 * 0.1 / 1.4, boundary_factor=6)
    r = fsicr_frame_scantlings(
        "IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4, 0.22, boundary_factor=6)
    assert r.mt > 0


def test_f4_edge_h_over_s_5_refused():
    # f4 = 1 - 0.2 h/s reaches zero at h/s = 5; IA h = 0.30 m, s = 0.06 m (= 0.3/5).
    # s = 0.05 + 0.01 gives h/s = 4.999999999999999, within rounding of the edge.
    for s in (0.06, 0.05 + 0.01):
        with pytest.raises(ValueError, match="5"):
            fsicr_frame_scantlings("IA", "bow", "longitudinal", 10_000.0, 8_000.0, s, 2.4)
    r = fsicr_frame_scantlings("IA", "bow", "longitudinal", 10_000.0, 8_000.0, 0.061, 2.4)
    assert r.f4 > 0


def test_yield_stress_scales_both_results():
    base = fsicr_frame_scantlings(
        "IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4, 2.5, boundary_factor=6)
    hts = fsicr_frame_scantlings(
        "IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4, 2.5, boundary_factor=6,
        yield_stress_MPa=355.0)
    assert hts.section_modulus_cm3 == pytest.approx(base.section_modulus_cm3 * 235 / 355)
    assert hts.shear_area_cm2 == pytest.approx(base.shear_area_cm2 * 235 / 355)


def test_numpy_integer_inputs():
    r = fsicr_frame_scantlings(
        "IA", "midbody", "longitudinal", np.int32(10_000), np.int64(8_000),
        np.float32(0.35), np.float64(2.4), yield_stress_MPa=np.int32(235))
    assert r.section_modulus_cm3 == pytest.approx(311.329, rel=1e-6)


@pytest.mark.parametrize("framing", ["diagonal", "", 1, None, True])
def test_bad_framing_refused(framing):
    with pytest.raises((TypeError, ValueError)):
        fsicr_frame_scantlings("IA", "bow", framing, 10_000.0, 8_000.0, 0.4, 2.5)


BAD = [math.nan, math.inf, -1.0, 0.0, True, np.bool_(True), None, 1 + 2j, "0.4",
       timedelta(1), datetime(2021, 7, 1), np.ma.masked]


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("index", range(4))
@pytest.mark.parametrize("framing", ["transverse", "longitudinal"])
def test_bad_positional_scalars_refused(bad, index, framing):
    args = [10_000.0, 8_000.0, 0.4, 2.5]
    args[index] = bad
    with pytest.raises((TypeError, ValueError)):
        fsicr_frame_scantlings("IA", "bow", framing, *args, boundary_factor=6)


@pytest.mark.parametrize("bad", BAD)
def test_bad_yield_stress_and_longitudinal_m_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        fsicr_frame_scantlings(
            "IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4, 2.5, boundary_factor=6,
            yield_stress_MPa=bad)
    if bad is not None:  # None selects the default m = 13.3
        with pytest.raises((TypeError, ValueError)):
            fsicr_frame_scantlings(
                "IA", "bow", "longitudinal", 10_000.0, 8_000.0, 0.4, 2.5, boundary_factor=bad)
