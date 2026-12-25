"""Ice-belt shell plate thickness, Finnish-Swedish Ice Class Rules 2021 section 4.3.2 (#619)."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.naval_architecture.ice_shell_plating import fsicr_shell_plate_thickness

# Ship of the section 4.2 tests: 10 000 t, 8 000 kW, k = 8.944272 (k <= 12).


def test_transverse_bow_ia_worked_example():
    # la = s = 0.4 m -> ca = 1.0, p = 2.790637 MPa; pPL = 0.75 p = 2.092978 MPa.
    # h/s = 0.30/0.4 = 0.75; f1 = 1.3 - 4.2/(0.75 + 1.8)^2 = 0.654095.
    # t = 667*0.4*sqrt(0.654095*2.092978/235) + 2 = 20.3636 + 2 = 22.3636 mm.
    r = fsicr_shell_plate_thickness("IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4)
    assert r.pressure.pressure_MPa == pytest.approx(2.790637, rel=1e-6)
    assert r.plate_pressure_MPa == pytest.approx(2.092978, rel=1e-6)
    assert r.h_over_s == pytest.approx(0.75, rel=1e-12)
    assert r.f == pytest.approx(0.654095, rel=1e-6)
    assert r.thickness_mm == pytest.approx(22.3636, rel=1e-5)


def test_longitudinal_midbody_ia_upper_f2_branch():
    # la = 1.7*0.25 = 0.425 m -> ca capped 1.0; p = 0.285554*0.85*5.6 = 1.359238 MPa.
    # h/s = 1.2 -> f2 = 1.4 - 0.4*1.2 = 0.92.
    # t = 667*0.25*sqrt(0.75*1.359238/(0.92*235)) + 2 = 13.4503 mm.
    r = fsicr_shell_plate_thickness("IA", "midbody", "longitudinal", 10_000.0, 8_000.0, 0.25)
    assert r.pressure.ca == 1.0
    assert r.f == pytest.approx(0.92, rel=1e-12)
    assert r.thickness_mm == pytest.approx(13.4503, rel=1e-5)


def test_longitudinal_bow_lower_f2_branch_uses_1_7_s():
    # la = 1.7*0.4 = 0.68 m -> ca = sqrt(0.6/0.68) = 0.939336; p = 2.621348 MPa.
    # h/s = 0.75 -> f2 = 0.6 + 0.4/0.75 = 1.133333; t = 24.9227 mm.
    r = fsicr_shell_plate_thickness("IA", "bow", "longitudinal", 10_000.0, 8_000.0, 0.4)
    assert r.pressure.ca == pytest.approx(math.sqrt(0.6 / 0.68), rel=1e-12)
    assert r.f == pytest.approx(1.133333, rel=1e-6)
    assert r.thickness_mm == pytest.approx(24.9227, rel=1e-5)


def test_f1_capped_at_one():
    # h/s = 3 -> 1.3 - 4.2/4.8^2 = 1.1177, capped 1.0; t = 66.7*sqrt(2.092978/235) + 2.
    r = fsicr_shell_plate_thickness("IA", "bow", "transverse", 10_000.0, 8_000.0, 0.1)
    assert r.f == 1.0
    assert r.thickness_mm == pytest.approx(8.29469, rel=1e-5)


def test_yield_stress_and_allowance_change_thickness():
    base = fsicr_shell_plate_thickness("IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4)
    hts = fsicr_shell_plate_thickness(
        "IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4,
        yield_stress_MPa=315.0, corrosion_allowance_mm=0.0,
    )
    assert hts.thickness_mm == pytest.approx((base.thickness_mm - 2.0) * math.sqrt(235 / 315))


def test_longitudinal_h_over_s_above_1_8_refused():
    # f2 is defined only for h/s <= 1.8 (IA h = 0.30 m, s = 0.15 m gives 2.0).
    with pytest.raises(ValueError, match="1.8"):
        fsicr_shell_plate_thickness("IA", "bow", "longitudinal", 10_000.0, 8_000.0, 0.15)


def test_numpy_integer_inputs():
    r = fsicr_shell_plate_thickness(
        "IA", "bow", "transverse", np.int32(10_000), np.int64(8_000), np.float32(0.4),
        yield_stress_MPa=np.int32(235), corrosion_allowance_mm=np.int32(2),
    )
    assert r.thickness_mm == pytest.approx(22.3636, rel=1e-5)


@pytest.mark.parametrize("framing", ["Transverse", "  LONGITUDINAL "])
def test_framing_text_normalised(framing):
    r = fsicr_shell_plate_thickness("IA", "bow", framing, 10_000.0, 8_000.0, 0.4)
    assert r.framing == framing.strip().lower()


@pytest.mark.parametrize("framing", ["diagonal", "", 1, None, True])
def test_bad_framing_refused(framing):
    with pytest.raises((TypeError, ValueError)):
        fsicr_shell_plate_thickness("IA", "bow", framing, 10_000.0, 8_000.0, 0.4)


BAD = [math.nan, math.inf, -1.0, 0.0, True, np.bool_(True), None, 1 + 2j, "0.4",
       timedelta(1), datetime(2021, 7, 1), np.ma.masked]


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("index", range(3))
def test_bad_positional_scalars_refused(bad, index):
    args = [10_000.0, 8_000.0, 0.4]
    args[index] = bad
    with pytest.raises((TypeError, ValueError)):
        fsicr_shell_plate_thickness("IA", "bow", "transverse", *args)


@pytest.mark.parametrize("bad", BAD)
def test_bad_yield_stress_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        fsicr_shell_plate_thickness(
            "IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4, yield_stress_MPa=bad)


@pytest.mark.parametrize("bad", [b for b in BAD if not (isinstance(b, float) and b == 0.0)])
def test_bad_allowance_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        fsicr_shell_plate_thickness(
            "IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4, corrosion_allowance_mm=bad)


def test_zero_allowance_accepted():
    r = fsicr_shell_plate_thickness(
        "IA", "bow", "transverse", 10_000.0, 8_000.0, 0.4, corrosion_allowance_mm=0.0)
    assert r.thickness_mm == pytest.approx(20.3636, rel=1e-5)
