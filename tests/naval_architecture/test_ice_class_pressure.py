"""Design ice pressure, Finnish-Swedish Ice Class Rules 2021 section 4.2 (#619)."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.naval_architecture.ice_class_pressure import fsicr_design_ice_pressure

P0 = 5.6  # MPa, section 4.2.2


def test_bow_ia_worked_example():
    # Displacement 10 000 t, 8 000 kW: k = sqrt(8e7)/1000 = 8.94427 (k <= 12).
    # Bow cd = (30k + 230)/1000 = 0.498328; la = 0.4 m gives ca = sqrt(1.5) -> capped 1.0.
    r = fsicr_design_ice_pressure("IA", "bow", 10_000.0, 8_000.0, 0.4)
    assert r.k == pytest.approx(8.944272, rel=1e-6)
    assert r.cd == pytest.approx(0.498328, rel=1e-6)
    assert r.cp == 1.0
    assert r.ca == 1.0
    assert r.pressure_MPa == pytest.approx(2.790637, rel=1e-6)
    assert (r.ice_thickness_m, r.load_height_m) == (0.8, 0.30)


def test_midbody_ia_worked_example():
    # Midbody cd = (8k + 214)/1000 = 0.285554; cp(IA, midbody) = 0.85;
    # ca = sqrt(0.6/0.8) = 0.866025; p = 0.285554*0.85*0.866025*5.6 = 1.177135 MPa.
    r = fsicr_design_ice_pressure("IA", "midbody", 10_000.0, 8_000.0, 0.8)
    assert r.cd == pytest.approx(0.285554, rel=1e-6)
    assert r.cp == 0.85
    assert r.ca == pytest.approx(math.sqrt(0.75), rel=1e-12)
    assert r.pressure_MPa == pytest.approx(1.177135, rel=1e-6)


@pytest.mark.parametrize(
    ("ice_class", "stern_cp", "midbody_cp", "hi", "h"),
    [("IA Super", 0.75, 1.0, 1.0, 0.35), ("IA", 0.65, 0.85, 0.8, 0.30),
     ("IB", 0.45, 0.70, 0.6, 0.25), ("IC", 0.25, 0.50, 0.4, 0.22)],
)
def test_tables_4_1_and_4_3(ice_class, stern_cp, midbody_cp, hi, h):
    for region, cp in (("bow", 1.0), ("midbody", midbody_cp), ("stern", stern_cp)):
        r = fsicr_design_ice_pressure(ice_class, region, 5_000.0, 3_000.0, 0.6)
        assert r.cp == cp
        assert (r.ice_thickness_m, r.load_height_m) == (hi, h)


def test_k_above_12_uses_second_column_and_is_continuous_at_12():
    # Delta*P = 144e6 gives k = 12 exactly.
    for region, b_low in (("bow", 590.0), ("stern", 310.0)):
        at_12 = fsicr_design_ice_pressure("IB", region, 14_400.0, 10_000.0, 0.6)
        assert at_12.cd == pytest.approx(b_low / 1000.0, rel=1e-12)
    # k = 20: bow (6*20 + 518)/1000, midbody (2*20 + 286)/1000.
    bow = fsicr_design_ice_pressure("IB", "bow", 40_000.0, 10_000.0, 0.6)
    mid = fsicr_design_ice_pressure("IB", "midbody", 40_000.0, 10_000.0, 0.6)
    assert bow.cd == pytest.approx(0.638, rel=1e-12)
    assert mid.cd == pytest.approx(0.326, rel=1e-12)


def test_cd_capped_at_one_and_ca_floor():
    # k = 100: bow (6*100 + 518)/1000 = 1.118 -> 1.0. la = 10 m: sqrt(0.06) = 0.245 -> 0.35.
    r = fsicr_design_ice_pressure("IA Super", "bow", 1.0e6, 1.0e4, 10.0)
    assert r.cd == 1.0
    assert r.ca == 0.35
    assert r.pressure_MPa == pytest.approx(0.35 * P0, rel=1e-12)


def test_huge_finite_inputs_do_not_overflow():
    r = fsicr_design_ice_pressure("IC", "stern", 1e200, 1e200, 0.6)
    assert r.cd == 1.0 and math.isfinite(r.pressure_MPa)


def test_numpy_scalars_and_text_normalisation():
    r = fsicr_design_ice_pressure(
        np.str_(" ia  super "), "BOW", np.int32(10_000), np.float32(8_000), np.int64(1)
    )
    assert r.ice_class == "IA Super" and r.region == "bow"
    assert r.cd == pytest.approx(0.498328, rel=1e-6)


@pytest.mark.parametrize(
    "bad",
    [float("nan"), float("inf"), 0.0, -1.0, None, True, np.bool_(True), 1 + 0j,
     "10", timedelta(1), datetime(2026, 1, 1), np.ma.masked],
)
@pytest.mark.parametrize("position", [2, 3, 4])
def test_numeric_inputs_refused(bad, position):
    args = ["IA", "bow", 10_000.0, 8_000.0, 0.6]
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        fsicr_design_ice_pressure(*args)


@pytest.mark.parametrize("bad", ["IAA", "1A", "", "IA Super Super", None, 1, True, b"IA"])
def test_ice_class_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        fsicr_design_ice_pressure(bad, "bow", 10_000.0, 8_000.0, 0.6)


@pytest.mark.parametrize("bad", ["fore", "", "bow stern", None, 0, False])
def test_region_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        fsicr_design_ice_pressure("IA", bad, 10_000.0, 8_000.0, 0.6)
