# ABOUTME: Regression for #5788 — every shear-buckling path applies Johnson-Ostenfeld
# ABOUTME: against tau_y = fy/sqrt(3), pinned to the issue's hand values (AH36).
import math

import pytest

from digitalmodel.structural.structural_analysis.buckling import (
    PlateBucklingAnalyzer,
    johnson_ostenfeld,
    shear_yield_stress,
)
from digitalmodel.structural.structural_analysis.corrugated_bulkhead import (
    CorrugatedBulkheadGeometry,
    _web_shear_buckling_stress,
)
from digitalmodel.structural.structural_analysis.girder_web_frame import (
    WebPanel,
    check_web_frame_shear,
    web_shear_buckling_stress,
)
from digitalmodel.structural.structural_analysis.models import (
    STEEL_AH36,
    PlateGeometry,
)

TAU_Y = 355.0 / math.sqrt(3.0)  # 204.96 MPa


def test_shear_yield_stress():
    assert shear_yield_stress(355.0) == pytest.approx(204.9593, abs=1e-4)


def test_shear_helper_uses_shear_yield_reference():
    an = PlateBucklingAnalyzer(STEEL_AH36)
    # Elastic below 0.5 tau_y (102.48), even though below 0.5 fy too.
    assert an.johnson_ostenfeld_shear(100.0) == 100.0
    # Between 0.5 tau_y and 0.5 fy: the old fy reference left this elastic.
    assert an.johnson_ostenfeld_shear(150.0) == pytest.approx(
        TAU_Y * (1 - TAU_Y / 600.0), rel=1e-12)
    assert an.johnson_ostenfeld_shear(150.0) < 150.0
    # Normal-stress path keeps fy as reference.
    assert an.johnson_ostenfeld(150.0) == 150.0
    assert an.johnson_ostenfeld(400.0) == johnson_ostenfeld(400.0, 355.0)


@pytest.mark.parametrize("tau_e", [103.0, 200.0, 737.76, 1e6])
def test_shear_capacity_never_exceeds_shear_yield(tau_e):
    assert PlateBucklingAnalyzer(STEEL_AH36).johnson_ostenfeld_shear(tau_e) <= TAU_Y


def test_girder_web_shear_stress_thick():
    # Benchmark girder-web-shear-stress-thick: web 1000 x 25 mm, a = 2000 mm.
    web = WebPanel(depth_mm=1000.0, thickness_mm=25.0, panel_length_mm=2000.0)
    assert web_shear_buckling_stress(web, STEEL_AH36) == pytest.approx(190.72, abs=0.005)


def test_girder_web_frame_shear_check():
    # Benchmark girder-web-frame-shear-check: web 1000 x 12 mm, a = 2000 mm, 50 MPa.
    res = check_web_frame_shear(WebPanel(1000.0, 12.0, 2000.0), STEEL_AH36,
                                applied_shear_mpa=50.0)
    assert res.critical_shear_stress_mpa == pytest.approx(143.17, abs=0.005)
    assert res.utilization == pytest.approx(0.4016, abs=5e-5)


def test_plate_combined_compression_shear():
    # Benchmark plate-combined-compression-shear: 2400 x 800 x 12 mm,
    # sigma_x = 100 MPa, tau = 30 MPa.
    plate = PlateGeometry(length=2400.0, width=800.0, thickness=12.0)
    res = PlateBucklingAnalyzer(STEEL_AH36).check_plate_buckling(plate, 100.0, tau=30.0)
    assert res.utilization == pytest.approx(0.7319, abs=5e-5)


def test_corrugated_web_shear_uses_shear_yield():
    # Web 200 x 10 mm, span 3000 mm: k_tau = 5.34 + 4 (200/3000)^2,
    # k_tau = 5.35778, tau_e = 5.35778 pi^2 206000 / 10.92 * (10/200)^2
    # = 2493.84 MPa >> 0.5 tau_y, so tau_cr = tau_y (1 - tau_y / (4 tau_e)).
    geom = CorrugatedBulkheadGeometry(
        flange_width_mm=300.0, web_width_mm=200.0, thickness_mm=10.0,
        corrugation_angle_deg=30.0, span_mm=3000.0)
    k = 5.34 + 4.0 * (200.0 / 3000.0) ** 2
    tau_e = k * math.pi ** 2 * 206000.0 / (12.0 * (1 - 0.3 ** 2)) * (10.0 / 200.0) ** 2
    assert k == pytest.approx(5.35778, abs=5e-6)
    assert tau_e == pytest.approx(2493.84, abs=0.005)  # review round 1, point 1
    tau_cr = _web_shear_buckling_stress(geom, STEEL_AH36)
    assert tau_cr == pytest.approx(TAU_Y * (1 - TAU_Y / (4 * tau_e)), rel=1e-12)
    assert tau_cr == pytest.approx(200.75, abs=0.005)
    assert tau_cr <= TAU_Y


def test_shear_helper_cites_confirmed_edition():
    # Review round 1, point 2: cite the confirmed ABS edition and clause, and
    # label the unconfirmed DNV CN 30.1 attribution as assumed.
    doc = " ".join(PlateBucklingAnalyzer.johnson_ostenfeld_shear.__doc__.split())
    assert "Steel Vessels (2013), Part 3, 3-2-A4/5.3" in doc
    assert "DNV CN 30.1 (July 1995) Sec. 3 is assumed" in doc
