"""Synthetic plate and panel checks against mechanics and independent crossings."""

import math

import numpy as np
import pytest

from digitalmodel.structural.structural_analysis.models import PlateGeometry, STEEL_S355
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelGeometry, StiffenerGeometry,
)
from digitalmodel.structural.structural_analysis.plate_metal_loss_ffs import (
    assess_plate_uniform_loss, assess_plate_local_loss, assess_panel_uniform_loss,
    max_acceptable_loss,
)
from digitalmodel.structural.structural_analysis.stress_calculator import StressCalculator

PLATE = PlateGeometry(2400, 800, 12)
PANEL = StiffenedPanelGeometry(5000, 16, StiffenerGeometry(100, 8, 50, 10, 500))


@pytest.mark.parametrize("loss,fca", [(np.uint8(13), 0), (10.2, 1.8)])
def test_consumed(loss, fca):
    with pytest.raises(ValueError, match="remaining thickness"):
        assess_plate_uniform_loss(PlateGeometry(2400, 800, np.uint8(12)), STEEL_S355, loss, fca)


def test_full_field_required():
    r = assess_plate_local_loss(PLATE, STEEL_S355, 0, 400, 200, sigma_x=180)
    elastic = 4 * math.pi**2 * 210000 * (12 / 800)**2 / (12 * 0.91)
    assert not r.passes and r.utilization == pytest.approx(180 * 1.15 / elastic)
    assert r.max_acceptable_loss_mm == 0


def test_loss_no_tension_credit():
    with pytest.raises(ValueError, match="sigma_x"):
        assess_plate_uniform_loss(PLATE, STEEL_S355, 1, sigma_x=-250, tau=210)


def test_patch_loss_budget():
    r = assess_plate_local_loss(PLATE, STEEL_S355, 1, 2400, 800, fca_mm=0.5, sigma_x=100)
    required = 800 * math.sqrt(115 * 12 * 0.91 / (4 * math.pi**2 * 210000))
    assert r.max_acceptable_loss_mm == pytest.approx(11.5 - required, abs=1e-4)


def test_last_passing_interval():
    r = max_acceptable_loss(PANEL, STEEL_S355, 55, is_panel=True)
    assert r["metal_loss_mm"] == pytest.approx(16 - 500 * math.sqrt(55 * 1.15 / 759200.34), abs=1e-4)


def test_axial_force_ratio():
    r = assess_panel_uniform_loss(PANEL, STEEL_S355, 8, sigma_x=55)
    # Section 7.7 at zero moment, min(Nks, Nkp), N.
    assert r.capacity_retained_frac == pytest.approx(305244.24 / 453113.56)


def test_shear_stress_ratio():
    panel = StiffenedPanelGeometry(2400, 16, StiffenerGeometry(400, 12, 120, 16, 700))
    r = assess_panel_uniform_loss(panel, STEEL_S355, 4, tau=30)
    assert r.capacity_retained_frac == pytest.approx(math.sqrt(0.0342883 / 0.0403208), rel=2e-6)
    assert assess_panel_uniform_loss(panel, STEEL_S355, 4).capacity_retained_frac is None


@pytest.mark.parametrize("method,args", [
    ("hoop_stress", (10, .5, -.01)), ("longitudinal_stress", (10, .5, True)),
    ("torsional_stress", (10000, .05, math.inf)), ("shear_stress", (5, 2, 1, 0)),
    ("beam_stress", (1, 2, 3, 4, 0, 6, 7, 8)),
])
def test_stress_geometry(method, args):
    with pytest.raises((TypeError, ValueError)):
        getattr(StressCalculator(STEEL_S355), method)(*args)
