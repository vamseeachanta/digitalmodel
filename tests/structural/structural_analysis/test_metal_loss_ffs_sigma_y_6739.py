# ABOUTME: #6739 -- the plate metal-loss FFS routes carry the plate check's
# ABOUTME: not_evaluated (sigma_y) into their result; inputs are domain-checked.
"""Plate metal-loss FFS results name a nonzero sigma_y as not evaluated (#6739).

``check_plate_buckling`` has no biaxial interaction, so ``sigma_y`` does not
enter the utilisation and the plate result lists it in ``not_evaluated``. The
plate FFS routes re-run that check and must carry the same flag; otherwise a
corroded plate under transverse compression reads as a full pass. Numbers are
unchanged.
"""

import dataclasses
import math

import numpy as np
import pytest

from digitalmodel.structural.structural_analysis.models import (
    STEEL_S355,
    PlateGeometry,
)
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelGeometry,
    StiffenerGeometry,
)
from digitalmodel.structural.structural_analysis.plate_metal_loss_ffs import (
    assess_panel_uniform_loss,
    assess_plate_local_loss,
    assess_plate_uniform_loss,
    max_acceptable_loss,
)

PLATE = PlateGeometry(length=2400.0, width=800.0, thickness=12.0)


def _uniform(**kw):
    args = dict(metal_loss_mm=2.0, sigma_x=100.0, tau=30.0)
    args.update(kw)
    return assess_plate_uniform_loss(PLATE, STEEL_S355, **args)


def _local(**kw):
    args = dict(metal_loss_mm=2.0, patch_length_mm=600.0, patch_width_mm=400.0,
                sigma_x=100.0, tau=30.0)
    args.update(kw)
    return assess_plate_local_loss(PLATE, STEEL_S355, **args)


@pytest.mark.parametrize("route", [_uniform, _local])
def test_zero_sigma_y_is_a_full_check(route):
    res = route()
    assert res.not_evaluated == ()
    assert res.details["not_evaluated"] == []


@pytest.mark.parametrize("route", [_uniform, _local])
@pytest.mark.parametrize("sigma_y", [150.0, -20.0, np.int32(150), np.float64(1e-9)])
def test_nonzero_sigma_y_is_marked_not_evaluated(route, sigma_y):
    base = route()
    res = route(sigma_y=sigma_y)
    assert res.not_evaluated == ("sigma_y",)
    assert res.details["not_evaluated"] == ["sigma_y"]
    # Numbers unchanged: sigma_y does not enter any reported value.
    assert res.utilization == base.utilization
    assert res.utilization_original == base.utilization_original
    assert res.max_acceptable_loss_mm == base.max_acceptable_loss_mm
    assert res.passes == base.passes


def test_max_acceptable_loss_names_sigma_y():
    assert max_acceptable_loss(PLATE, STEEL_S355, 100.0)["not_evaluated"] == []
    out = max_acceptable_loss(PLATE, STEEL_S355, 100.0, sigma_y=50.0)
    assert out["not_evaluated"] == ["sigma_y"]
    assert out["metal_loss_mm"] == max_acceptable_loss(
        PLATE, STEEL_S355, 100.0)["metal_loss_mm"]


def test_panel_route_still_refuses_nonzero_sigma_y():
    stiffener = StiffenerGeometry(web_height=200.0, web_thickness=10.0,
                                  flange_width=0.0, flange_thickness=0.0,
                                  spacing=800.0, section_type="flatbar")
    panel = StiffenedPanelGeometry(plate_length=2400.0, plate_thickness=12.0,
                                   stiffener=stiffener)
    res = assess_panel_uniform_loss(panel, STEEL_S355, metal_loss_mm=2.0,
                                    sigma_x=100.0)
    assert res.not_evaluated == ()
    with pytest.raises(ValueError, match="sigma_y"):
        assess_panel_uniform_loss(panel, STEEL_S355, metal_loss_mm=2.0,
                                  sigma_x=100.0, sigma_y=50.0)


BAD = [True, np.bool_(False), None, math.nan, math.inf, 1 + 2j, "100",
       np.ma.masked]


@pytest.mark.parametrize("name", ["sigma_x", "sigma_y", "tau", "gamma_m",
                                  "metal_loss_mm", "fca_mm"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_uniform_refuses_non_real_inputs(name, bad):
    with pytest.raises((TypeError, ValueError)):
        _uniform(**{name: bad})


@pytest.mark.parametrize("name", ["patch_length_mm", "patch_width_mm"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_local_refuses_non_real_patch(name, bad):
    with pytest.raises((TypeError, ValueError)):
        _local(**{name: bad})


@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_max_acceptable_loss_refuses_non_real_tol(bad):
    with pytest.raises((TypeError, ValueError)):
        max_acceptable_loss(PLATE, STEEL_S355, 100.0, tol_mm=bad)


def test_numpy_integer_inputs_accepted():
    res = _uniform(metal_loss_mm=np.int32(2), sigma_x=np.int32(100),
                   tau=np.int64(30))
    assert res.utilization == _uniform().utilization


@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_max_acceptable_loss_refuses_non_real_fca(bad):
    with pytest.raises((TypeError, ValueError)):
        max_acceptable_loss(PLATE, STEEL_S355, 100.0, fca_mm=bad)



# After-merge read of #6885: Poisson's ratio kept a chained range check, so a
# bool passed as nu = 0 although the module says the material properties it
# uses refuse bool. MaterialProperties itself accepts False (math.isfinite).
def _material(nu):
    material = dataclasses.replace(STEEL_S355)
    material.poissons_ratio = nu  # bypass __post_init__ for out-of-range values
    return material


def _panel():
    stiffener = StiffenerGeometry(web_height=200.0, web_thickness=10.0,
                                  flange_width=0.0, flange_thickness=0.0,
                                  spacing=800.0, section_type="flatbar")
    return StiffenedPanelGeometry(plate_length=2400.0, plate_thickness=12.0,
                                  stiffener=stiffener)


ROUTES = {
    "uniform": lambda m: assess_plate_uniform_loss(
        PLATE, m, metal_loss_mm=2.0, sigma_x=100.0, tau=30.0),
    "local": lambda m: assess_plate_local_loss(
        PLATE, m, metal_loss_mm=2.0, patch_length_mm=600.0,
        patch_width_mm=400.0, sigma_x=100.0, tau=30.0),
    "panel": lambda m: assess_panel_uniform_loss(
        _panel(), m, metal_loss_mm=2.0, sigma_x=100.0),
    "max_loss": lambda m: max_acceptable_loss(PLATE, m, 100.0),
}


@pytest.mark.parametrize("route", sorted(ROUTES))
@pytest.mark.parametrize("bad", [False, np.bool_(False), True, np.bool_(True)],
                         ids=repr)
def test_bool_poissons_ratio_refused(route, bad):
    with pytest.raises(TypeError):
        ROUTES[route](_material(bad))


@pytest.mark.parametrize("route", sorted(ROUTES))
@pytest.mark.parametrize("bad", [math.nan, math.inf, -1.0, 0.5000001, None,
                                 "0.3", 0.3 + 0j], ids=repr)
def test_bad_poissons_ratio_refused(route, bad):
    with pytest.raises((TypeError, ValueError)):
        ROUTES[route](_material(bad))


@pytest.mark.parametrize("nu", [np.int64(0), np.float32(0.0), np.float64(0.5)],
                         ids=repr)
def test_numeric_poissons_ratio_is_a_value(nu):
    got = ROUTES["uniform"](_material(nu)).utilization
    assert got == ROUTES["uniform"](_material(float(nu))).utilization
