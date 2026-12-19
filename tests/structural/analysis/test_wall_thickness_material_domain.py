"""PipeMaterial input domain: non-finite properties and Poisson's ratio (#3306)."""

import math

import pytest

from digitalmodel.structural.analysis import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    WallThicknessAnalyzer,
)


def material(**overrides):
    fields = {"grade": "synthetic", "smys": 450e6, "smts": 535e6}
    fields.update(overrides)
    return PipeMaterial(**fields)


@pytest.mark.parametrize("name", ["smys", "smts", "youngs_modulus", "poissons_ratio"])
@pytest.mark.parametrize("value", [math.nan, math.inf])
def test_non_finite_property_is_rejected(name, value):
    # Before the fix an infinite modulus was accepted and DNV collapse
    # returned a utilisation of order 1e6 instead of failing closed.
    with pytest.raises(ValueError, match=name):
        material(**{name: value})


@pytest.mark.parametrize("nu", [1.0, -1.0, 0.51, 2.0])
def test_poissons_ratio_outside_isotropic_range_is_rejected(nu):
    # nu = +/-1 previously raised ZeroDivisionError in 2E(t/D)^3/(1-nu^2).
    with pytest.raises(ValueError, match="Poisson"):
        material(poissons_ratio=nu)


def test_incompressible_limit_keeps_hand_elastic_collapse_value():
    """nu = 0.5 stays valid; p_el = 2E(t/D)^3/(1-nu^2) by hand.

    Synthetic inputs: D = 0.324 m, t1 = 0.018*(1 - 0.125) - 0.001 = 0.01475 m,
    E = 207e9 Pa, so p_el = 2*207e9*(0.01475/0.324)**3/0.75 Pa.
    """
    geometry = PipeGeometry(0.324, 0.018, corrosion_allowance=0.001)
    analyzer = WallThicknessAnalyzer(
        geometry, material(poissons_ratio=0.5), DesignLoads(0.0, 10e6),
        DesignFactors(), DesignCode.DNV_ST_F101,
    )
    _, details = analyzer.check_collapse()
    expected = 2 * 207e9 * (0.01475 / 0.324) ** 3 / 0.75
    assert details["p_el"] == pytest.approx(expected, rel=1e-12)
