"""F6 of #7856: annular friction acts over the flow length, not the TVD.

The drilling module report (docs/reports/modules/drilling/) records that
pressure_drop_annulus multiplies the friction gradient by the TVD argument,
which equals the flow length only in a vertical section. Frictional loss
accumulates along the hole (measured depth); ECD still divides by TVD.
Inputs are synthetic.
"""

import pytest

from digitalmodel.well.drilling.hydraulics import WellboreHydraulics

BASE = dict(pipe_od=5.0, pipe_id=4.276, hole_diameter=8.5, mud_weight=12.0,
            flow_rate=400.0, tvd=10000.0, plastic_viscosity=20.0, yield_point=15.0)


def _gradient_psi_per_ft(hyd):
    d_eq = hyd.hole_diameter - hyd.pipe_od
    return (hyd.plastic_viscosity * hyd.annular_velocity() / (59850.0 * d_eq**2)
            + hyd.yield_point / (200.0 * d_eq))


def test_deviated_loss_is_taken_over_measured_depth():
    hyd = WellboreHydraulics(**BASE, measured_depth=14000.0)
    assert hyd.pressure_drop_annulus() == pytest.approx(_gradient_psi_per_ft(hyd) * 14000.0,
                                                        rel=1e-12)


def test_ecd_still_divides_by_tvd():
    hyd = WellboreHydraulics(**BASE, measured_depth=14000.0)
    loss = hyd.pressure_drop_annulus()
    assert hyd.ecd(loss) == pytest.approx(12.0 + loss / (0.052 * 10000.0), rel=1e-12)


def test_vertical_default_is_unchanged():
    vertical = WellboreHydraulics(**BASE)
    explicit = WellboreHydraulics(**BASE, measured_depth=10000.0)
    assert vertical.measured_depth == 10000.0
    assert vertical.pressure_drop_annulus() == explicit.pressure_drop_annulus()
    assert vertical.pressure_drop_annulus() == pytest.approx(270.7, abs=0.5)


@pytest.mark.parametrize("md", [9999.0, 0.0, -1.0, float("nan"), float("inf"), True])
def test_measured_depth_below_tvd_or_not_finite_is_refused(md):
    with pytest.raises((ValueError, TypeError)):
        WellboreHydraulics(**BASE, measured_depth=md)
