"""F10 (#7109 revision C): the traverse at zero rate is the static column."""

import pytest

from digitalmodel.production_engineering.vlp_correlations import (
    FlowConditions,
    FluidProperties,
    TubingConfig,
    simplified_homogeneous_pwf,
)


@pytest.mark.parametrize("gor", [0.0, 500.0])
def test_zero_rate_gives_hydrostatic_column(gor):
    # 0 bopd of fresh water: 200 + 62.4 x 5000 / 144 = 2366.667 psia, no friction.
    # Before the fix the laminar branch divided by Re = 0 (ZeroDivisionError).
    flow = FlowConditions(q_l_bopd=0.0, watercut=1.0, gor_scf_per_bbl=gor)
    pwf = simplified_homogeneous_pwf(flow, TubingConfig(5000.0, 2.441), FluidProperties(), 200.0)
    assert pwf == pytest.approx(200.0 + 62.4 * 5000.0 / 144.0, rel=1e-12)


def test_small_positive_rate_is_continuous_with_zero():
    tubing, fluid = TubingConfig(5000.0, 2.441), FluidProperties()
    zero = simplified_homogeneous_pwf(FlowConditions(0.0, 1.0, 0.0), tubing, fluid, 200.0)
    small = simplified_homogeneous_pwf(FlowConditions(1e-6, 1.0, 0.0), tubing, fluid, 200.0)
    assert small == pytest.approx(zero, abs=1e-6)
