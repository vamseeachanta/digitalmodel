"""F11 (#7109 revision C): a well that cannot flow is named, not a solver error."""

import pytest

from digitalmodel.production_engineering.ipr_models import ReservoirConditions, VogelIpr
from digitalmodel.production_engineering.nodal_solver import NodalSolver
from digitalmodel.production_engineering.vlp_correlations import FluidProperties, TubingConfig


@pytest.mark.parametrize("qmax", [15.0, 2000.0])
def test_no_intersection_is_refused_with_reason(qmax):
    # Pr 2000 psi is below the 2366.667 psia static water column of 5000 ft
    # at 200 psia wellhead pressure, so no rate satisfies IPR = VLP. Before the
    # fix: "range() arg 3 must not be zero" (qmax 15) or brentq's sign error.
    ipr = VogelIpr(ReservoirConditions(2000.0, 2000.0, 0.0), qmax)
    with pytest.raises(ValueError, match="no IPR/VLP intersection"):
        NodalSolver().solve(ipr, TubingConfig(5000.0, 2.441), FluidProperties(), 1.0, 0.0, 200.0)
