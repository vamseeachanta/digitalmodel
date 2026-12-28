"""F41: the natural-period result states that its yaw is uncoupled (#7105, revision X).

``natural_periods`` reports yaw from K66 = omega^2 (M66 + A66(omega)) alone.
The result now carries ``yaw_coupling``: the yaw column of M + A(omega) and of
K at the yaw frequency, and a note when any of them couples yaw to another
degree of freedom. Hull: the revision V (H29) synthetic hull, centre of mass
(3, 0, -8) m, so the rigid mass matrix has M26 = m c_x and M46 = -m c_x c_z.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.floating_wind.fowt_static_checks import natural_periods
from tests.floating_wind.test_fowt_natural_periods_7105 import MASS
from tests.floating_wind.test_fowt_natural_periods_frequency_7105 import (
    hand_periods,
    model_and_data,
)


def test_offset_centre_gives_a_coupling_note():
    model, data, _ = model_and_data()
    out = natural_periods(model, data, np.zeros(6))
    yc = out["yaw_coupling"]
    assert yc["basis"] == "uncoupled"
    # Rigid terms with c = (3, 0, -8) m; the H29 table has no yaw added-mass coupling.
    assert yc["mass_terms"]["M26"] == pytest.approx(MASS * 3.0, rel=1e-12)
    assert yc["mass_terms"]["M46"] == pytest.approx(-MASS * 3.0 * -8.0, rel=1e-12)
    assert yc["mass_terms"]["M16"] == 0.0
    assert yc["coupled_terms"] == ["M26", "M46"]
    assert "uncoupled" in yc["note"] and "M26" in yc["note"]
    # The note names the size of what is left out on this hull (0.085 %, H29 comparator).
    gap = hand_periods()["yaw_coupled"] / out["periods"]["yaw"] - 1.0
    assert gap == pytest.approx(8.47e-4, abs=5e-6)


def test_centred_hull_has_no_coupling_note():
    model, data, _ = model_and_data(cog=(0.0, 0.0, -8.0))
    yc = natural_periods(model, data, np.zeros(6))["yaw_coupling"]
    assert yc["coupled_terms"] == []
    assert yc["note"] is None
    assert all(math.isfinite(v) for v in yc["stiffness_terms"].values())


@pytest.mark.parametrize("i,j", [(0, 5), (1, 1)])
def test_missing_yaw_term_or_reference_cannot_pass_as_uncoupled(i, j):
    model, data, _ = model_and_data(cog=(0.0, 0.0, -8.0))
    zero = data["hydrodynamics"]["added_mass_zero_frequency_nondimensional"]["value"]
    zero[i][j] = zero[j][i] = math.nan
    with pytest.raises(ValueError, match="finite"):
        natural_periods(model, data, np.zeros(6))


def test_periods_are_unchanged_by_the_note():
    model, data, _ = model_and_data()
    got = natural_periods(model, data, np.zeros(6))["periods"]
    assert got["yaw"] == pytest.approx(128.155639, rel=1e-6)  # H29 pinned value
