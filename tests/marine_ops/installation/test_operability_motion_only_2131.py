"""compute_operability states that its boundary is motion-only (#2131).

The Hs limit depends only on crane-tip heave and crane-tip velocity. The
structure and the hook-load and tilt criteria are not used, so a 12.5 t,
25 t and 50 t structure give the same boundary. The result records this so
that a caller cannot read the boundary as a structure-specific limit.
"""
from __future__ import annotations

import dataclasses

import numpy as np
import pytest

from digitalmodel.marine_ops.installation import operability
from digitalmodel.marine_ops.installation.models import InstallationCriteria
from digitalmodel.marine_ops.installation.operability import compute_operability


def test_result_names_the_applied_and_unapplied_criteria(
    vessel, structure, criteria, tp_range
):
    details = compute_operability(vessel, structure, criteria, tp_range).details
    assert details["criteria_applied"] == (
        "max_crane_tip_heave_m",
        "max_crane_tip_velocity_m_s",
    )
    assert details["criteria_not_applied"] == ("max_hook_load_factor", "max_tilt_deg")
    assert details["structure_dependent"] is False


def test_every_criteria_field_is_listed_once(vessel, structure, criteria, tp_range):
    """A new InstallationCriteria field must be declared applied or not."""
    details = compute_operability(vessel, structure, criteria, tp_range).details
    listed = details["criteria_applied"] + details["criteria_not_applied"]
    fields = {f.name for f in dataclasses.fields(InstallationCriteria)}
    # alpha_operational scales the result and is not a response criterion.
    assert sorted(listed) == sorted(fields - {"alpha_operational"})


@pytest.mark.parametrize("mass_kg", [12500.0, 50000.0, np.int32(50000)])
def test_boundary_does_not_change_with_structure_mass(
    vessel, structure, criteria, tp_range, mass_kg
):
    """Pins the limitation recorded in #2131: mass does not move the boundary."""
    base = compute_operability(vessel, structure, criteria, tp_range)
    other = dataclasses.replace(structure, mass_air_kg=mass_kg, length_m=12.0)
    result = compute_operability(vessel, other, criteria, tp_range)
    np.testing.assert_array_equal(result.tp_limits_s, base.tp_limits_s)
    assert result.details["structure_dependent"] is False


def test_hook_load_and_tilt_criteria_do_not_move_the_boundary(
    vessel, structure, criteria, tp_range
):
    base = compute_operability(vessel, structure, criteria, tp_range)
    loose = dataclasses.replace(criteria, max_hook_load_factor=9.0, max_tilt_deg=45.0)
    result = compute_operability(vessel, structure, loose, tp_range)
    np.testing.assert_array_equal(result.tp_limits_s, base.tp_limits_s)


def test_docstrings_do_not_claim_hook_load_or_tilt_checks():
    module_doc = operability.__doc__.lower()
    func_doc = compute_operability.__doc__.lower()
    assert "based on allowable crane tip motions, hook loads" not in module_doc
    assert "not structure-specific" in func_doc
