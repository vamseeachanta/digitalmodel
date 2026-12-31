"""Figure C-1 step-profile data from synthetic snapshots (issue 2153).

Fixture values are chosen mathematical inputs; expected values are restated
from the inputs or worked by hand in each test.
"""

import json
import math

import numpy as np
import pytest

from tests.drilling_riser.test_model_data_appendix import DIGEST, build, component


def profile(*components, limits=None):
    return build(*components, limits=limits)["figures"]["C-1"]


def three_components():
    # Only the middle/lower interface (at 5 m) steps: hydrodynamic D 4 -> 8 m.
    return (component("top", 15, 10), component("middle", 10, 5),
            component("lower", 5, 0, hydrodynamic_diameter_m=8.0))


def test_series_are_steps_in_elevation_order():
    fig = profile(*reversed(three_components()))
    assert DIGEST in fig["caption"]
    assert set(fig["series"]) == {"hydrodynamic_diameter_m", "ei_n_m2",
                                  "dry_mass_kg_m", "added_mass_kg_m"}
    steps = fig["series"]["hydrodynamic_diameter_m"]["steps"]
    assert [(s["component_id"], s["top_elevation_m"], s["bottom_elevation_m"],
             s["value"]) for s in steps] == [
        ("top", 15, 10, 4.0), ("middle", 10, 5, 4.0), ("lower", 5, 0, 8.0)]
    # Added mass = Ca*rho*pi*D^2/4 = 2*8*pi*2^2/4 = 16*pi kg/m for each component.
    added = fig["series"]["added_mass_kg_m"]["steps"]
    assert all(math.isclose(s["value"], 16 * math.pi) for s in added)
    assert steps[0]["status"] == "SUPPLIED" and added[0]["status"] == "CALCULATED"
    assert fig["series"]["ei_n_m2"]["units"] == "N m^2"
    assert fig["render_status"] == "NOT_EVALUATED"
    json.dumps(fig, allow_nan=False)


def test_flagged_interfaces_only_at_the_synthetic_step():
    # Step factor at 5 m: max(8/4, 4/8) = 2 > 1.5; elsewhere 1 (not > 1.5).
    fig = profile(*three_components(),
                  limits={"hydrodynamic_diameter_m": 1.5, "ei_n_m2": 1.5})
    assert fig["flagged_interfaces"] == [{
        "elevation_m": 5, "upper_component_id": "middle",
        "lower_component_id": "lower", "metrics": ["hydrodynamic_diameter_m"]}]


def test_no_limits_means_no_flagged_interfaces():
    assert profile(*three_components())["flagged_interfaces"] == []


def test_missing_value_stays_not_evaluated():
    fig = profile(component(), component("lower", 5, 0, ei_n_m2=None))
    lower = fig["series"]["ei_n_m2"]["steps"][1]
    assert lower["value"] is None and lower["status"] == "NOT_EVALUATED"
    missing_ca = profile(component(ca_normal=None))
    step = missing_ca["series"]["added_mass_kg_m"]["steps"][0]
    assert step["value"] is None and step["status"] == "NOT_EVALUATED"


@pytest.mark.parametrize("bad", [float("nan"), True, np.int32(4), np.bool_(True),
                                 "4", 4 + 0j, -4.0])
def test_invalid_profile_inputs_are_refused(bad):
    with pytest.raises((ValueError, TypeError)):
        build(component(hydrodynamic_diameter_m=bad))
