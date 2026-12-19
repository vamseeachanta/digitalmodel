"""MEDIUM findings NA-12, NA-17, NB-05, NB-06 and NB-21 of the fail-open audit #4979.

NA-18 is in test_hull_ingest_provenance.py, beside the cached-mesh fixture.
"""

from __future__ import annotations

import copy
import math
from importlib import resources

import pytest
import yaml

from digitalmodel.naval_architecture import hull_girder_smith as smith
from digitalmodel.naval_architecture import hull_ingest
from digitalmodel.naval_architecture import maneuvering_envelope as envelope
from digitalmodel.naval_architecture import rudder_stock_torque as rudder
from digitalmodel.naval_architecture.maneuvering_envelope_workflow import (
    validate_maneuvering_envelope_input,
)

NAN = math.nan


def _flanges():
    return [
        smith.HullGirderElement(1.0, 0.0, 300.0, 300.0),
        smith.HullGirderElement(1.0, 10.0, 300.0, 200.0),
    ]


def test_na12_no_force_balance_is_refused():
    """Both flanges are in tension for every axis below the keel."""
    with pytest.raises(ValueError, match="zero axial force"):
        smith._solve_neutral_axis(_flanges(), 1e-4, -5.0, -1.0)


def test_na12_unfinished_march_is_reported():
    short = smith.smith_ultimate(_flanges(), max_curvature=1e-6)
    assert (short.hogging_peak_reached, short.sagging_peak_reached) == (False, False)
    full = smith.smith_ultimate(_flanges())
    assert (full.hogging_peak_reached, full.sagging_peak_reached) == (True, True)
    assert full.ultimate_moment_hogging_kn_m > 100 * short.ultimate_moment_hogging_kn_m


@pytest.mark.parametrize("layers", [None, [], [" "]])
def test_na17_appendages_need_explicit_hull_layers(tmp_path, layers):
    with pytest.raises(hull_ingest.HullIngestError, match="explicit hull layer list"):
        hull_ingest.ingest_3dm(
            tmp_path / "hull.3dm", tmp_path, layers=layers,
            appendage_layers={"rudder": ["Rudder"]},
        )


@pytest.mark.parametrize(
    "name, value",
    [
        ("wind_speed_m_s", -10.0), ("wind_speed_m_s", NAN), ("wind_force_coeff", 0.0),
        ("inflow_factor", NAN), ("windage_area_m2", NAN), ("rudder_angle_deg", NAN),
        ("rudder_angle_deg", 0.0), ("rudder_angle_deg", 100.0),
    ],
)
def test_nb05_threshold_speed_inputs(name, value):
    good = dict(
        wind_speed_m_s=10.0, windage_area_m2=2200, rudder_effective_area_m2=44.9,
        rudder_span_m=9.0,
    )
    assert envelope.threshold_speed_for_steerage(**good) == pytest.approx(1.47080, abs=1e-5)
    with pytest.raises(ValueError, match=name):
        envelope.threshold_speed_for_steerage(**{**good, name: value})


@pytest.mark.parametrize(
    "section, name",
    [
        ("environment", "wind_force_coeff"),
        ("loading", "inflow_factor_engine_off"), ("loading", "inflow_factor_engine_on"),
    ],
)
def test_nb05_workflow_needs_the_empirical_factors(section, name):
    data = resources.files("digitalmodel.naval_architecture.data")
    good = yaml.safe_load(
        data.joinpath("maneuvering_envelope_typical_ship.yml").read_text(encoding="utf-8")
    )["naval_arch"]["maneuvering_envelope"]
    validate_maneuvering_envelope_input(copy.deepcopy(good))
    target = good["environment"] if section == "environment" else good["loading_conditions"][0]
    del target[name]
    with pytest.raises(ValueError, match=f"{name} is required"):
        validate_maneuvering_envelope_input(good)


@pytest.mark.parametrize(
    "args", [(225.5, 32.26, 12.2, NAN), (225.5, 32.26, 12.2, -0.8), (225.5, 32.26, 12.2, 1.5),
             (225.5, NAN, 12.2, 0.8)]
)
def test_nb06_clarke_inputs(args):
    with pytest.raises(ValueError):
        envelope.clarke_derivatives(*args)


def test_nb06_discriminant_must_be_finite():
    derivatives = envelope.clarke_derivatives(225.5, 32.26, 12.2, 0.8)
    assert math.isfinite(envelope.course_stability_discriminant(derivatives))
    with pytest.raises(ValueError, match="course_stability_discriminant"):
        envelope.course_stability_discriminant({**derivatives, "Nr": NAN})


@pytest.mark.parametrize("angle", [170.0, -90.1, NAN])
def test_nb21_rudder_angle_beyond_90_deg_is_refused(angle):
    """At 170 deg the demand read 898 kNm, below the 2966 kNm at 35 deg."""
    good = dict(
        velocity_m_s=8, rho_kg_m3=1025, rudder_area_m2=40, rudder_span_m=9,
        rudder_angle_deg=35.0, stock_to_center_of_pressure_arm_m=1.0,
    )
    assert rudder.rudder_stock_torque(**good).rudder_stock_torque_abs_kNm > 2900
    with pytest.raises(ValueError, match="rudder_angle_deg"):
        rudder.rudder_stock_torque(**{**good, "rudder_angle_deg": angle})
