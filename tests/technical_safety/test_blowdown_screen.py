"""Blowdown need, wall heat-up and time to rupture against hand calculations.

Synthetic criteria and curves only: no current standard limit or material
strength is asserted. Closed-form comparators are noted on each test.
"""

import datetime as dt
import math

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.foam_system.sizing import Citation
from digitalmodel.technical_safety import (
    BlowdownNeedInputs,
    RuptureInputs,
    WallThermalInputs,
    get_criteria,
    screen_blowdown_need,
    screen_time_to_rupture,
)
from digitalmodel.technical_safety.blowdown_screen import STEFAN_BOLTZMANN
from digitalmodel.technical_safety.criteria import CitedValue, EditionCriteria

BASIS = Citation("Synthetic scenario", "1", "assumed input")
FLUX = CitedValue(
    value=100.0, unit="kW/m2", citation=Citation("Synthetic flux", "1", "fixture")
)
# rho c t = 7850 * 500 * 0.01 = 39,250 J/(m2 K); alpha q = 100,000 W/m2.
# Adiabatic heating rate = 100,000 / 39,250 = 2.5478 K/s.
RHO_C_T = 7850.0 * 500.0 * 0.01


def criteria(threshold=1.0, volume=6.0, delay=180.0, edition="test-A", keys=None):
    citation = Citation("Synthetic screening basis", edition, "arithmetic fixture")
    values = {
        "blowdown_inventory_threshold": CitedValue(
            value=threshold, unit="t", citation=citation
        ),
        "unmanned_exemption_volume": CitedValue(
            value=volume, unit="m3", citation=citation
        ),
        "manual_blowdown_start_delay": CitedValue(
            value=delay, unit="s", citation=citation
        ),
    }
    if keys is not None:
        values = {k: v for k, v in values.items() if k in keys}
    return EditionCriteria(
        standard=citation.standard, edition=edition, status="project", values=values
    )


def need(**changes):
    base = dict(
        hydrocarbon_inventory_t=2.0,
        hydrocarbon_volume_m3=10.0,
        normally_unmanned=False,
        initiation="manual",
    )
    return BlowdownNeedInputs(**(base | changes))


def wall(**changes):
    base = dict(
        wall_thickness_m=0.01,
        outside_diameter_m=0.51,
        density_kg_m3=7850.0,
        specific_heat_j_kg_k=500.0,
        thermal_conductivity_w_m_k=45.0,
        absorptivity=1.0,
        emissivity=0.0,
        convection_coefficient_w_m2_k=0.0,
        initial_temperature_c=20.0,
        sink_temperature_c=20.0,
        property_citation=BASIS,
    )
    return WallThermalInputs(**(base | changes))


# Strength falls linearly from 400 MPa at 20 degC to 0 at 820 degC:
# S(T) = 400 - 0.5 (T - 20). Hoop stress at 10 MPa: 10 * 0.50 / 0.02 = 250 MPa.
STRENGTH = ((20.0, 400.0), (820.0, 0.0))


def rupture(curve=((0.0, 10.0), (60.0, 2.0)), strength=STRENGTH):
    return RuptureInputs(
        initial_pressure_mpa=curve[0][1],
        depressuring_curve=curve,
        pressure_citation=BASIS,
        strength_curve=strength,
        strength_citation=BASIS,
    )


# ------------------------------------------------------------------------ need


def test_manned_inventory_above_threshold_requires_blowdown():
    result = screen_blowdown_need(need(), criteria())
    assert result.depressuring_required
    assert result.start_delay_s == 180.0
    assert result.manual_start_delay.citation.edition == "test-A"
    assert result.exemption_volume is None


def test_inventory_below_threshold_and_equal_to_threshold():
    assert not screen_blowdown_need(
        need(hydrocarbon_inventory_t=0.5), criteria()
    ).depressuring_required
    # Equality is screened as required (inclusivity not established from source).
    assert screen_blowdown_need(
        need(hydrocarbon_inventory_t=1.0), criteria()
    ).depressuring_required


def test_unmanned_exemption_inclusive_at_volume():
    exempt = screen_blowdown_need(
        need(normally_unmanned=True, hydrocarbon_volume_m3=6.0), criteria()
    )
    assert not exempt.depressuring_required
    assert exempt.exemption_volume.value == 6.0
    over = screen_blowdown_need(
        need(normally_unmanned=True, hydrocarbon_volume_m3=6.5), criteria()
    )
    assert over.depressuring_required


def test_automatic_initiation_has_no_delay_and_needs_no_delay_value():
    result = screen_blowdown_need(
        need(initiation="automatic"),
        criteria(keys={"blowdown_inventory_threshold"}),
    )
    assert result.start_delay_s == 0.0
    assert result.manual_start_delay is None


def test_missing_criteria_refused():
    with pytest.raises(ValueError, match="manual_blowdown_start_delay"):
        screen_blowdown_need(need(), criteria(keys={"blowdown_inventory_threshold"}))
    with pytest.raises(ValueError, match="unmanned_exemption_volume"):
        screen_blowdown_need(
            need(normally_unmanned=True),
            criteria(
                keys={"blowdown_inventory_threshold", "manual_blowdown_start_delay"}
            ),
        )


def test_switching_edition_changes_need_and_delay():
    strict = screen_blowdown_need(
        need(hydrocarbon_inventory_t=0.5),
        criteria(threshold=0.4, delay=120.0, edition="test-B"),
    )
    assert strict.depressuring_required
    assert strict.start_delay_s == 120.0
    assert strict.inventory_threshold.citation.edition == "test-B"


def test_historical_criteria_require_opt_in():
    historical = get_criteria("s_dp_001_1996_rev2")
    with pytest.raises(ValueError, match="superseded"):
        screen_blowdown_need(need(), historical)
    result = screen_blowdown_need(need(), historical, allow_test_criteria=True)
    assert result.inventory_threshold.value == 1.0
    assert result.start_delay_s == 180.0
    unmanned = screen_blowdown_need(
        need(normally_unmanned=True, hydrocarbon_volume_m3=5.0),
        historical,
        allow_test_criteria=True,
    )
    assert not unmanned.depressuring_required
    assert unmanned.exemption_volume.value == 6.0
    assert unmanned.exemption_volume.unit == "m3"


@pytest.mark.parametrize(
    "changes",
    [
        dict(hydrocarbon_inventory_t=-1.0),
        dict(hydrocarbon_volume_m3=math.nan),
        dict(normally_unmanned=1),
        dict(initiation="remote"),
    ],
)
def test_invalid_need_inputs_refused(changes):
    with pytest.raises(ValidationError):
        need(**changes)


# ------------------------------------------------------------------ heat-up


def test_adiabatic_heat_up_is_linear():
    # Closed form: T = T0 + alpha q t / (rho c t_w); 2.5478 K/s for 100 s.
    result = screen_time_to_rupture(
        wall(),
        rupture(curve=((0.0, 0.1),), strength=((0.0, 400.0), (2000.0, 400.0))),
        FLUX,
        start_delay_s=0.0,
        duration_s=100.0,
    )
    assert result.status == "no_rupture"
    assert result.wall_temperature_c[-1] == pytest.approx(
        20.0 + 1e5 * 100.0 / RHO_C_T, rel=1e-12
    )
    assert result.times_s[-1] == 100.0
    assert result.biot_number == 0.0


def test_convective_heat_up_matches_exponential_solution():
    # Closed form with eps = 0: T = Ts + (q/h)(1 - exp(-t/tau)), tau = rho c t / h.
    h = 50.0
    result = screen_time_to_rupture(
        wall(convection_coefficient_w_m2_k=h),
        rupture(curve=((0.0, 0.1),), strength=((0.0, 400.0), (3000.0, 400.0))),
        FLUX,
        start_delay_s=0.0,
        duration_s=600.0,
        time_step_s=2.0,
    )
    tau = RHO_C_T / h
    expected = 20.0 + (1e5 / h) * (1 - math.exp(-600.0 / tau))
    assert result.wall_temperature_c[-1] == pytest.approx(expected, rel=1e-9)
    # Bi = h t / k = 50 * 0.01 / 45 = 0.0111 < 0.1.
    assert result.biot_number == pytest.approx(50.0 * 0.01 / 45.0)
    assert result.lumped_model_valid


def test_radiative_wall_approaches_equilibrium():
    # Energy balance at steady state: alpha q = eps sigma (T^4 - Ts^4).
    t_eq = (1e5 / STEFAN_BOLTZMANN + 293.15**4) ** 0.25 - 273.15  # 880.44 degC
    result = screen_time_to_rupture(
        wall(emissivity=1.0),
        rupture(curve=((0.0, 0.1),), strength=((0.0, 400.0), (1500.0, 400.0))),
        FLUX,
        start_delay_s=0.0,
        duration_s=7200.0,
        time_step_s=5.0,
    )
    assert t_eq == pytest.approx(880.438, abs=1e-3)
    assert result.peak_wall_temperature_c == pytest.approx(t_eq, abs=0.01)
    assert result.peak_wall_temperature_c <= t_eq + 1e-9


# ------------------------------------------------------------------ rupture


def test_manual_delay_ruptures_at_full_pressure():
    # Pressure still 10 MPa at rupture (delay 180 s): sigma_h = 250 MPa.
    # S(T) = 250 at T = 320 degC; t = 300 K * 39,250 / 100,000 = 117.75 s.
    result = screen_time_to_rupture(
        wall(), rupture(), FLUX, start_delay_s=180.0, duration_s=600.0
    )
    assert result.status == "rupture"
    assert result.time_to_rupture_s == pytest.approx(117.75, rel=1e-9)
    assert result.hoop_stress_mpa[0] == pytest.approx(250.0)


def test_immediate_blowdown_delays_rupture():
    # Pressure falls 10 -> 2 MPa in 60 s; sigma_h = 50 MPa thereafter.
    # S(T) = 50 at T = 720 degC; t = 700 * 39,250 / 100,000 = 274.75 s.
    result = screen_time_to_rupture(
        wall(), rupture(), FLUX, start_delay_s=0.0, duration_s=600.0
    )
    assert result.status == "rupture"
    assert result.time_to_rupture_s == pytest.approx(274.75, rel=1e-9)
    assert result.pressure_mpa[-1] == pytest.approx(2.0)


def test_no_rupture_within_duration_and_curve_range_exceeded():
    short = screen_time_to_rupture(
        wall(), rupture(), FLUX, start_delay_s=0.0, duration_s=200.0
    )
    assert short.status == "no_rupture"
    assert short.time_to_rupture_s is None
    # Curve to 600 degC only: at 2 MPa the wall leaves the range before rupture.
    capped = screen_time_to_rupture(
        wall(),
        rupture(strength=((20.0, 400.0), (600.0, 110.0))),
        FLUX,
        start_delay_s=0.0,
        duration_s=600.0,
    )
    assert capped.status == "strength_curve_exceeded"
    assert capped.time_to_rupture_s is None
    assert capped.peak_wall_temperature_c <= 600.0
    # 580 K at 2.5478 K/s = 227.6 s; the stop is the first step past it.
    assert capped.stop_time_s == pytest.approx(228.0)


def test_blowdown_chain_with_historical_criteria():
    historical = get_criteria("s_dp_001_1996_rev2")
    manual = screen_blowdown_need(need(), historical, allow_test_criteria=True)
    automatic = screen_blowdown_need(
        need(initiation="automatic"), historical, allow_test_criteria=True
    )
    flux = historical.require("jet_peak", allow_test_criteria=True)  # 250 kW/m2
    slow = screen_time_to_rupture(
        wall(), rupture(), flux, start_delay_s=manual.start_delay_s, duration_s=900.0
    )
    fast = screen_time_to_rupture(
        wall(), rupture(), flux, start_delay_s=automatic.start_delay_s, duration_s=900.0
    )
    # 300 K * 39,250 / 250,000 = 47.1 s; 700 K * 39,250 / 250,000 = 109.9 s.
    assert slow.time_to_rupture_s == pytest.approx(47.1)
    assert fast.time_to_rupture_s == pytest.approx(109.9)
    assert fast.incident_flux.citation.clause == "11.3, step 3"


@pytest.mark.parametrize(
    "kwargs",
    [
        dict(curve=((5.0, 10.0), (60.0, 2.0))),
        dict(curve=((0.0, 10.0), (0.0, 2.0))),
        dict(curve=((0.0, 10.0), (60.0, -1.0))),
        dict(strength=((20.0, 400.0),)),
        dict(strength=((20.0, 400.0), (10.0, 300.0))),
        dict(strength=((20.0, math.nan), (100.0, 300.0))),
    ],
)
def test_bad_curves_refused(kwargs):
    with pytest.raises((ValueError, ValidationError)):
        rupture(**kwargs)


@pytest.mark.parametrize(
    "changes",
    [
        dict(wall_thickness_m=0.3),
        dict(absorptivity=0.0),
        dict(emissivity=1.5),
        dict(initial_temperature_c=-300.0),
        dict(property_citation=dict(standard="", edition="1", clause="x")),
    ],
)
def test_bad_wall_inputs_refused(changes):
    with pytest.raises((ValueError, ValidationError)):
        wall(**changes)


@pytest.mark.parametrize(
    "kwargs",
    [
        dict(start_delay_s=-1.0, duration_s=60.0),
        dict(start_delay_s=0.0, duration_s=0.0),
        dict(start_delay_s=0.0, duration_s=60.0, time_step_s=120.0),
        dict(start_delay_s=math.inf, duration_s=60.0),
        dict(start_delay_s=math.nan, duration_s=60.0),
        dict(start_delay_s=None, duration_s=60.0),
        dict(start_delay_s=True, duration_s=60.0),
        dict(start_delay_s=np.bool_(False), duration_s=60.0),
        dict(start_delay_s=np.timedelta64(1, "s"), duration_s=60.0),
        dict(start_delay_s=dt.timedelta(seconds=1), duration_s=60.0),
        dict(start_delay_s=1j, duration_s=60.0),
        dict(start_delay_s="1", duration_s=60.0),
        dict(start_delay_s=np.ma.masked, duration_s=60.0),
        dict(start_delay_s=0.0, duration_s=np.datetime64("2026-01-01")),
    ],
)
def test_bad_run_settings_refused(kwargs):
    with pytest.raises(ValueError):
        screen_time_to_rupture(wall(), rupture(), FLUX, **kwargs)


def test_wrong_flux_unit_refused():
    energy = CitedValue(value=14.0, unit="MJ", citation=BASIS)
    with pytest.raises(ValueError, match="kW/m2"):
        screen_time_to_rupture(
            wall(), rupture(), energy, start_delay_s=0.0, duration_s=60.0
        )


@pytest.mark.parametrize("delay, strength", [
    (117.9, STRENGTH), (180, [(20, 400), (320.5, 249.75)]),
])
def test_rupture_before_pressure_or_strength_boundary(delay, strength):
    result = screen_time_to_rupture(
        wall(), rupture(strength=strength), FLUX, start_delay_s=delay, duration_s=200
    )
    assert result.status == "rupture"
    assert result.time_to_rupture_s == pytest.approx(300 * RHO_C_T / 1e5)


def test_coarse_step_resolves_convective_rupture():
    thin = wall(wall_thickness_m=0.0012, outside_diameter_m=0.0612,
                density_kg_m3=8000, convection_coefficient_w_m2_k=200)
    result = screen_time_to_rupture(
        thin, rupture(), FLUX, start_delay_s=180, duration_s=60, time_step_s=60
    )
    # Capacity/h = 24 s. At 320 C the wall has risen 300 of 500 K.
    assert result.time_to_rupture_s == pytest.approx(24 * math.log(2.5), rel=1e-8)


@pytest.mark.parametrize("initial", [20.2, 19.0])
def test_initial_strength_boundary_and_peak(initial):
    result = screen_time_to_rupture(
        wall(initial_temperature_c=initial), rupture(strength=[(20.2, 240), (620, 100)]),
        FLUX, start_delay_s=180, duration_s=200,
    )
    assert result.peak_wall_temperature_c == pytest.approx(initial)
    if initial == 20.2:
        assert result.time_to_rupture_s == 0  # hoop stress 250 MPa > 240 MPa
    else:
        assert result.status == "strength_curve_exceeded"


def test_positive_inventory_needs_volume():
    with pytest.raises(ValueError, match="volume"):
        screen_blowdown_need(need(normally_unmanned=True, hydrocarbon_volume_m3=0), criteria())


@pytest.mark.parametrize("step", [1.0, 0.25])
def test_rupture_inside_a_step_with_both_ends_below_strength(step):
    # Review round 2, point 1. Stress - strength =
    # 250 - 200 t/24 - 255.37 + 250 (1 - exp(-t/24)) MPa; it peaks at
    # t = 24 ln 1.25 = 5.3554 s with +0.00129 MPa, first zero 5.2693058 s.
    thin = wall(wall_thickness_m=0.0012, outside_diameter_m=0.0612,
                density_kg_m3=8000, convection_coefficient_w_m2_k=200)
    result = screen_time_to_rupture(
        thin, rupture(curve=((0.0, 10.0), (24.0, 2.0)), strength=((20.0, 255.37), (520.0, 5.37))),
        FLUX, start_delay_s=0, duration_s=30, time_step_s=step,
    )

    def gap(t):
        return -5.37 - 200 * t / 24 + 250 * (1 - math.exp(-t / 24))

    lo, hi = 5.0, 24 * math.log(1.25)
    for _ in range(80):
        lo, hi = ((lo + hi) / 2, hi) if gap((lo + hi) / 2) < 0 else (lo, (lo + hi) / 2)
    assert result.status == "rupture"
    assert result.time_to_rupture_s == pytest.approx(hi, abs=1e-5)
    assert result.time_to_rupture_s <= result.stop_time_s <= 24 * math.log(1.25) + 1e-6


@pytest.mark.parametrize("step", [1.0, 0.25])
def test_collinear_strength_knot_preserves_convective_rupture(step):
    thin = wall(wall_thickness_m=0.0012, outside_diameter_m=0.0612,
                density_kg_m3=8000, convection_coefficient_w_m2_k=200)
    result = screen_time_to_rupture(
        thin, rupture(curve=[(0, 10), (24, 2)],
                      strength=[(20, 255.37), (100, 215.37), (520, 5.37)]),
        FLUX, start_delay_s=0, duration_s=30, time_step_s=step,
    )
    # Same linear strength law and first root as the two-point case above.
    assert result.status == "rupture"
    assert result.time_to_rupture_s == pytest.approx(5.269305804, abs=1e-5)
    knot = result.wall_temperature_c.index(100)
    # T(t) = 20 + 500 (1 - exp(-t/24)).
    assert result.times_s[knot] == pytest.approx(-24 * math.log1p(-80 / 500), abs=1e-8)


def test_cooling_reaches_knot_on_integrated_trajectory():
    thin = wall(wall_thickness_m=0.0012, outside_diameter_m=0.0612,
                density_kg_m3=8000, convection_coefficient_w_m2_k=200,
                initial_temperature_c=620)
    result = screen_time_to_rupture(
        thin, rupture(strength=[(520, 400), (600, 400), (620, 400)]),
        FLUX, start_delay_s=0, duration_s=10,
    )
    # T(t) = 520 + 100 exp(-t/24) falls to 600 when exp(-t/24) = 0.8.
    knot = result.wall_temperature_c.index(600)
    assert result.times_s[knot] == pytest.approx(24 * math.log(1.25), abs=1e-8)


def test_rupture_accepts_integer_curve_and_rechecks_copied_models():
    inputs = rupture(curve=np.array([[0, 10], [24, 2]], dtype=np.int32))
    settings = dict(start_delay_s=0, duration_s=30)
    for invalid in (True, np.bool_(True), np.ma.masked, None, math.nan, 1j,
                    "bad", np.timedelta64(1, "ns"), np.datetime64("2026-01-01")):
        for w, r, flux in (
            (wall().model_copy(update={"initial_temperature_c": invalid}), inputs, FLUX),
            (wall(), inputs.model_copy(update={"strength_curve": [(20, 400), (520, invalid)]}), FLUX),
            (wall(), inputs, FLUX.model_copy(update={"value": invalid})),
        ):
            with pytest.raises(ValueError):
                screen_time_to_rupture(w, r, flux, **settings)


def test_numpy_integer_run_settings_match_floats():
    plain = screen_time_to_rupture(wall(), rupture(), FLUX, start_delay_s=117.9, duration_s=200.0)
    numpy = screen_time_to_rupture(
        wall(), rupture(), FLUX, start_delay_s=np.float64(117.9), duration_s=np.int32(200),
        time_step_s=np.int64(1),
    )
    assert numpy.time_to_rupture_s == plain.time_to_rupture_s
