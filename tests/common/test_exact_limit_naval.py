"""Exact-limit verdicts of the naval architecture checks."""

import pytest

from digitalmodel.hydrodynamics.propeller_rudder import RudderGeometry, VesselPropulsion
from digitalmodel.naval_architecture import compliance as cmp
from digitalmodel.naval_architecture import damage_stability as ds
from digitalmodel.naval_architecture import damage_stability_screening as dss
from digitalmodel.naval_architecture import floating_platform_stability as fps
from digitalmodel.naval_architecture import hull_girder_screening as hgs
from digitalmodel.naval_architecture import hull_girder_strength as hgst
from digitalmodel.naval_architecture import imo_weather_criterion as imo
from digitalmodel.naval_architecture import inclining_experiment as inc
from digitalmodel.naval_architecture import loading_computer as lc
from digitalmodel.naval_architecture import maneuvering_envelope as me
from digitalmodel.naval_architecture import scantlings as sc
from digitalmodel.naval_architecture import vessel_stability_screening as vss
from digitalmodel.naval_architecture.ballast_transfer_screen import TankState, _capacity_result

from tests.common.limit_probe import Probe, assert_exact_limit

NA = "naval_architecture."
CITE = dss.Citation("Synthetic basis", "2026", "1")


# Compliance: lengths in m; each probe moves one input through its limit.
def _beam_draft(r):
    return cmp.check_beam_draft_ratio(r * 10.0, 10.0)["pass"]


def _length_beam(r):
    return cmp.check_length_beam_ratio(r * 20.0, 20.0)["pass"]


def _disp_lwl(r):
    # r is the ratio in long tons and feet (#6241); L 100 m = 328.084 ft.
    displacement_t = r * 1.0160469088 * (0.01 * 100.0 / 0.3048) ** 3
    return cmp.check_displacement_lwl_ratio(displacement_t, 100.0)["pass"]


# Damage stability screening: GM and heel limits.
def _damage_heel(heel):
    result = dss.evaluate_damage_case(
        "c", "direct", 1000.0, 2.0, dss.DamageCriteria(CITE, min_gm_m=0.5), heel, 10.0)
    return result.passed


# Floating platform: one spar curve whose points move one criterion each.
def _spar(gm=3.0, g15=0.3, g30=0.38, peak=(36.0, 0.6), g40=0.6):
    curve = [(0.0, 0.0), (15.0, g15), (30.0, g30), peak, (40.0, g40), (50.0, 0.0)]
    curve.sort(key=lambda p: p[0])
    wind = fps.compute_wind_heel(1.0, 100.0, 10.0, 1000.0, 5.0)
    return fps.check_intact_stability("spar", gm, curve, wind).intact


def _wind_heel(pressure):
    return fps.compute_wind_heel(pressure, 100.0, 10.0, 1000.0, 1.0).passing


# Loading computer: 90 m box barge.
HULL = lc.BoxHull(length_m=90.0, beam_m=27.0, depth_m=6.0)
ITEMS = [lc.WeightItem("lightship", 2500.0, 45.0, 3.0, length_m=90.0),
         lc.WeightItem("cargo_fwd", 1500.0, 63.0, 4.5, length_m=24.0),
         lc.WeightItem("cargo_aft", 1500.0, 27.0, 4.5, length_m=24.0),
         lc.WeightItem("ballast", 500.0, 45.0, 1.0, length_m=30.0)]
EQ = lc.solve_equilibrium(HULL, ITEMS, 1.025)


def _lc_damage(z):
    # Remaining waterplane 805 m² gives 7.27 m draft and KM about 4.78 m.
    # Vary KG across the residual GM floor without first submerging the deck.
    hull = lc.BoxHull(length_m=90.0, beam_m=10.0, depth_m=10.0)
    items = [lc.WeightItem("lightship", 2500.0, 45.0, z, length_m=90.0), *ITEMS[1:]]
    eq = lc.solve_equilibrium(hull, items, 1.025)
    case = lc.DamageCase("d", length_m=10.0, x_center_m=45.0, permeability=0.95)
    return lc.damage_stability(hull, eq, case, 1.025).screening_status == "pass"


def _lc_strength(allowable):
    return lc.longitudinal_strength(HULL, ITEMS, EQ, 51, allowable).screening_status == "pass"


# Manoeuvring: Soding rudder authority for a 225 m tanker.
_AR = 12.2 * 225.5 / 100.0 * (1.0 + 25.0 * (32.26 / 225.5) ** 2)
_VESSEL = VesselPropulsion(D=7.0, kt_coeffs=(0.35, -0.30), t=0.2, w=0.25, C_rp=0.5)
_RUDDER = RudderGeometry(area=_AR, aspect_ratio=1.80, x_R=0.6 * 225.5)


def _heading(moment):
    return me.rudder_angle_to_hold_heading(
        current_yaw_moment_Nm=moment, ship_speed_m_s=1.0, shaft_speed_rev_s=1.2,
        vessel=_VESSEL, rudder=_RUDDER).can_hold_heading


def _turning(which):
    def run(ratio):
        a, td = (ratio, 3.0) if which == "a" else (3.0, ratio)
        v = me.imo_turning_compliance(a * 100.0, td * 100.0, 100.0, water_depth_m=100.0,
                                      draft_m=10.0)
        return v.advance_pass if which == "a" else v.tactical_diameter_pass
    return run


def _fit(**kw):
    base = dict(moments_t_m=(-1.0, 1.0), tangents=(-0.01, 0.01), slope_per_t_m=0.01,
                intercept=0.0, slope_stderr_per_t_m=0.0, residuals=(0.0, 0.0),
                r_squared=1.0, min_r_squared=0.99, max_heel_deg=1.0)
    return inc.IncliningFit(**{**base, **kw}).passed


def _tanks(required_signed):
    a = TankState("a", 0.0, 10.0, 100.0)
    b = TankState("b", 10.0, 0.0, 100.0)
    return _capacity_result(a, b, required_signed).capacity_feasible


PROBES = [
    Probe(NA + "ballast_transfer_screen", _tanks, 5.0, 20.0, "ballast_capacity"),
    Probe(NA + "compliance", lambda f: cmp.check_min_freeboard(f, 100.0)["pass"], 5.0, 0.1,
          "freeboard"),
    Probe(NA + "compliance", _beam_draft, 3.0, 8.0, "beam_draft_max"),
    Probe(NA + "compliance", _beam_draft, 3.0, 1.0, "beam_draft_min"),
    Probe(NA + "compliance", _length_beam, 6.0, 15.0, "length_beam_max"),
    Probe(NA + "compliance", _length_beam, 6.0, 2.0, "length_beam_min"),
    Probe(NA + "compliance", lambda d: cmp.check_draft_depth_ratio(d, 10.0)["pass"], 5.0, 9.5,
          "draft_depth"),
    Probe(NA + "compliance",
          lambda z: cmp.check_section_modulus(100.0, 20.0, 8.0, 0.7, z)["pass"], 3e6, 1.0,
          "section_modulus"),
    Probe(NA + "compliance", _disp_lwl, 300.0, 1000.0, "disp_lwl_max"),
    Probe(NA + "compliance", _disp_lwl, 300.0, 5.0, "disp_lwl_min"),
    Probe(NA + "compliance", lambda d: cmp.check_propeller_immersion(d, 4.0)["pass"], 10.0, 4.0,
          "propeller_immersion"),
    Probe(NA + "compliance", lambda t: cmp.check_max_trim(t, 100.0)["pass"], 0.5, 3.0, "max_trim"),
    Probe(NA + "damage_stability", lambda v: ds._minimum("m", v, 0.15, "m")["pass"], 1.0, 0.01,
          "ds_minimum"),
    Probe(NA + "damage_stability_screening", _damage_heel, 5.0, 15.0, "damage_heel"),
    Probe(NA + "floating_platform_stability", _wind_heel, 1.0, 10.0, "wind_heel"),
    Probe(NA + "floating_platform_stability", lambda x: _spar(g30=x), 0.38, 0.2, "spar_gz30"),
    Probe(NA + "floating_platform_stability", lambda x: _spar(g15=x), 0.3, 0.1, "spar_area30"),
    Probe(NA + "floating_platform_stability",
          lambda x: _spar(g15=0.22, peak=(36.0, 0.42), g40=x), 1.0, 0.0, "spar_area40"),
    Probe(NA + "floating_platform_stability", lambda x: _spar(peak=(36.0, x), g40=0.3), 0.8, 0.38,
          "spar_max_gz"),
    Probe(NA + "floating_platform_stability", lambda x: _spar(peak=(x, 0.6)), 38.0, 32.0,
          "spar_angle_max"),
    Probe(NA + "floating_platform_stability", lambda x: _spar(gm=x), 3.0, 1.0, "spar_gm"),
    Probe(NA + "hull_girder_screening", lambda u: hgs._row_status([u], 1.0) == "pass", 0.5, 2.0,
          "row_status"),
    Probe(NA + "hull_girder_strength", lambda m: hgst.section_modulus_check(m, 1.0, 235.0).passes,
          1.0, 1e9, "section_modulus_check"),
    Probe(NA + "hull_girder_strength",
          lambda m: hgst.ultimate_strength_check(m, 1000.0, 1e6).passes, 1.0, 1e6, "ultimate"),
    Probe(NA + "imo_weather_criterion",
          lambda x: imo._row("k", "d", x, 1.0, "<=", "u")["pass"], 0.5, 2.0, "imo_row_max"),
    Probe(NA + "imo_weather_criterion",
          lambda x: imo._row("k", "d", x, 1.0, ">=", "u")["pass"], 2.0, 0.5, "imo_row_min"),
    Probe(NA + "inclining_experiment", lambda r: _fit(r_squared=r), 1.0, 0.9, "incl_r2"),
    Probe(NA + "inclining_experiment",
          lambda t: _fit(tangents=(-t, t)), 0.01, 0.1, "incl_heel"),
    Probe(NA + "loading_computer", _lc_damage, 5.0, 5.8, "lc_damage_gm"),
    Probe(NA + "loading_computer", _lc_strength, 1e5, 1.0, "lc_strength"),
    Probe(NA + "maneuvering_envelope", _turning("a"), 3.0, 6.0, "turning_advance"),
    Probe(NA + "maneuvering_envelope", _turning("td"), 3.0, 7.0, "turning_td"),
    Probe(NA + "maneuvering_envelope", _heading, 1e5, 1e9, "heading_hold"),
    Probe(NA + "scantlings",
          lambda t: sc.check_minimum_plate_thickness(t, 100.0, "bottom")["pass"], 50.0, 1.0,
          "min_plate"),
    Probe(NA + "scantlings",
          lambda t: sc.check_plate_thickness_pressure(t, 0.6, 2.0, 50.0, 150.0)["pass"], 50.0,
          1.0, "plate_pressure"),
    Probe(NA + "scantlings",
          lambda z: sc.check_stiffener_section_modulus(z, 0.6, 2.0, 50.0, 150.0)["pass"], 1e4,
          1.0, "stiffener"),
    Probe(NA + "vessel_stability_screening",
          lambda x: vss._evaluate("k", "d", x, 1.0, "u", "<=", CITE).passed, 0.5, 2.0, "vss_max"),
    Probe(NA + "vessel_stability_screening",
          lambda x: vss._evaluate("k", "d", x, 1.0, "u", ">=", CITE).passed, 2.0, 0.5, "vss_min"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)
