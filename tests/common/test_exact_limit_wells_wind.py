"""Exact-limit verdicts of the code checks, drilling, casing and wind checks."""

import math
from types import SimpleNamespace as NS

import pytest

from digitalmodel.bha_database import calcs as bha
from digitalmodel.code_checks import dnv_os_f101 as f101
from digitalmodel.code_checks import stored_energy as se
from digitalmodel.code_checks.storage_tanks import ifrt, one_foot
from digitalmodel.well.drilling import dual_gradient as dg
from digitalmodel.well.tubulars import casing_design as cd
from digitalmodel.well.tubulars.casing import casing as build_casing
from digitalmodel.well.tubulars.sucker_rod import sucker_rod
from digitalmodel.wind import vortex

from tests.common.limit_probe import Probe, assert_exact_limit


class _Q:
    def __init__(self, v):
        self.v = v

    def to(self, unit):
        return self.v


def _wob(planned):
    asm = NS(planned_wob=_Q(planned), wob_margin=_Q(0.1))
    return bha.wob_advisory(asm, 1000.0, 0.8, [])[0]["state"] == "WITHIN_ASSUMED_LIMIT"


def _wob_message(planned):
    asm = NS(planned_wob=_Q(planned), wob_margin=_Q(0.1))
    return not bha.wob_advisory(asm, 1000.0, 0.8, [])[1]


def _vent(**changes):
    vent = ifrt.RatedVent(1000.0, 0.5, 0.1, "s")
    kw = dict(required_in_nm3_h=500.0, required_out_nm3_h=500.0, in_margin_nm3_h=0.0,
              out_margin_nm3_h=0.0, pressure_margin_kpa=0.2, vacuum_margin_kpa=0.2,
              pressure_vent=vent, vacuum_vent=vent, basis=None)
    return ifrt.NormalVentResult(**{**kw, **changes})


def _capacity(field):
    return lambda x: _vent(**{field: ifrt.RatedVent(x, 0.5, 0.1, "s")}).capacity_sufficient


def _limits(field):
    return lambda m: _vent(**{field: m}).pressure_limits_satisfied


def _plate(x):
    material = one_foot.MaterialAllowables("m", 150.0, 170.0, "s")
    basis = one_foot.OneFootBasis(4.9, 0.3, None, None, "s")
    tank = one_foot.TankDesign(20.0, (2.0,), 2.0, 2.0, 1.0, 1.0, 7850.0, (x,), material, basis)
    try:
        return one_foot._course(tank, 1, 0.0, 2.0).selected_mm == x
    except ValueError:
        return False


def _lcc(moment):
    return f101.local_buckling_lcc(moment, 0.0, 0.0, 0.0, 1e6, 1e7, 1e7).passes


def _propagation(pressure):
    return not f101.propagation_check(pressure, 0.5, 0.02, 450e6).propagates


def _vortex(limit):
    return not vortex.vortex_check(
        speed=1.0, diameter=1.0, natural_frequency=1.0, mass_per_length=100.0, rho=1025.0,
        strouhal=0.2, lock_in_band=(0.8, 1.2), log_decrement=0.1, scruton_limit=limit).lock_in


CASING = build_casing("P110", od_in=5.5, weight_ppf=23.0)
TD = 10_000.0
ROD = sucker_rod("D", 0.875)


def _interval(fracture):
    window = dg.DrillingWindow(depths_ft=[2000.0, 3000.0], pore_emw_ppg=[10.0, 10.0],
                               fracture_emw_ppg=[fracture, fracture])
    screen = dg.DualGradientScreen(water_depth_ft=500.0, window=window)
    return screen._interval_feasible("conventional", [2500.0])[0]


def _collapse_derated(mud):
    return cd.check_collapse(CASING, cd.fluid_column_profile(mud, TD), TD, weight_ppf=23.0).passes


def _collapse_plain(mud):
    return cd.check_collapse(CASING, cd.fluid_column_profile(mud, TD), TD).passes


def _triaxial(extra):
    internal, external = cd.fluid_column_profile(10.0, TD), cd.fluid_column_profile(10.0, TD)
    return cd.check_triaxial(CASING, internal, external, 23.0, TD, 10.0, extra).passes


PROBES = [
    Probe("bha_database.calcs", _wob, 500.0, 2000.0, "wob_state"),
    Probe("bha_database.calcs", _wob_message, 500.0, 2000.0, "wob_message"),
    Probe("code_checks.dnv_os_f101", _lcc, 1e4, 1e7, "f101_lcc"),
    Probe("code_checks.dnv_os_f101", _propagation, 1e5, 1e8, "f101_propagation"),
    Probe("code_checks.storage_tanks.ifrt", _capacity("vacuum_vent"), 2000.0, 100.0, "vent_in"),
    Probe("code_checks.storage_tanks.ifrt", _capacity("pressure_vent"), 2000.0, 100.0, "vent_out"),
    Probe("code_checks.storage_tanks.ifrt", _limits("pressure_margin_kpa"), 0.5, -0.5,
          "pressure_margin"),
    Probe("code_checks.storage_tanks.ifrt", _limits("vacuum_margin_kpa"), 0.5, -0.5,
          "vacuum_margin"),
    Probe("code_checks.storage_tanks.one_foot", _plate, 50.0, 1.0, "plate"),
    Probe("wind.vortex", _vortex, 0.001, 1.0, "scruton"),
    Probe("well.drilling.dual_gradient", _interval, 12.0, 10.2, "interval_feasible"),
    Probe("well.tubulars.casing_design", _collapse_derated, 8.0, 40.0, "collapse_derated"),
    Probe("well.tubulars.casing_design", _collapse_plain, 8.0, 40.0, "collapse_plain"),
    Probe("well.tubulars.casing_design",
          lambda x: cd.check_tension(CASING, 23.0, TD, 10.0, x).passes, 0.0, 1e7, "tension"),
    Probe("well.tubulars.casing_design", _triaxial, 0.0, 1e7, "triaxial"),
    Probe("well.tubulars.casing_design", lambda t: cd.grade_sour_ok("P110", t), 200.0, 100.0,
          "sour"),
    Probe("well.tubulars.sucker_rod",
          lambda load: ROD.goodman_check(load, 0.0)["passes"], 5_000.0, 40_000.0, "goodman"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)


def test_stored_energy_strict_threshold():
    energy = se.stored_energy(1.0, 1e6, "gas").energy_j
    for threshold in (1.0, math.nextafter(energy, 0), energy, math.nextafter(energy, math.inf), 1e9):
        result = se.stored_energy(1.0, 1e6, "gas", threshold_j=threshold)
        assert result.exceeds_threshold is (energy > threshold)
