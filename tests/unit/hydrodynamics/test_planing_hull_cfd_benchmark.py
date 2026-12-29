"""Benchmark: public calm-water CFD of an 18 m planing craft at 25 kn (issue 4661).

The case file docs/benchmarks/planing_hull_cfd_18m_25kn/benchmark.yml holds the
published numbers, the unpublished particulars and the recorded comparison.

The planing_hull module is a seakeeping perturbation model. It does not solve
the calm-water equilibrium and has no resistance, friction or wetted-surface
model, so total resistance, the pressure/friction split, trim, heave and wetted
surface are not predicted. These tests check what can be compared:

* the published numbers agree with each other;
* the solver gives zero heave and pitch in calm water (no steady trim or heave);
* the solver's mass estimate and the strip model's planing lift against the
  displacement implied by the published forces (Savitsky simplified balance);
* the published friction against the ITTC-1957 line, as a plausibility check
  of the CFD value.
"""

import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.planing_hull.geometry import PlaningHullGeometry
from digitalmodel.hydrodynamics.planing_hull.solver import (
    PlaningMotionSolver,
    compute_rao,
)
from digitalmodel.hydrodynamics.planing_hull.strip_model import PlaningStripModel

CASE_PATH = (
    Path(__file__).resolve().parents[3]
    / "docs"
    / "benchmarks"
    / "planing_hull_cfd_18m_25kn"
    / "benchmark.yml"
)
KNOT_M_S = 1852.0 / 3600.0  # exact by definition of the international knot


@pytest.fixture(scope="module")
def case():
    with CASE_PATH.open(encoding="utf-8") as handle:
        return yaml.safe_load(handle)


def _speed(case):
    return case["published"]["speed_kn"] * KNOT_M_S


def _geometry(case, beam, deadrise):
    pub = case["published"]
    asm = case["assumptions"]
    length = pub["craft_length_m"]
    return PlaningHullGeometry(
        length=length,
        beam=beam,
        deadrise=deadrise,
        chine_height=asm["placeholder_chine_height_m"],
        lcg=asm["placeholder_lcg_fraction_of_length"] * length,
    )


def _implied_displacement_n(case):
    """Savitsky simplified balance: RT = W tan(tau) + Rf / cos(tau)."""
    pub = case["published"]
    tau = math.radians(pub["trim_deg"])
    rt = pub["total_resistance_kN"] * 1e3
    rf = pub["friction_resistance_kN"] * 1e3
    return (rt - rf / math.cos(tau)) / math.tan(tau)


def _assumed_hulls(case):
    asm = case["assumptions"]
    for beam in asm["beam_range_m"]:
        for deadrise in asm["deadrise_range_deg"]:
            yield beam, deadrise


def test_case_records_what_is_not_published(case):
    missing = " ".join(case["not_published"]).lower()
    for item in ("beam", "displacement", "deadrise", "lcg", "validation"):
        assert item in missing


def test_published_values_are_self_consistent(case):
    pub = case["published"]
    tol = case["comparison"]["consistency"]
    rt = pub["total_resistance_kN"]
    assert pub["pressure_resistance_kN"] + pub[
        "friction_resistance_kN"
    ] == pytest.approx(rt, abs=tol["resistance_sum_abs_tol_kN"])
    assert 100.0 * pub["pressure_resistance_kN"] / rt == pytest.approx(
        pub["pressure_share_pct"], abs=tol["share_abs_tol_pct"]
    )
    assert 100.0 * pub["friction_resistance_kN"] / rt == pytest.approx(
        pub["friction_share_pct"], abs=tol["share_abs_tol_pct"]
    )
    effective_power_kw = rt * _speed(case)
    assert effective_power_kw == pytest.approx(
        pub["effective_power_kW"], rel=tol["effective_power_rel_tol"]
    )


def test_length_froude_number(case):
    rec = case["comparison"]["length_froude_number"]
    g = case["assumptions"]["gravity_m_s2"]
    fn = _speed(case) / math.sqrt(g * case["published"]["craft_length_m"])
    assert fn == pytest.approx(rec["value"], abs=rec["abs_tol"])


def test_calm_water_solver_run_has_no_steady_trim_or_heave(case):
    """The solver cannot reproduce the published 4.26 deg trim or 0.156 m heave."""
    rec = case["comparison"]["calm_water_solver_run"]
    speed = _speed(case)
    dt = case["source"]["setup"]["time_step_s"]
    for beam, deadrise in _assumed_hulls(case):
        geometry = _geometry(case, beam, deadrise)
        solver = PlaningMotionSolver(geometry, dt=dt)
        _, heave, pitch = solver.integrate(
            speed=speed,
            wave_freq=1.0,
            wave_steepness=0.0,
            t_total=rec["simulated_time_s"],
        )
        assert np.max(np.abs(heave)) == rec["max_abs_heave_m"]
        assert np.max(np.abs(pitch)) == rec["max_abs_pitch_rad"]
        rao = compute_rao(geometry, speed=speed, wave_freq=1.0, wave_steepness=0.0)
        assert (rao.heave_rao, rao.pitch_rao) == (0.0, 0.0)
        # Published values are nonzero, so they are outside what the solver returns.
        assert case["published"]["trim_deg"] > 0.0
        assert case["published"]["dynamic_heave_m"] != 0.0


def test_implied_displacement(case):
    rec = case["comparison"]["implied_displacement"]
    g = case["assumptions"]["gravity_m_s2"]
    mass_t = _implied_displacement_n(case) / g / 1e3
    assert mass_t == pytest.approx(rec["value_t"], rel=rec["rel_tol"])


def test_solver_mass_estimate_against_implied_displacement(case):
    rec = case["comparison"]["solver_mass_estimate"]
    g = case["assumptions"]["gravity_m_s2"]
    rho = case["assumptions"]["water_density_kg_m3"]
    implied_t = _implied_displacement_n(case) / g / 1e3
    masses_t = [
        PlaningMotionSolver(_geometry(case, b, d), rho=rho)._mass / 1e3
        for b, d in _assumed_hulls(case)
    ]
    assert min(masses_t) == pytest.approx(rec["min_t"], rel=rec["rel_tol"])
    assert max(masses_t) == pytest.approx(rec["max_t"], rel=rec["rel_tol"])
    assert min(masses_t) / implied_t == pytest.approx(rec["min_ratio_to_implied_displacement"], rel=rec["rel_tol"])


def test_strip_planing_lift_at_published_trim(case):
    rec = case["comparison"]["strip_planing_lift_at_published_trim"]
    pub = case["published"]
    asm = case["assumptions"]
    g = asm["gravity_m_s2"]
    speed = _speed(case)
    tau = math.radians(pub["trim_deg"])
    implied_t = _implied_displacement_n(case) / g / 1e3

    lifts_t = []
    for beam, deadrise in _assumed_hulls(case):
        geometry = _geometry(case, beam, deadrise)
        strips = PlaningStripModel(geometry, rho=asm["water_density_kg_m3"])
        lift_per_length = strips.planing_lift_per_length(speed, tau, wetted_length=0.0)
        # Projected planform from the published wetted surface; dividing by the
        # beam turns the per-length lift into a total over the planform length.
        planform_m2 = pub["wetted_surface_m2"] * math.cos(math.radians(deadrise))
        lifts_t.append(lift_per_length * planform_m2 / beam / g / 1e3)

    assert min(lifts_t) == pytest.approx(rec["min_t"], rel=rec["rel_tol"])
    assert max(lifts_t) == pytest.approx(rec["max_t"], rel=rec["rel_tol"])
    low, high = rec["ratio_to_implied_displacement"]
    assert min(lifts_t) / implied_t == pytest.approx(low, abs=0.01)
    assert max(lifts_t) / implied_t == pytest.approx(high, abs=0.01)


def test_published_friction_against_ittc1957(case):
    rec = case["comparison"]["friction_vs_ittc1957"]
    pub = case["published"]
    asm = case["assumptions"]
    speed = _speed(case)
    dynamic_pressure = 0.5 * asm["water_density_kg_m3"] * speed**2
    ratios = []
    for wetted_length in asm["wetted_length_range_m"]:
        reynolds = speed * wetted_length / asm["kinematic_viscosity_m2_s"]
        cf = 0.075 / (math.log10(reynolds) - 2.0) ** 2
        rf_ittc = dynamic_pressure * pub["wetted_surface_m2"] * cf
        ratios.append(pub["friction_resistance_kN"] * 1e3 / rf_ittc)
    low, high = rec["published_over_ittc_ratio"]
    assert min(ratios) == pytest.approx(low, abs=rec["abs_tol"])
    assert max(ratios) == pytest.approx(high, abs=rec["abs_tol"])
