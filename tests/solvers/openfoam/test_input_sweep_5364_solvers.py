"""Input sweep #5364, solvers group (PRO-68): NaN and meaningless negatives are refused.

Each case gives a valid call (it must not raise) and the inputs the sweep
showed returning a number. Each bad input must now raise ValueError.
"""

import math

import numpy as np
import pytest

from digitalmodel.solvers.openfoam import hull_free_surface, hull_turbulence, partial_fill
from digitalmodel.solvers.openfoam import region_refinement, sloshing_sweep, spectral_analysis
from digitalmodel.solvers.openfoam.validation import (
    cylinder, dam_break, double_body_form_factor as dbff, floating_body, kcs_step1, maccamy_fuchs,
    referent_free_resistance as rfr, ship_resistance, sloshing_2d_analysis,
    wave_excited_body_decay as decay, wave_excited_body_rao as rao,
)
from digitalmodel.solvers.openfoam.warm_start import decision
from digitalmodel.solvers.orcaflex import library_generator, parallel_runner
from digitalmodel.solvers.orcaflex.modular_generator import slay_readback
from digitalmodel.solvers.orcaflex.results_analysis.comparative_analysis import holm_adjust

NAN = math.nan
T = np.linspace(0.0, 20.0, 2001)
ETA = 0.01 * np.cos(2 * math.pi * 0.5 * T)
SERIES = [1.0 + 0.01 * (-1) ** i / (i + 1) for i in range(40)]
ROW = {"Name": "riser", "OD_m": 0.3, "ID_m": 0.25, "MassPerUnitLength_kg_m": 120.0, "EA_kN": 5.0e6}
DECAY = {"omega_n": 3.0, "zeta": 0.05}

CASES = {
    "free_surface_target_cell_size": (hull_free_surface.free_surface_target_cell_size,
                                      dict(velocity=2.0, cells_per_wavelength=40, refinement_stages=3),
                                      [dict(refinement_stages=-3), dict(refinement_stages=NAN)]),
    "derive_inlet_turbulence": (hull_turbulence.derive_inlet_turbulence,
                                dict(velocity=2.0, lpp=7.0, nu=1.0e-6),
                                [dict(lpp=NAN), dict(length_scale_factor=-0.01), dict(length_scale_factor=NAN)]),
    "partial_fill_box": (partial_fill.partial_fill_box,
                         dict(min_coords=(0.0, 0.0, 0.0), max_coords=(1.0, 1.0, 1.0), fill_height=0.5),
                         [dict(fill_height=-0.5), dict(max_coords=(1.0, 1.0, NAN))]),
    "refinement_for_extent": (region_refinement.refinement_for_extent,
                              dict(name="box", extent_m=(1.0, 1.0, 1.0), base_cell_size_m=0.1, stages=3),
                              [dict(extent_m=(1.0, NAN, 1.0)), dict(extent_m=(1.0, -1.0, 1.0))]),
    "compute_fft_spectrum": (spectral_analysis.compute_fft_spectrum, dict(signal=ETA, sample_rate=100.0),
                             [dict(sample_rate=-100.0), dict(sample_rate=NAN)]),
    "shedding_frequency": (cylinder.shedding_frequency, dict(strouhal=0.2, velocity=1.0, diameter=0.1),
                           [dict(strouhal=-0.2), dict(velocity=-1.0)]),
    "strouhal_number": (cylinder.strouhal_number, dict(shedding_frequency=2.0, diameter=0.1, velocity=1.0),
                        [dict(shedding_frequency=-2.0)]),
    "dimensionless_front": (dam_break.dimensionless_front, dict(x=0.5, column_width=0.25), [dict(x=-0.5)]),
    "force_stability": (dbff.force_stability, dict(series=SERIES), [dict(series=[NAN] + SERIES[1:])]),
    "form_factor_from_coefficients": (dbff.form_factor_from_coefficients,
                                      dict(cv_double_body=3.6e-3, cf_ittc57=3.0e-3), [dict(cv_double_body=-3.6e-3)]),
    "form_factor_verdict": (dbff.form_factor_verdict, dict(cv_double_body=3.6e-3, cf_ittc57=3.0e-3),
                            [dict(cv_double_body=-3.6e-3), dict(form_factor_band=(-1.1, 1.3))]),
    "heave_stiffness": (floating_body.heave_stiffness, dict(waterplane_area=0.06), [dict(rho=-1000.0)]),
    "three_grid_gci": (kcs_step1.three_grid_gci, dict(h=[1, 2, 4], values=[1.02, 1.08, 1.32]),
                       [dict(minimum_order=-0.5), dict(maximum_asymptotic_deviation=NAN)]),
    "maccamy_fuchs_force": (maccamy_fuchs.maccamy_fuchs_force,
                            dict(wave_height=0.03, wave_period=0.8, depth=0.4, diameter=0.3),
                            [dict(wave_height=-0.03), dict(diameter=-0.3), dict(rho=-1000.0), dict(g=-9.81)]),
    "morison_inertia_force": (maccamy_fuchs.morison_inertia_force,
                              dict(wave_height=0.03, wave_period=0.8, depth=0.4, diameter=0.05),
                              [dict(wave_height=-0.03), dict(diameter=-0.05), dict(Cm=-2.0), dict(rho=-1000.0)]),
    "averaging_window_adequacy": (rfr.averaging_window_adequacy, dict(samples=100, window_iterations=50),
                                  [dict(window_iterations=-50)]),
    "iterative_uncertainty": (rfr.iterative_uncertainty, dict(series=SERIES), [dict(series=SERIES[:-1] + [NAN])]),
    "plausibility_report": (rfr.plausibility_report,
                            dict(ct=4.0e-3, cp=0.5e-3, cv=3.5e-3, cf=3.0e-3, froude=0.26),
                            [dict(ct=NAN), dict(cv=NAN), dict(cf=NAN), dict(froude=-0.26),
                             dict(cp=NAN)]),
    "froude_number": (ship_resistance.froude_number, dict(velocity=2.0, length=7.0), [dict(velocity=-2.0)]),
    "kinematic_viscosity_for_reynolds": (ship_resistance.kinematic_viscosity_for_reynolds,
                                         dict(velocity=2.0, length=7.0, reynolds=1.4e7),
                                         [dict(velocity=-2.0), dict(length=-7.0)]),
    "v3_mesh_consistency": (ship_resistance.v3_mesh_consistency, dict(ct_fine=3.520e-3, ct_coarse=3.516e-3),
                            [dict(ct_fine=-3.52e-3), dict(ct_coarse=-3.516e-3), dict(refinement_ratio=0.5)]),
    "measure_natural_frequency": (sloshing_2d_analysis.measure_natural_frequency, dict(times=T, elevation=ETA),
                                  [dict(elevation=np.where(T == T[1], NAN, ETA)), dict(min_frequency=-0.1)]),
    "build_decay_config": (decay.build_decay_config, dict(offset=0.03, end_time=8.0),
                           [dict(end_time=-8.0), dict(offset=NAN)]),
    "predict_peak_rao": (decay.predict_peak_rao, dict(zeta_total=0.1), [dict(zeta_total=-0.1)]),
    "attribution": (decay.attribution, dict(decay=DECAY, forced_rao_near_resonance=0.744),
                    [dict(forced_rao_near_resonance=-0.744), dict(decay={"omega_n": -3.0, "zeta": 0.05}),
                     dict(decay={"omega_n": 3.0, "zeta": -0.05})]),
    "build_sweep_config": (rao.build_sweep_config, dict(period=1.0), [dict(cells_per_wavelength=-40)]),
    "summarize_sweep": (rao.summarize_sweep, dict(points=[{"period_s": 1.0, "rao_cfd": 1.2, "within_band": True}]),
                        [dict(points=[{"period_s": -1.0, "rao_cfd": 1.2, "within_band": True}]),
                         dict(points=[{"period_s": 1.0, "rao_cfd": -1.2, "within_band": True}]),
                         dict(points=[{"period_s": NAN, "rao_cfd": 1.2, "within_band": True}])]),
    "sweep_gauges": (rao.sweep_gauges, dict(period=1.0, depth=0.6, body_x=3.0, n_gauges=4),
                     [dict(n_gauges=-4), dict(body_x=NAN)]),
    "decide": (decision.decide, dict(hop="geometry", n_cold=1000, checkpoint=50, hops=[]),
               [dict(n_cold=-1000), dict(checkpoint=-50), dict(margin_fraction=-0.1)]),
    "csv_row_to_line_type": (library_generator.csv_row_to_line_type, dict(row=ROW),
                             [dict(row=dict(ROW, OD_m=-0.3)), dict(row=dict(ROW, ID_m=0.4)),
                              dict(row=dict(ROW, MassPerUnitLength_kg_m=-120.0)), dict(row=dict(ROW, EA_kN=-5.0e6))]),
    "resolve_workers": (parallel_runner.resolve_workers, dict(max_workers=2, n_cases=4), [dict(n_cases=-4)]),
    "holm_adjust": (holm_adjust, dict(p_values=[0.01, 0.04, NAN]), [dict(p_values=[-0.01, 0.04]),
                                                                   dict(p_values=[0.01, 1.5])]),
    "sag_bend_indices": (slay_readback.sag_bend_indices,
                         dict(x=[0, 5, 10, 15, 20, 25], z=[0, -5, -10, -15, -20, -25], lift_off=0, touchdown=5),
                         [dict(x=[0, 5, NAN, 15, 20, 25]), dict(z=[0, -5, NAN, -15, -20, -25])]),
}


def _sweep_config(**changes):
    return sloshing_sweep.SweepConfig(**dict(dict(length=1.0, tank_height=0.6), **changes))


@pytest.mark.parametrize("name", sorted(CASES))
def test_valid_call_runs(name):
    function, kwargs, _ = CASES[name]
    function(**kwargs)


@pytest.mark.parametrize("name, bad", [(n, b) for n in sorted(CASES) for b in CASES[n][2]],
                         ids=lambda v: v if isinstance(v, str) else ",".join(f"{k}" for k in v))
def test_bad_input_is_refused(name, bad):
    function, kwargs, _ = CASES[name]
    with pytest.raises(ValueError):
        function(**dict(kwargs, **bad))


def test_sloshing_sweep_refuses_bad_ratios_and_band():
    sloshing_sweep.generate_sweep(_sweep_config())
    for changes in (dict(base_period_ratios=(0.7, -0.85, 1.0)), dict(base_period_ratios=(0.7, NAN)),
                    dict(resonance_band=-0.15), dict(resonance_center=NAN)):
        with pytest.raises(ValueError):
            sloshing_sweep.generate_sweep(_sweep_config(**changes))


def test_run_pack_refuses_a_non_positive_core_count(tmp_path):
    """resolve_variants turned cores=-8 into a variant of -8 cores (#5364).

    cases.py is pinned by the parametric RAO pilot record, so run_pack, the
    only caller of resolve_variants, refuses the count before any work.
    """
    from digitalmodel.solvers.benchmark import runner

    for bad in (-8, 0, NAN, 2.5):
        with pytest.raises(ValueError, match="cores"):
            runner.run_pack([], tmp_path / "work", machine_label="test", cores=bad)
    with pytest.raises(ValueError, match="physical_cores"):
        runner.run_pack([], tmp_path / "work", machine_label="test", cores=8, physical_cores=-1)


def test_measured_non_positive_viscous_coefficient_is_reported_not_refused():
    """A run with Cv < 0 keeps its verification report (Codex review, #5395)."""
    report = rfr.plausibility_report(ct=0.002, cp=0.003, cv=-0.001, cf=0.003, froude=0.26)
    verdicts = {c["name"]: c["verdict"] for c in report["checks"]}
    assert verdicts["viscous_component_sign"] == "violated"
