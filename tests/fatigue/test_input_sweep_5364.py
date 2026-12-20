"""Input sweep #5364, fatigue group (PRO-60): NaN and meaningless negatives are refused.

Each case gives a valid call (it must not raise) and the inputs the sweep
showed returning a number. Each bad input must now raise ValueError.
"""

import math

import pytest

from digitalmodel.fatigue import _scf_details, crack_growth, fatg, fatlas_growth_multiaxial
from digitalmodel.fatigue import hotspot_stress, multiaxial_fatigue, scf_library

NAN = math.nan
C_STEEL, M_STEEL = 5.21e-13, 3.0

CASES = {
    "scf_butt_weld_misalignment": (_scf_details.scf_butt_weld_misalignment,
                                   dict(t1=20.0, t2=25.0, e=1.0), [dict(t2=NAN), dict(e=NAN)]),
    "scf_cruciform_joint": (_scf_details.scf_cruciform_joint, dict(t=20.0, a_weld=6.0, e=1.0),
                            [dict(a_weld=NAN), dict(e=NAN)]),
    "scf_fillet_weld_toe": (_scf_details.scf_fillet_weld_toe, dict(t=20.0, theta=45.0, r=1.0),
                            [dict(r=-1.0), dict(r=NAN), dict(theta=NAN)]),
    "inspection_interval": (crack_growth.inspection_interval,
                            dict(C=C_STEEL, m=M_STEEL, stress_range=100.0, a_initial=0.001,
                                 a_critical=0.025, a_detectable=0.005),
                            [dict(safety_factor=-2.0), dict(safety_factor=NAN)]),
    "stress_intensity_factor": (crack_growth.stress_intensity_factor,
                                dict(stress_range=100.0, crack_size=0.01), [dict(stress_range=-100.0), dict(Y=-1.12)]),
    "fatg_heading_cycles": (fatg.fatg_heading_cycles, dict(tz=6.0, occurrence=0.25),
                            [dict(seconds_per_year=-3.15e7), dict(seconds_per_year=NAN)]),
    "fatg_sea_state_damage": (fatg.fatg_sea_state_damage,
                              dict(significant_stress_range=50.0, tz=6.0, occurrence=0.25, log10_a=18.2845,
                                   spreading=(0.5, 0.3, 0.2)),
                              [dict(seconds_per_year=-3.15e7)]),
    "equivalent_ranges": (fatlas_growth_multiaxial.equivalent_ranges, dict(d_sigma=100.0, d_tau=50.0),
                          [dict(d_sigma=-100.0), dict(d_sigma=NAN), dict(d_tau=-50.0), dict(d_tau=NAN)]),
    "interaction_life": (fatlas_growth_multiaxial.interaction_life,
                         dict(n_sigma=1.0e6, n_tau=2.0e6, exponent=2.0),
                         [dict(exponent=-2.0), dict(n_sigma=-1.0e6)]),
    "recommended_readout_distances": (hotspot_stress.recommended_readout_distances,
                                      dict(plate_thickness=20.0), [dict(plate_thickness=-20.0)]),
    "multiaxial_damage_interaction": (multiaxial_fatigue.multiaxial_damage_interaction,
                                      dict(damage_normal=0.3, damage_shear=0.2, exponent=2.0),
                                      [dict(damage_normal=-0.3), dict(damage_shear=-0.2), dict(exponent=-2.0)]),
    "shear_stress_correction": (multiaxial_fatigue.shear_stress_correction,
                                dict(delta_sigma=100.0, delta_tau=50.0),
                                [dict(delta_sigma=-100.0), dict(delta_tau=-50.0)]),
    "short_chord_factor_f1": (scf_library.short_chord_factor_f1, dict(beta=0.5, gamma=12.0, alpha=8.0),
                              [dict(beta=-0.5), dict(beta=NAN)]),
    "short_chord_factor_f2": (scf_library.short_chord_factor_f2, dict(beta=0.5, gamma=12.0, alpha=8.0),
                              [dict(beta=-0.5)]),
}


@pytest.mark.parametrize("name", sorted(CASES))
def test_valid_call_runs(name):
    function, kwargs, _ = CASES[name]
    function(**kwargs)


@pytest.mark.parametrize("name, bad", [(n, b) for n in sorted(CASES) for b in CASES[n][2]],
                         ids=lambda v: v if isinstance(v, str) else ",".join(f"{k}={x}" for k, x in v.items()))
def test_bad_input_is_refused(name, bad):
    function, kwargs, _ = CASES[name]
    with pytest.raises(ValueError):
        function(**dict(kwargs, **bad))
