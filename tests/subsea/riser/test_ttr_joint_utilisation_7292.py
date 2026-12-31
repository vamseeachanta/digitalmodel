"""#7292: stress concentration at the joint ends and von Mises utilisation.

The stress concentration factors at the two ends of the tapered stress joint
(wellhead weld and joint-to-riser transition) and the allowable stress are
caller inputs marked assumed: this repository holds no SCF or allowable value
for a stress joint. The factor multiplies the axial-plus-bending stress at the
end section (the geometric discontinuity acts on the longitudinal stress); hoop
and radial stress are unchanged. The comparator rebuilds the end-section von
Mises stress from the result's own component arrays with the deviatoric form
``sqrt(3 J2)``, written independently of the module. Synthetic inputs, SI units.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.subsea.riser.ttr_stress_joint import screen_ttr_tapered_stress_joint

OD, WT = 0.27305, 0.020244
BORE = OD - 2.0 * WT
CASE = dict(
    length_m=1500.0, outer_diameter_m=OD, wall_thickness_m=WT, inner_strings=(),
    steel_density_kg_m3=7850.0, youngs_modulus_pa=207.0e9,
    contents_density_kg_m3=800.0, seawater_density_kg_m3=1025.0,
    top_offset_m=45.0, current_load_n_per_m=40.0, minimum_tension_factor=1.3,
    stroke_capacity_m=7.5, tension_factor=1.4,
    stress_joint_length_m=15.0, stress_joint_base_wall_thickness_m=0.050,
    top_internal_pressure_pa=5.0e6,
)
SCF = (1.30, 1.15)  # assumed, wellhead end and joint top
ALLOW = 300.0e6  # assumed allowable von Mises stress [Pa]


def _vm(s1, s2, s3):
    mean = (s1 + s2 + s3) / 3.0
    return math.sqrt(1.5 * ((s1 - mean) ** 2 + (s2 - mean) ** 2 + (s3 - mean) ** 2))


def _end_vm(r, k, scf):
    ro = r.joint_outer_diameter_m[k] / 2.0
    ri = BORE / 2.0
    inertia = math.pi / 64.0 * (r.joint_outer_diameter_m[k] ** 4 - BORE**4)
    m = abs(r.joint_bending_moment_nm[k])
    best = 0.0
    for rr, hoop, rad in ((ri, r.joint_hoop_stress_inner_pa[k], r.joint_radial_stress_inner_pa[k]),
                          (ro, r.joint_hoop_stress_outer_pa[k], r.joint_radial_stress_outer_pa[k])):
        for sign in (1.0, -1.0):
            ax = scf * (r.joint_axial_stress_pa[k] + sign * m * rr / inertia)
            best = max(best, _vm(ax, hoop, rad))
    return best


def test_end_von_mises_applies_the_scf_to_the_longitudinal_stress():
    r = screen_ttr_tapered_stress_joint(**CASE, joint_end_stress_concentration_factors=SCF,
                                        allowable_stress_pa=ALLOW)
    n = len(r.joint_z_m)
    assert r.joint_end_von_mises_stress_pa[0] == pytest.approx(_end_vm(r, 0, SCF[0]), rel=1e-12)
    assert r.joint_end_von_mises_stress_pa[1] == pytest.approx(_end_vm(r, n - 1, SCF[1]), rel=1e-12)
    # Pinned worked example (synthetic inputs above; regression value, not a cited one).
    assert r.joint_end_von_mises_stress_pa[0] == pytest.approx(307.4046e6, rel=1e-6)
    assert r.peak_joint_von_mises_utilisation == pytest.approx(1.024682, rel=1e-6)
    # A factor of 1 gives back the nominal von Mises stress of the end sections.
    r1 = screen_ttr_tapered_stress_joint(**CASE, joint_end_stress_concentration_factors=(1.0, 1.0),
                                         allowable_stress_pa=ALLOW)
    assert r1.joint_end_von_mises_stress_pa[0] == pytest.approx(r1.joint_von_mises_stress_pa[0], rel=1e-12)
    assert r1.joint_end_von_mises_stress_pa[1] == pytest.approx(r1.joint_von_mises_stress_pa[-1], rel=1e-12)


def test_utilisation_is_the_worst_of_the_nominal_and_end_stresses_over_the_allowable():
    r = screen_ttr_tapered_stress_joint(**CASE, joint_end_stress_concentration_factors=SCF,
                                        allowable_stress_pa=ALLOW)
    demand = r.joint_von_mises_stress_pa.copy()
    demand[0] = max(demand[0], _end_vm(r, 0, SCF[0]))
    demand[-1] = max(demand[-1], _end_vm(r, len(demand) - 1, SCF[1]))
    np.testing.assert_allclose(r.joint_von_mises_utilisation, demand / ALLOW, rtol=1e-12)
    k = int(np.argmax(demand))
    assert r.peak_joint_von_mises_utilisation == pytest.approx(demand[k] / ALLOW, rel=1e-12)
    assert r.peak_joint_von_mises_utilisation_location_m == pytest.approx(r.joint_z_m[k])
    assert r.allowable_stress_pa == ALLOW
    assert r.joint_von_mises_within_allowable is bool(demand[k] <= ALLOW)
    # A lower allowable at the peak demand flips the verdict exactly there.
    tight = screen_ttr_tapered_stress_joint(**CASE, joint_end_stress_concentration_factors=SCF,
                                            allowable_stress_pa=0.999 * demand[k])
    assert tight.joint_von_mises_within_allowable is False
    at = screen_ttr_tapered_stress_joint(**CASE, joint_end_stress_concentration_factors=SCF,
                                         allowable_stress_pa=demand[k])
    assert at.joint_von_mises_within_allowable is True


def test_gaps_name_the_caller_inputs_and_drop_the_utilisation_gap():
    r = screen_ttr_tapered_stress_joint(**CASE, joint_end_stress_concentration_factors=SCF,
                                        allowable_stress_pa=ALLOW)
    assert not any("utilisation against it are not established" in s for s in r.not_established)
    assert any("caller inputs" in s and "stress concentration" in s for s in r.not_established)
    plain = screen_ttr_tapered_stress_joint(**CASE)
    assert plain.joint_von_mises_utilisation is None and plain.joint_von_mises_within_allowable is None


@pytest.mark.parametrize("kwargs, match", [
    (dict(allowable_stress_pa=0.0), "allowable_stress_pa"),
    (dict(allowable_stress_pa=float("nan")), "allowable_stress_pa"),
    (dict(allowable_stress_pa=ALLOW, joint_end_stress_concentration_factors=(0.9, 1.2)), "at least 1"),
    (dict(allowable_stress_pa=ALLOW, joint_end_stress_concentration_factors=(1.2,)), "two"),
    (dict(joint_end_stress_concentration_factors=SCF), "allowable_stress_pa"),
])
def test_invalid_inputs_are_refused(kwargs, match):
    with pytest.raises(ValueError, match=match):
        screen_ttr_tapered_stress_joint(**CASE, **kwargs)


def test_allowable_needs_the_pressures():
    case = {k: v for k, v in CASE.items() if k != "top_internal_pressure_pa"}
    with pytest.raises(ValueError, match="top_internal_pressure_pa"):
        screen_ttr_tapered_stress_joint(**case, allowable_stress_pa=ALLOW)


def test_internal_peak_governs_even_with_endpoint_output():
    case = dict(CASE, length_m=500, outer_diameter_m=0.2, wall_thickness_m=0.015,
                contents_density_kg_m3=1025, top_offset_m=-41.25, current_load_n_per_m=60,
                minimum_tension_factor=1.05, tension_factor=1.05, stress_joint_length_m=50,
                stress_joint_base_wall_thickness_m=0.015, top_internal_pressure_pa=10e6,
                allowable_stress_pa=66e6)
    for count in (2, 101):
        r = screen_ttr_tapered_stress_joint(**case, n_joint_points=count)
        assert len(r.joint_von_mises_stress_pa) == count
        # Bore stress at 15 m from the clamped beam moment -10.404 kNm.
        expected = math.sqrt((2.677 + 23.556)**2 + 3 * 36.036**2)
        assert r.peak_joint_von_mises_stress_pa / 1e6 == pytest.approx(expected, abs=0.002)
        assert r.peak_joint_von_mises_utilisation_location_m == pytest.approx(15, abs=0.25)
        assert not r.joint_von_mises_within_allowable


def test_empty_string_row_is_not_an_empty_string_list():
    with pytest.raises(ValueError, match="inner_strings"):
        screen_ttr_tapered_stress_joint(**dict(CASE, inner_strings=[[]]))
