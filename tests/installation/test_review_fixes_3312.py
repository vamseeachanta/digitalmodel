# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Review finding F1 of the pipelay module report (#3312).

A compressive wall force governs at the compression fibre, where it adds to the
bending stress in magnitude. The reviewed revision subtracted it, so a section
with 300 units of bending and -200 units of axial stress reported 100 (pass)
instead of 500 (fail against 0.72 x 450 = 324).
"""
import pytest

from digitalmodel.installation.pipelay import smys_stress_check

# E (OD/2)/R = 200000 x 0.3 / 200 = 300; N/A = -2 / 0.01 = -200 (stress units).
CASE = dict(outer_diameter=0.6, bend_radius=200.0, youngs_modulus=200000.0,
            smys=450.0, allowable_fraction=0.72, steel_area=0.01)


def test_compressive_wall_force_adds_at_the_compression_fibre():
    check = smys_stress_check(axial_force=-2.0, **CASE)
    assert check.longitudinal_stress == pytest.approx(500.0, rel=1e-12)
    assert check.percent_smys == pytest.approx(500.0 / 450.0 * 100.0, rel=1e-12)
    assert check.utilisation == pytest.approx(500.0 / 324.0, rel=1e-12)
    assert check.passes is False


def test_tensile_and_compressive_wall_force_of_equal_size_govern_equally():
    tension = smys_stress_check(axial_force=2.0, **CASE)
    compression = smys_stress_check(axial_force=-2.0, **CASE)
    assert tension.longitudinal_stress == compression.longitudinal_stress == pytest.approx(500.0)


def test_pure_bending_is_unchanged():
    assert smys_stress_check(**CASE).longitudinal_stress == pytest.approx(300.0, rel=1e-12)
