"""Synthetic bending checks against elastic section theory and EPP strain increments."""

import math

import numpy as np
import pytest

from digitalmodel.pipelay.moment_curvature import TubeSection, moment_curvature_table
from digitalmodel.pipelay.ramberg_osgood import RambergOsgood, tube_moment_from_stress
from digitalmodel.pipelay.reeling_cycle import FibreSection
from digitalmodel.pipelay.reeling_stages import reeling_cycle_report


SECTION = TubeSection(.30, .02, 200e9, 400e6)


def test_unsigned_yield_keeps_elastic_moment():
    section = TubeSection(.30, .02, 200e9, np.uint32(400000000))
    state = FibreSection(section).bend_to(.005)
    expected = 200e9 * .005 * math.pi * (.30**4 - .26**4) / 64
    assert state["moment_nm"] == pytest.approx(expected, rel=3e-5)
    assert state["max_accumulated_plastic_strain"] == 0


def test_single_precision_diameter_matches_scalar():
    section = TubeSection(np.float32(.3), .02, 200e9, 400e6)
    assert type(section.outer_diameter_m) is float
    report = reeling_cycle_report(section, 10, 12)
    assert report["straightener_curvature_1_per_m"] == pytest.approx(-.01783144552)


def test_aligner_direction_requires_boolean():
    with pytest.raises(TypeError, match="aligner"):
        reeling_cycle_report(SECTION, 10, 12, 0, 0, "False")
    report = reeling_cycle_report(SECTION, 10, 12, 0, 0, np.bool_(False),
                                  accumulated_plastic_strain_threshold=.043)
    check = report["stages"][-1]["accumulated_plastic_strain_check"]
    assert check["utilisation"] == pytest.approx((.013 + .011 + .0125 + .0085) / .043)
    assert check["exceeds"]


def test_boolean_modulus_and_threshold():
    with pytest.raises(TypeError):
        TubeSection(.30, .02, True, 400e6)
    with pytest.raises(TypeError):
        reeling_cycle_report(SECTION, 10, 12, nominal_strain_threshold=True)


def test_missing_stress_cannot_contribute_to_moment():
    with pytest.raises(ValueError, match="masked"):
        tube_moment_from_stress(.30, .02, lambda x: np.ma.masked_where(abs(x) > .002, 200e9*x), .1)


@pytest.mark.parametrize("bad", [[.004, False], np.ma.array([.002], mask=[True])])
def test_invalid_strain_entries(bad):
    material = RambergOsgood(200e9, 400e6, .002, 10)
    with pytest.raises(TypeError):
        material.stress(bad)


@pytest.mark.parametrize("bad", ["10", [True], ["10"]])
def test_numeric_curvature_ratios_only(bad):
    with pytest.raises(TypeError):
        moment_curvature_table(SECTION, bad)
    row, = moment_curvature_table(SECTION, [10])
    assert row["curvature_1_per_m"] == pytest.approx(10 * .002 / .15)
    assert row["moment_nm"] == pytest.approx(627064.58)
