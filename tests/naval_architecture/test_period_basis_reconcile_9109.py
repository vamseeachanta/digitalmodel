"""The three natural-period bases of resonance_margin reconcile (#9109).

A heave period with zero added mass must be the same number whether it
comes from the dry seakeeping formula, the capytaine screening iteration or
the diffraction report root-finder; with a constant added mass the two
added-inertia routes must agree. The seakeeping and diffraction report
period functions also name the basis a caller passes to `resonance_margin`.
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.capytaine import screening
from digitalmodel.hydrodynamics.diffraction import report_computations
from digitalmodel.hydrodynamics.diffraction.report_data_models import HydrostaticData
from digitalmodel.naval_architecture import seakeeping
from digitalmodel.naval_architecture.seakeeping import G, RHO_SW, PERIOD_BASES

# 5000 t on a 1000 m2 waterplane: T = 2 pi sqrt(5e6 / (1025 * 9.81 * 1000))
# = 2 pi sqrt(0.497232) = 4.4306 s.
DISPLACEMENT_T = 5000.0
AWP_M2 = 1000.0
MASS_KG = DISPLACEMENT_T * 1000.0
C33 = RHO_SW * G * AWP_M2
FREQS = np.linspace(0.2, 3.0, 29)


def _report_heave_period(added_mass):
    c = [[0.0] * 6 for _ in range(6)]
    i = [[0.0] * 6 for _ in range(6)]
    c[2][2] = C33
    i[2][2] = MASS_KG
    hs = HydrostaticData(
        volume=MASS_KG / RHO_SW, mass=MASS_KG, centre_of_buoyancy=[0, 0, 0],
        centre_of_mass=[0, 0, 0], waterplane_area=AWP_M2,
        restoring_matrix=c, inertia_matrix=i,
    )
    out = report_computations.compute_natural_periods(
        hs, {"heave": list(added_mass)}, list(FREQS))
    return out["heave"]


def _capytaine_heave_period(added_mass):
    periods = 2 * math.pi / FREQS
    return screening.natural_period(periods, np.asarray(added_mass), MASS_KG, C33)


def test_dry_heave_period_by_hand():
    t = seakeeping.natural_heave_period(DISPLACEMENT_T, AWP_M2)
    assert t == pytest.approx(4.4306, abs=1e-4)


def test_zero_added_mass_gives_the_dry_period_on_every_route():
    dry = seakeeping.natural_heave_period(DISPLACEMENT_T, AWP_M2)
    zeros = np.zeros_like(FREQS)
    assert _capytaine_heave_period(zeros) == pytest.approx(dry, rel=1e-6)
    assert _report_heave_period(zeros) == pytest.approx(dry, rel=1e-9)


def test_constant_added_mass_agrees_between_added_inertia_routes():
    # A33 = 0.8 m: T = 2 pi sqrt(9e6 / 1.005525e7) = 5.9444 s.
    a33 = np.full_like(FREQS, 0.8 * MASS_KG)
    expected = 2 * math.pi * math.sqrt(1.8 * MASS_KG / C33)
    assert expected == pytest.approx(5.9444, abs=1e-4)
    assert _capytaine_heave_period(a33) == pytest.approx(expected, rel=1e-6)
    assert _report_heave_period(a33) == pytest.approx(expected, rel=1e-9)


@pytest.mark.parametrize(
    ("func", "bases"),
    [
        (seakeeping.natural_heave_period, ('"dry"',)),
        (seakeeping.natural_roll_period, ('"dry"', '"added_inertia"')),
        (seakeeping.natural_pitch_period, ('"dry"', '"added_inertia"')),
        (report_computations.compute_natural_periods, ('"solver"',)),
    ],
    ids=lambda v: getattr(v, "__name__", str(v)),
)
def test_each_period_function_names_its_resonance_margin_basis(func, bases):
    # capytaine.screening.natural_period is named in resonance_margin itself
    # (added_inertia); its docstring is pinned by a published module report.
    doc = func.__doc__ or ""
    assert "resonance_margin" in doc
    for basis in bases:
        assert basis.strip('"') in PERIOD_BASES
        assert basis in doc
