"""Roll CFD, section radiation and sloshing inputs refused after the 20 Dec 2026
input sweep (#5364).

Each case in ``BAD`` returned a number, an array or a case object on main for a
NaN or a negative input with no physical meaning; each must now raise and name
the input. The fields of ``RollSectionCase`` are refused once, at construction,
so every function that takes the case (``estimate_cells``, ``ikeda_reference``,
``imposed_roll``, ``section_polygon``, ``stl_triangles``) is covered. ``VALID``
pins the results of valid inputs to the values main returned, so the checks do
not move a valid answer. Signed inputs (roll angles, time, the roll-axis offset
``og``, added inertia, damping matrix entries, forces, fitted decay
coefficients) are left alone; their rows are marked harmless in
``docs/audits/input-sweep-2026-12-20.csv``.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.hydrodynamics import (
    roll_cfd_2d as rc,
    section_radiation_2d as sr,
    sloshing as sl,
)

NAN = math.nan

BAD = [
    pytest.param(lambda: rc.RollSectionCase(corner=NAN), "corner", id="case-corner-nan"),
    pytest.param(lambda: rc.RollSectionCase(corner=-1.0), "corner", id="case-corner-neg"),
    pytest.param(lambda: rc.RollSectionCase(keel_depth=NAN), "keel_depth", id="case-keel-depth-nan"),
    pytest.param(lambda: rc.RollSectionCase(keel_depth=-0.4), "keel_depth", id="case-keel-depth-neg"),
    pytest.param(
        lambda: rc.RollSectionCase(keel_thickness_ratio=NAN), "keel_thickness_ratio", id="case-ktr-nan"
    ),
    pytest.param(
        lambda: rc.RollSectionCase(keel_thickness_ratio=-0.1), "keel_thickness_ratio", id="case-ktr-neg"
    ),
    pytest.param(lambda: rc.RollSectionCase(gravity=NAN), "gravity", id="case-gravity-nan"),
    pytest.param(lambda: rc.RollSectionCase(gravity=-9.80665), "gravity", id="case-gravity-neg"),
    pytest.param(lambda: rc.RollSectionCase(cores=NAN), "cores", id="case-cores-nan"),
    pytest.param(lambda: rc.RollSectionCase(cores=-4), "cores", id="case-cores-neg"),
    pytest.param(
        lambda: rc.RollSectionCase(n_between_levels=NAN), "n_between_levels", id="case-nbl-nan"
    ),
    pytest.param(
        lambda: rc.RollSectionCase(n_between_levels=-3), "n_between_levels", id="case-nbl-neg"
    ),
    pytest.param(
        lambda: rc.RollSectionCase(periods_simulated=NAN), "periods_simulated", id="case-periods-nan"
    ),
    pytest.param(lambda: rc.RollSectionCase(skip_cycles=NAN), "skip_cycles", id="case-skip-nan"),
    pytest.param(lambda: rc.RollSectionCase(skip_cycles=-2.0), "skip_cycles", id="case-skip-neg"),
    pytest.param(lambda: rc.RollSectionCase(period=NAN), "period", id="case-period-nan"),
    pytest.param(
        lambda: rc.section_polygon(rc.RollSectionCase(shape="rounded"), NAN),
        "arc_points",
        id="section_polygon-arc-nan",
    ),
    pytest.param(
        lambda: rc.section_polygon(rc.RollSectionCase(), -4), "arc_points", id="section_polygon-arc-neg"
    ),
    pytest.param(
        lambda: sr.first_irregular_wavenumber(-30.0, 5.0), "beam", id="first_irregular_wavenumber-beam"
    ),
    pytest.param(
        lambda: sr.first_irregular_wavenumber(30.0, -5.0), "draft", id="first_irregular_wavenumber-draft"
    ),
    pytest.param(
        lambda: sl.cylindrical_tank_periods(40.0, 20.0, -1), "n_modes", id="cylindrical_tank_periods-n"
    ),
]


@pytest.mark.parametrize("call, name", BAD)
def test_bad_input_is_refused(call, name):
    with pytest.raises(ValueError, match=name):
        call()


_BOX = rc.RollSectionCase()
_ROUNDED_KEELS = rc.RollSectionCase(shape="rounded", keels=True)

VALID = [
    pytest.param(lambda: rc.estimate_cells(_BOX), 37300, id="estimate_cells-box"),
    pytest.param(lambda: rc.estimate_cells(_ROUNDED_KEELS), 41700, id="estimate_cells-rounded-keels"),
    pytest.param(
        lambda: float(rc.section_polygon(_ROUNDED_KEELS).sum()), -4.8571729445214675, id="section_polygon"
    ),
    pytest.param(
        lambda: len(rc.section_polygon(rc.RollSectionCase(shape="rounded"), 12)), 28, id="section_polygon-12"
    ),
    pytest.param(
        lambda: float(abs(rc.stl_triangles(_BOX)).sum()), 15.120000000000001, id="stl_triangles"
    ),
    pytest.param(
        lambda: rc.ikeda_reference(_BOX)["per_m"]["total"], 7045926.589291998, id="ikeda_reference-box"
    ),
    pytest.param(
        lambda: rc.ikeda_reference(_ROUNDED_KEELS)["per_m"]["total"],
        6339357.248508514,
        id="ikeda_reference-rounded-keels",
    ),
    pytest.param(
        lambda: list(rc.imposed_roll(_BOX, [-0.5, 0.3, 1.0])),
        [-0.08595156573890017, 0.17453055953009028, -0.14961272271383755],
        id="imposed_roll-signed-time",
    ),
    pytest.param(
        lambda: sr.first_irregular_wavenumber(30.0, 5.0), 0.21795148420575225, id="first_irregular_wavenumber"
    ),
    pytest.param(
        lambda: sl.cylindrical_tank_periods(40.0, 20.0, 3),
        [6.781356255535798, 3.886174645008451, 3.071137733037732],
        id="cylindrical_tank_periods",
    ),
    pytest.param(
        lambda: sl.cylindrical_tank_periods(40.0, 20.0, n_modes=1), [6.781356255535798], id="cylindrical-1"
    ),
]


@pytest.mark.parametrize("call, expected", VALID)
def test_valid_input_is_unchanged(call, expected):
    assert call() == pytest.approx(expected)
