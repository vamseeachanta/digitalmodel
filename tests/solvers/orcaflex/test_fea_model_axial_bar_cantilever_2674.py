"""FEA-model line data: one-element axial bar and cantilever (#2674).

``solvers/fea_model`` writes OrcaFlex model data. It does not assemble or solve
a stiffness matrix, and OrcaFlex is not run here (no licence). These tests
check the numbers the module writes for a single straight line, so that the
solver receives the stiffness a hand calculation gives:

* axial bar: k = EA / L, with EA = E * A written unchanged and one segment of
  length L;
* cantilever: tip deflection P L^3 / (3 EI) and tip rotation P L^2 / (2 EI),
  solved from the written EI and L with the repository's 2-node
  Euler-Bernoulli beam element, which is exact for a tip load.

Units are OrcaFlex SI: kN, m, te. Basis: Euler-Bernoulli beam theory. For a
cantilever clamped at x = 0 with a load P at x = L, EI v'' = P (L - x);
integrating twice with v(0) = v'(0) = 0 gives v'(L) = P L^2 / (2 EI) and
v(L) = P L^3 / (3 EI). The cubic shape functions of the 2-node element contain
this exact solution, so one element reproduces it.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.infrastructure.base_solvers.structural.elements.beam_element import (
    BeamElement,
)
from digitalmodel.solvers.fea_model.LineType_components import LineType
from digitalmodel.solvers.fea_model.line_components import Line

# Solid steel bar, D = 0.1 m, E = 200 GPa = 200e6 kN/m^2, L = 10 m.
E_KN_M2 = 200.0e6
D_M = 0.1
LENGTH_M = 10.0
AREA_M2 = math.pi * D_M**2 / 4  # 7.853982e-3 m^2
SECOND_MOMENT_M4 = math.pi * D_M**4 / 64  # 4.908739e-6 m^4
EA_KN = E_KN_M2 * AREA_M2  # 1.570796e6 kN
EI_KN_M2 = E_KN_M2 * SECOND_MOMENT_M4  # 981.7477 kN.m^2


def _line_type() -> dict:
    return LineType(
        {
            "cfg": {
                "Name": "Bar",
                "OD": D_M,
                "ID": 0,
                "MassPerUnitLength": 0.0617,
                "EA": EA_KN,
                "EI": [EI_KN_M2, "~"],
            }
        }
    ).get_orcaflex_properties()


def _line() -> dict:
    return Line(
        {
            "cfg": {
                "Name": "Bar line",
                "connectionData": {},
                "sections": {
                    "LineType, Length, TargetSegmentLength": [
                        ["Bar", LENGTH_M, LENGTH_M]
                    ]
                },
                "statics": {},
            }
        }
    ).get_orcaflex_properties()


def test_hand_values_of_the_section():
    # pi * 0.1^2 / 4 and pi * 0.1^4 / 64
    assert AREA_M2 == pytest.approx(7.853982e-3, rel=1e-6)
    assert SECOND_MOMENT_M4 == pytest.approx(4.908739e-6, rel=1e-6)
    assert EA_KN == pytest.approx(1.570796e6, rel=1e-6)
    assert EI_KN_M2 == pytest.approx(981.7477, rel=1e-6)


def test_line_type_writes_the_supplied_stiffness_unchanged():
    written = _line_type()
    assert written["Name"] == "Bar"
    assert written["EA"] == EA_KN
    assert written["EI"] == [EI_KN_M2, "~"]
    assert (written["OD"], written["ID"]) == (D_M, 0)


def test_one_segment_axial_bar_stiffness_is_ea_over_l():
    line_type = _line_type()
    ((type_name, length, target),) = _line()["LineType, Length, TargetSegmentLength"]
    assert (type_name, length, target) == ("Bar", LENGTH_M, LENGTH_M)
    assert math.ceil(length / target) == 1  # one finite element
    stiffness = line_type["EA"] / length
    # E * A / L = 200e6 * 7.853982e-3 / 10 = 1.570796e5 kN/m
    assert stiffness == pytest.approx(1.570796e5, rel=1e-6)
    # 100 kN stretches the bar by 100 / 1.570796e5 = 6.366198e-4 m
    assert 100.0 / stiffness == pytest.approx(6.366198e-4, rel=1e-6)


def test_cantilever_tip_deflection_from_the_written_data():
    line_type = _line_type()
    ((_, length, _),) = _line()["LineType, Length, TargetSegmentLength"]
    ei = line_type["EI"][0]
    element = BeamElement(
        1, 0, 1, np.array([0.0, 0.0]), np.array([length, 0.0]), E=ei, I=1.0, A=1.0
    )
    stiffness = element.compute_local_stiffness_matrix()
    # Node 1 clamped (v1 = theta1 = 0); 1 kN downward at the free end.
    free = stiffness[2:, 2:]
    deflection, rotation = np.linalg.solve(free, np.array([-1.0, 0.0]))
    # P L^3 / (3 EI) = 1 * 1000 / (3 * 981.7477) = 0.3395305 m
    assert -deflection == pytest.approx(0.3395305, rel=1e-6)
    assert -deflection == pytest.approx(1.0 * length**3 / (3 * ei), rel=1e-12)
    # P L^2 / (2 EI) = 1 * 100 / (2 * 981.7477) = 0.05092958 rad
    assert -rotation == pytest.approx(0.05092958, rel=1e-6)
    assert -rotation == pytest.approx(1.0 * length**2 / (2 * ei), rel=1e-12)
