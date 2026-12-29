"""Pressure and inertia totals as inputs of the equilibrium gate (#6787)."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.ansys import results_export as rx

META = ("LC1", 0, "a" * 64)
ROTATIONS = ((1, 0.0, 0.0, 0.0), (2, 0.0, 0.0, 0.0), (11, 0.0, 0.0, 0.0))


def gate_export(reactions, applied=((11, 0.0, -10000.0, 0.0),)):
    return rx.ResultsExport(*META, rx.UNITS, {
        "reactions": reactions, "applied_loads": applied, "node_rotations": ROTATIONS})


def test_inertia_load_is_mass_times_minus_acel():
    # ACELZ = +9806.65 mm/s^2 simulates gravity in -Z; 2.5 t then weighs 24 516.625 N downward.
    assert rx.inertia_load_n(2.5, (0.0, 0.0, 9806.65)) == pytest.approx((0.0, 0.0, -24516.625))
    assert rx.inertia_load_n(np.float32(1.0), np.array([100.0, -50.0, 0.0])) == (-100.0, 50.0, 0.0)


@pytest.mark.parametrize("mass, acel", [
    (0.0, (0.0, 0.0, 1.0)), (-1.0, (0.0, 0.0, 1.0)), (float("nan"), (0.0, 0.0, 1.0)),
    (True, (0.0, 0.0, 1.0)), (1.0, (0.0, 1.0)), (1.0, (0.0, 0.0, float("inf"))), (1.0, "xyz"),
])
def test_inertia_load_refuses_bad_inputs(mass, acel):
    with pytest.raises(rx.ResultsExportError):
        rx.inertia_load_n(mass, acel)


def test_distributed_loads_enter_the_applied_sum():
    # 10 kN tip force plus 24 516.625 N self weight, reacted at two root nodes.
    weight = rx.inertia_load_n(2.5, (0.0, 0.0, 9806.65))
    reactions = ((1, 0.0, 5000.0, 12258.3125), (2, 0.0, 5000.0, 12258.3125))
    out = rx.equilibrium_gate(gate_export(reactions), distributed_loads={"self_weight": weight})
    assert out["fz"]["applied_n"] == pytest.approx(-24516.625)
    assert out["fz"]["residual_n"] == pytest.approx(0.0, abs=1e-9)
    # Both references describe the load direction even when supports balance it.
    for doc in (rx.__doc__, rx.inertia_load_n.__doc__):
        assert "opposite to the reference-frame acceleration" in " ".join(doc.split())
    assert out["fy"]["applied_n"] == -10000.0
    assert out["distributed_loads"] == {"self_weight": weight}


def test_reactions_to_a_pressure_fail_without_its_total():
    # A 0.01 MPa resultant over 1e6 mm^2 (10 kN, -Z, direction given by the caller).
    reactions = ((1, 0.0, 5000.0, 5000.0), (2, 0.0, 5000.0, 5000.0))
    with pytest.raises(rx.EquilibriumError, match="fz"):
        rx.equilibrium_gate(gate_export(reactions))
    out = rx.equilibrium_gate(gate_export(reactions),
                              distributed_loads={"deck_pressure": (0.0, 0.0, -10000.0)})
    assert out["fz"]["residual_n"] == 0.0


def test_pressure_only_model_needs_no_nodal_force_rows():
    reactions = ((1, 0.0, 0.0, 5000.0), (2, 0.0, 0.0, 5000.0))
    out = rx.equilibrium_gate(gate_export(reactions, applied=((11, 0.0, 0.0, 0.0),)),
                              distributed_loads={"p": (0.0, 0.0, -10000.0)})
    assert out["fz"]["applied_n"] == -10000.0


@pytest.mark.parametrize("loads", [
    {"p": (0.0, math.nan, 0.0)}, {"p": (0.0, 1.0)}, {"p": "abc"}, {"": (0.0, 0.0, 1.0)},
    {"p": (0.0, None, 0.0)}, {"p": (0.0, True, 0.0)}, [("p", (0.0, 0.0, 1.0))], {},
    {"p": (0.0, 0.0, 1e308), "q": (0.0, 0.0, 1e308)},   # sum overflows
])
def test_distributed_loads_refuse_bad_inputs(loads):
    reactions = ((1, 0.0, 5000.0, 0.0), (2, 0.0, 5000.0, 0.0))
    with pytest.raises(rx.ResultsExportError) as err:
        rx.equilibrium_gate(gate_export(reactions), distributed_loads=loads)
    assert not isinstance(err.value, rx.EquilibriumError)


def test_default_gate_output_is_unchanged():
    reactions = ((1, 0.0, 5000.0, 0.0), (2, 0.0, 5000.0, 0.0))
    out = rx.equilibrium_gate(gate_export(reactions))
    assert set(out) == {"fx", "fy", "fz"}
