"""Pressure-vessel screening deck with the #6787 results-export block (offline)."""

from __future__ import annotations

import hashlib

import pytest

from digitalmodel.ansys import results_export as rx
from digitalmodel.ansys.pressure_vessel import (
    DesignConditions,
    PressureVesselGenerator,
    VesselGeometry,
    pv_distributed_loads,
)


def _deck(**kwargs) -> str:
    return PressureVesselGenerator().generate_pv_apdl(VesselGeometry(), DesignConditions(),
                                                      **kwargs)


def test_default_deck_carries_no_export_block():
    deck = _deck()
    assert "Results export (#6787)" not in deck
    assert "*CFOPEN,reactions,csv" not in deck


@pytest.mark.parametrize("thermal, hydro", [(True, False), (False, True)])
def test_export_block_follows_the_unchanged_deck_with_its_hash(thermal, hydro):
    deck = _deck(include_thermal=thermal, include_hydrotest=hydro)
    full = _deck(include_thermal=thermal, include_hydrotest=hydro,
                 export_load_case="PV1", export_mesh_level=2)
    assert full.startswith(deck.rstrip("\n") + "\n")
    tail = full[len(deck.rstrip("\n")) + 1:]
    digest = hashlib.sha256(deck.encode("utf-8")).hexdigest()
    assert tail == rx.results_export_block("PV1", 2, digest)
    block_at = full.index("! ===== Results export (#6787)")
    assert full.rindex("SOLVE") < block_at
    assert full.rindex("*CFOPEN,pv_result,csv") < block_at


def test_deck_loads_are_one_line_pressure_and_no_rotated_node():
    lines = _deck().splitlines()
    # The applied_loads table holds F commands only; the deck has none, so the
    # pressure resultant reaches the gate through distributed_loads.
    assert [ln.split(",")[0] for ln in lines if ln.startswith("SFL,")] == ["SFL"]
    for command in ("F,", "FK,", "SF,", "SFA,", "SFE,", "ACEL,", "OMEGA,", "BF,", "BFE,"):
        assert not any(ln.startswith(command) for ln in lines)
    assert not any("NROTAT" in ln for ln in lines)


def test_pressure_resultant_is_zero_with_no_end_cap():
    # The pressure acts normal to the inner wall (radial, X) of an open
    # axisymmetric slice: over the full circumference the radial ring load
    # sums to zero, and with no end cap it has no axial (Y) component.
    loads = pv_distributed_loads(VesselGeometry(), DesignConditions())
    assert loads == {"internal_pressure": (0.0, 0.0, 0.0)}


def test_pressure_resultant_refuses_a_non_positive_pressure():
    with pytest.raises(ValueError, match="pressure"):
        pv_distributed_loads(VesselGeometry(), DesignConditions(design_pressure_mpa=0.0))


def _export(tmp_path, deck, support):
    meta = {"load_case": "PV1", "mesh_level": "0",
            "deck_hash": hashlib.sha256(deck.encode("utf-8")).hexdigest()}
    tmp_path.mkdir()
    zeros = [(n, 0.0, 0.0, 0.0) for n, *_ in support]
    rx.write_export(tmp_path, meta, {"reactions": support, "applied_loads": zeros,
                                     "node_rotations": zeros})
    return rx.parse_results(tmp_path)


def test_gate_on_synthetic_pressure_vessel_export(tmp_path):
    """Synthetic CSV only: the UY restraints carry no load when nothing loads the slice axially."""
    deck = _deck()
    loads = pv_distributed_loads(VesselGeometry(), DesignConditions())
    balanced = _export(tmp_path / "ok", deck, [(1, 0.0, 0.3, 0.0), (2, 0.0, -0.2, 0.0)])
    out = rx.equilibrium_gate(balanced, distributed_loads=loads)
    assert out["distributed_loads"] == loads
    # An unintended axial load (e.g. a pressure applied as an end-cap thrust)
    # leaves a net axial reaction; the gate stops the run as a model error.
    capped = _export(tmp_path / "bad", deck, [(1, 0.0, 5000.0, 0.0), (2, 0.0, 5000.0, 0.0)])
    with pytest.raises(rx.EquilibriumError):
        rx.equilibrium_gate(capped, distributed_loads=loads)
