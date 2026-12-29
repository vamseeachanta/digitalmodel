"""Mudmat deck with the #6787 results-export block and its pressure totals (offline)."""

from __future__ import annotations

import hashlib

import pytest

from digitalmodel.ansys import results_export as rx
from digitalmodel.ansys.mudmat import (
    MudmatGeometry,
    generate_mudmat_apdl,
    mudmat_distributed_loads,
    write_mudmat_inp,
)


def test_default_deck_carries_no_export_block():
    deck = generate_mudmat_apdl(MudmatGeometry())
    assert "Results export (#6787)" not in deck
    assert "*CFOPEN,reactions,csv" not in deck


def test_export_block_follows_the_unchanged_deck_with_its_hash():
    geom = MudmatGeometry(moment_kNm=200.0)
    deck = generate_mudmat_apdl(geom)
    full = generate_mudmat_apdl(geom, export_load_case="MM200", export_mesh_level=2)
    assert full.startswith(deck.rstrip("\n") + "\n")
    tail = full[len(deck.rstrip("\n")) + 1:]
    digest = hashlib.sha256(deck.encode("utf-8")).hexdigest()
    assert tail == rx.results_export_block("MM200", 2, digest)
    block_at = full.index("! ===== Results export (#6787)")
    assert full.rindex("SOLVE") < block_at
    assert full.rindex("*CFOPEN,mudmat_result,csv") < block_at


def test_mudmat_loads_are_two_pressures_and_no_rotated_node():
    deck = generate_mudmat_apdl(MudmatGeometry())
    lines = deck.splitlines()
    # The applied_loads table holds F commands only; the deck has none, so both
    # pressure totals reach the gate through distributed_loads.
    assert [ln.split(",")[0] for ln in lines if ln.startswith("SFE,")] == ["SFE", "SFE"]
    for command in ("F,", "FK,", "SF,", "SFA,", "ACEL,", "OMEGA,", "BF,", "BFE,"):
        assert not any(ln.startswith(command) for ln in lines)
    assert "NROTAT" not in deck


def test_pressure_totals_are_the_vertical_load_on_opposite_faces():
    # Default case: V = 800 kN, M = 400 kN m, L = 4000 mm, B = 3000 mm.
    # Applied field: p_uniform * L * B = 800 000 / 12e6 * 12e6 = 800 000 N (the
    # moment gradient integrates to zero force). Soil patch: e = 4e8 / 8e5 =
    # 500 mm, L_eff = 3000 mm, q = 8e5 / 9e6 MPa over 9e6 mm^2 = 800 000 N.
    loads = mudmat_distributed_loads(MudmatGeometry())
    assert set(loads) == {"applied_field_pressure", "soil_reaction_pressure"}
    assert loads["applied_field_pressure"] == pytest.approx((0.0, 0.0, -800000.0), rel=1e-12)
    assert loads["soil_reaction_pressure"] == pytest.approx((0.0, 0.0, 800000.0), rel=1e-12)


def test_pressure_totals_refuse_an_invalid_geometry():
    with pytest.raises(ValueError, match="invalid mudmat geometry"):
        mudmat_distributed_loads(MudmatGeometry(moment_kNm=2000.0))


def test_write_mudmat_inp_passes_the_export_through(tmp_path):
    geom = MudmatGeometry()
    out = write_mudmat_inp(geom, tmp_path / "mudmat.inp", export_load_case="LC1",
                           export_mesh_level=1)
    assert out.read_text(encoding="utf-8") == generate_mudmat_apdl(
        geom, export_load_case="LC1", export_mesh_level=1)
    plain = write_mudmat_inp(geom, tmp_path / "plain.inp")
    assert plain.read_text(encoding="utf-8") == generate_mudmat_apdl(geom)


def _export(tmp_path, deck, support):
    meta = {"load_case": "LC1", "mesh_level": "0",
            "deck_hash": hashlib.sha256(deck.encode("utf-8")).hexdigest()}
    tmp_path.mkdir()
    rotations = [(n, 0.0, 0.0, 0.0) for n, *_ in support]
    applied = [(n, 0.0, 0.0, 0.0) for n, *_ in support]
    rx.write_export(tmp_path, meta, {"reactions": support, "applied_loads": applied,
                                     "node_rotations": rotations})
    return rx.parse_results(tmp_path)


@pytest.mark.parametrize("moment, expected", [(400.0, 887_500), (0.0, 800_000)])
def test_same_face_replacement_resultant(tmp_path, moment, expected):
    geom = MudmatGeometry(moment_kNm=moment)
    deck = generate_mudmat_apdl(geom).replace("SFE,ALL,2,", "SFE,ALL,1,")
    assert deck.count("SFE,ALL,1,") == 2
    assert "SFCUM," not in deck
    # SFCUM defaults to replacement. Integrate the retained linear field
    # to the patch edge, then the uniform patch alone (printed pressures).
    p0, q = [float(line.split(",")[-1]) for line in deck.splitlines() if line.startswith("SFE,")]
    slope = float(deck.split("SFGRAD,PRES,0,X,0,")[1].splitlines()[0])
    edge = float(deck.split("ESEL,S,CENT,X,")[1].split(",")[0])
    reaction = ((p0 + slope * edge / 2) * edge + q * (4000 - edge)) * 3000
    assert reaction == pytest.approx(expected, abs=0.1)
    assert f"{reaction:,.0f} N" in mudmat_distributed_loads.__doc__
    result = _export(tmp_path / "replacement", deck, [(1, 0.0, 0.0, reaction)])
    with pytest.raises(rx.EquilibriumError, match="fz"):
        rx.equilibrium_gate(result, distributed_loads=mudmat_distributed_loads(geom))


def test_gate_on_synthetic_mudmat_export(tmp_path):
    """Synthetic CSV only: the restraints carry no load when both pressures act as intended."""
    geom = MudmatGeometry()
    deck = generate_mudmat_apdl(geom)
    loads = mudmat_distributed_loads(geom)
    balanced = _export(tmp_path / "ok", deck, [(1, 0.0, 0.0, 0.2), (2, 0.0, 0.0, -0.1),
                                               (3, 0.0, 0.0, 0.3)])
    out = rx.equilibrium_gate(balanced, distributed_loads=loads)
    assert out["distributed_loads"] == loads
    # Two additive, same-direction resultants of V each give a synthetic 2V reaction.
    additive = _export(tmp_path / "bad", deck, [(1, 0.0, 0.0, 800000.0),
                                                (2, 0.0, 0.0, 400000.0),
                                                (3, 0.0, 0.0, 400000.0)])
    with pytest.raises(rx.EquilibriumError):
        rx.equilibrium_gate(additive, distributed_loads=loads)
