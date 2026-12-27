"""Padeye deck with the #6787 results-export block (offline; no native FE result)."""

from __future__ import annotations

import hashlib

import pytest

from digitalmodel.ansys import results_export as rx
from digitalmodel.ansys.padeye import PadeyeGeometry, generate_padeye_apdl, write_padeye_inp


def test_default_deck_carries_no_export_block():
    deck = generate_padeye_apdl(PadeyeGeometry())
    assert "Results export (#6787)" not in deck
    assert "*CFOPEN,reactions,csv" not in deck


def test_export_block_follows_the_unchanged_deck_with_its_hash():
    geom = PadeyeGeometry(sling_angle_deg=20.0)
    deck = generate_padeye_apdl(geom)
    full = generate_padeye_apdl(geom, export_load_case="SLING20", export_mesh_level=3)
    assert full.startswith(deck.rstrip("\n") + "\n")
    tail = full[len(deck.rstrip("\n")) + 1:]
    digest = hashlib.sha256(deck.encode("utf-8")).hexdigest()
    assert tail == rx.results_export_block("SLING20", 3, digest)
    # Snapshot of the block, identical to every other generator's static block.
    assert tail.splitlines()[:4] == [
        f"! ===== Results export (#6787), schema {rx.SCHEMA}, units {rx.UNITS} =====",
        "FINISH", "/POST1", "SET,LAST"]
    assert full.endswith("FINISH\n")


def test_block_runs_after_the_deck_post_and_its_own_csv():
    full = generate_padeye_apdl(PadeyeGeometry(), export_load_case="LC1")
    block_at = full.index("! ===== Results export (#6787)")
    assert full.rindex("SOLVE") < block_at
    assert full.rindex("*CFOPEN,padeye_result,csv") < block_at
    for table in rx.STATIC_TABLES:
        assert full.index(f"*CFOPEN,{table},csv") > block_at


def test_padeye_loads_meet_the_gate_preconditions():
    deck = generate_padeye_apdl(PadeyeGeometry())
    # Applied loads are F commands only: no surface, body or inertia load that
    # the applied_loads table would miss.
    for command in ("SF,", "SFA,", "SFE,", "SFL,", "ACEL,", "OMEGA,", "BF,", "BFE,"):
        assert not any(line.startswith(command) for line in deck.splitlines())
    # No nodal rotation: the gate sums RF and F as global components.
    assert "NROTAT" not in deck


def test_invalid_export_metadata_raises_before_any_text():
    with pytest.raises(rx.ResultsExportError):
        generate_padeye_apdl(PadeyeGeometry(), export_load_case="bad case")
    with pytest.raises(rx.ResultsExportError):
        generate_padeye_apdl(PadeyeGeometry(), export_load_case="LC1", export_mesh_level=-1)


def test_invalid_geometry_still_raises_value_error_with_export():
    with pytest.raises(ValueError, match="invalid padeye geometry"):
        generate_padeye_apdl(PadeyeGeometry(hole_diameter_mm=500), export_load_case="LC1")


def test_write_padeye_inp_passes_the_export_through(tmp_path):
    geom = PadeyeGeometry()
    out = write_padeye_inp(geom, tmp_path / "padeye.inp", export_load_case="LC1",
                           export_mesh_level=1)
    assert out.read_text(encoding="utf-8") == generate_padeye_apdl(
        geom, export_load_case="LC1", export_mesh_level=1)
    plain = write_padeye_inp(geom, tmp_path / "plain.inp")
    assert plain.read_text(encoding="utf-8") == generate_padeye_apdl(geom)


def test_gate_on_synthetic_padeye_export(tmp_path):
    """Synthetic CSV only: reactions balancing the padeye's own applied totals."""
    geom = PadeyeGeometry(sling_angle_deg=30.0)
    deck = generate_padeye_apdl(geom)
    load_n = geom.sling_load_kn * 1000.0
    fx, fy = load_n * 0.5, load_n * (3 ** 0.5) / 2  # sin 30 and cos 30
    meta = {"load_case": "LC1", "mesh_level": "0",
            "deck_hash": hashlib.sha256(deck.encode("utf-8")).hexdigest()}
    loaded = [(n, fx / 4, fy / 4, 0.0) for n in (101, 102, 103, 104)]
    for scale, ok in ((1.0005, True), (1.002, False)):
        support = [(n, -fx * scale / 2, -fy * scale / 2, 0.0) for n in (1, 2)]
        rotations = [(n, 0.0, 0.0, 0.0) for n in (1, 2, 101, 102, 103, 104)]
        folder = tmp_path / str(scale)
        folder.mkdir()
        rx.write_export(folder, meta, {"reactions": support, "applied_loads": loaded,
                                       "node_rotations": rotations})
        export = rx.parse_results(folder)
        if ok:
            rx.equilibrium_gate(export)
        else:
            with pytest.raises(rx.EquilibriumError):
                rx.equilibrium_gate(export)
