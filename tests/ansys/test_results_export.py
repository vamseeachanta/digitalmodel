"""Results export block, CSV parser and equilibrium gate (#6787). Synthetic solver output only."""

from __future__ import annotations

import hashlib
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.ansys import results_export as rx
from digitalmodel.ansys.apdl_deck import parse_deck
from digitalmodel.ansys.apdl_generator import APDLGenerator, APDLScriptConfig
from digitalmodel.ansys.fea_spec import FEASpec, FEASpecRunner

EXAMPLES = Path(__file__).resolve().parents[2] / "examples" / "ansys" / "fea-spec"
META = {"load_case": "LC1", "mesh_level": 2, "deck_hash": "ab" * 32}
# 10 kN downward tip load on a cantilever plate, reacted at two root nodes.
APPLIED = [(11, 0.0, -10000.0, 0.0)]
TABLES = {
    "reactions": [(1, 0.0, 5000.0, 0.0), (2, 0.0, 5000.0, 0.0)],
    "applied_loads": APPLIED,
    "node_rotations": [(1, 0.0, 0.0, 0.0), (2, 0.0, 0.0, 0.0), (11, 0.0, 0.0, 0.0)],
    "linearised_stress": [(1, 120.5, 180.25)],
    "element_stress": [(7, 95.125)],
    "buckling": [(1, 3.75)],
}


def export(tmp_path, tables=TABLES, meta=META):
    rx.write_export(tmp_path, meta, tables)
    return tmp_path


def test_round_trip_every_table_with_units_and_load_case(tmp_path):
    out = rx.parse_results(export(tmp_path), tables=tuple(rx.TABLES))
    assert (out.load_case, out.mesh_level, out.deck_hash) == ("LC1", 2, "ab" * 32)
    assert out.units == "mm-N-MPa"
    for name, rows in TABLES.items():
        assert out.tables[name] == tuple(tuple(float(v) for v in r) for r in rows)
    assert rx.TABLES["linearised_stress"] == ("path", "membrane[MPa]", "membrane_bending[MPa]")


@pytest.mark.parametrize("reaction_y, passes", [(10005.0, True), (10020.0, False)])
def test_equilibrium_gate_0p05_percent_passes_0p2_percent_fails(tmp_path, reaction_y, passes):
    # |R + A| = 5 N (0.05 %) or 20 N (0.2 %); tolerance 0.1 % of 10000 N = 10 N.
    tables = dict(TABLES, reactions=[(1, 0.0, reaction_y / 2, 0.0), (2, 0.0, reaction_y / 2, 0.0)])
    out = rx.parse_results(export(tmp_path, tables))
    if passes:
        assert rx.equilibrium_gate(out)["fy"]["residual_n"] == pytest.approx(5.0)
    else:
        with pytest.raises(rx.EquilibriumError, match="model error.*fy"):
            rx.equilibrium_gate(out)


def test_near_zero_component_uses_absolute_floor():
    assert rx.check_equilibrium((0.4, 10000.0, 0.0), (0.0, -10000.0, 0.0))["fx"]["tolerance_n"] == 1.0
    with pytest.raises(rx.EquilibriumError, match="fx"):
        rx.check_equilibrium((5.0, 10000.0, 0.0), (0.0, -10000.0, 0.0))


def test_numpy_scalars_accepted():
    out = rx.check_equilibrium(np.array([0.0, 10000.0, 0.0]), (np.float64(0.0), np.float32(-10000.0), 0))
    assert out["fy"]["residual_n"] == 0.0


@pytest.mark.parametrize("bad", [float("nan"), None, True, np.bool_(True), "1", float("inf")])
def test_gate_refuses_unusual_inputs(bad):
    with pytest.raises(rx.ResultsExportError):
        rx.check_equilibrium((bad, 10000.0, 0.0), (0.0, -10000.0, 0.0))
    with pytest.raises(rx.ResultsExportError):
        rx.check_equilibrium((0.0, 10000.0, 0.0), (0.0, -10000.0, 0.0), rel_tol=bad)


def test_missing_table_fails(tmp_path):
    export(tmp_path)
    (tmp_path / "reactions.csv").unlink()
    with pytest.raises(rx.ResultsExportError, match="missing table 'reactions'"):
        rx.parse_results(tmp_path)


@pytest.mark.parametrize("cell", ["nan", "", "inf", "9.876543210123456E+90", "x"])
def test_non_finite_empty_or_sentinel_value_fails(tmp_path, cell):
    export(tmp_path)
    path = tmp_path / "reactions.csv"
    path.write_text(path.read_text().replace("5000.0", cell, 1))
    with pytest.raises(rx.ResultsExportError):
        rx.parse_results(tmp_path)


def test_unknown_unit_and_empty_table_fail(tmp_path):
    export(tmp_path)
    path = tmp_path / "reactions.csv"
    path.write_text(path.read_text().replace("fy[N]", "fy[kN]"))
    with pytest.raises(rx.ResultsExportError, match="unknown unit 'kN'"):
        rx.parse_results(tmp_path)
    path.write_text("node,fx[N],fy[N],fz[N]\n")
    with pytest.raises(rx.ResultsExportError, match="no rows"):
        rx.parse_results(tmp_path)


def test_bad_metadata_file_fails(tmp_path):
    export(tmp_path, meta=dict(META, mesh_level=True))
    with pytest.raises(rx.ResultsExportError, match="bad metadata"):
        rx.parse_results(tmp_path)
    (tmp_path / "results_meta.csv").write_text("key,value,extra\n")
    with pytest.raises(rx.ResultsExportError, match="key,value"):
        rx.parse_results(tmp_path)


@pytest.mark.parametrize("meta", [dict(META, mesh_level=True), dict(META, load_case="a'b"),
                                  dict(META, deck_hash="xyz"), dict(META, mesh_level=None)])
def test_block_refuses_bad_metadata(meta):
    with pytest.raises(rx.ResultsExportError):
        rx.results_export_block(**meta)


def test_appended_block_identical_for_every_deck_generator():
    decks = [APDLGenerator().generate_full_script(APDLScriptConfig()),
             FEASpecRunner(FEASpec.from_yaml(EXAMPLES / "pressure_vessel.yml")).generate("pressure")]
    tails = []
    for deck in decks:
        full = rx.append_results_export(deck, "LC1", 2)
        digest = hashlib.sha256(deck.encode()).hexdigest()
        tail = full[len(deck.rstrip("\n")) + 1:]
        assert tail == rx.results_export_block("LC1", 2, digest)
        tails.append(tail.replace(digest, "<hash>"))
    assert tails[0] == tails[1]
    writes = {w for _, w in parse_deck(tails[0]).writes}
    assert writes == {"results_meta.csv", "reactions.csv", "applied_loads.csv", "node_rotations.csv"}
    # Snapshot: any change to the block text is deliberate and updates this digest.
    assert hashlib.sha256(tails[0].encode()).hexdigest()[:16] == "4cf4fc44abd49895"


def gate_export(**tables):
    return rx.ResultsExport("LC1", 0, "a" * 64, rx.UNITS, dict(
        {k: tuple(TABLES[k]) for k in ("reactions", "applied_loads", "node_rotations")}, **tables))


def test_gate_accepts_int32_ids_and_numpy_cells():
    ok = gate_export(reactions=((np.int32(1), 0.0, np.float32(5000.0), 0), (np.int64(2), 0, 5000.0, 0)))
    assert rx.equilibrium_gate(ok)["fy"]["residual_n"] == 0.0


@pytest.mark.parametrize("tables", [
    {"reactions": (), "applied_loads": ()},                    # both empty: not read as zero
    {"applied_loads": ()},
    {"reactions": ((1, 0.0, 10000.0),)},                       # 3-cell row
    {"reactions": ((1, 0.0, float("nan"), 0.0),)},
    {"reactions": ((1, 0.0, None, 0.0),)},
    {"reactions": ((1.5, 0.0, 10000.0, 0.0),)},
    {"reactions": ((1, 0.0, 5000.0, 0.0), (1, 0.0, 5000.0, 0.0))},   # duplicate node
    {"applied_loads": None},
    {"node_rotations": ()},
    {"node_rotations": ((1, 0.0, 0.0, 0.0), (2, 0.0, 0.0, 0.0))},    # loaded node 11 not listed
])
def test_gate_refuses_empty_missing_or_malformed_tables(tables):
    with pytest.raises(rx.ResultsExportError) as err:
        rx.equilibrium_gate(gate_export(**tables))
    assert not isinstance(err.value, rx.EquilibriumError)


def test_gate_refuses_absent_table_and_non_export():
    partial = rx.ResultsExport("LC1", 0, "a" * 64, rx.UNITS, {"reactions": tuple(TABLES["reactions"])})
    for bad in (partial, None, {"reactions": ()}):
        with pytest.raises(rx.ResultsExportError):
            rx.equilibrium_gate(bad)


def test_rotated_loaded_node_is_refused_not_summed():
    # Support rotated +90 deg about Z: global FY = +10 000 N is reported as nodal FX = +10 000 N.
    rotated = gate_export(reactions=((1, 10000.0, 0.0, 0.0),),
                          node_rotations=((1, 90.0, 0.0, 0.0), (11, 0.0, 0.0, 0.0)))
    with pytest.raises(rx.ResultsExportError, match="rotated nodes not supported") as err:
        rx.equilibrium_gate(rotated)
    assert not isinstance(err.value, rx.EquilibriumError)
    # A rotated node with no force does not enter the sums and is allowed.
    idle = gate_export(node_rotations=tuple(TABLES["node_rotations"]) + ((5, 0.0, 30.0, 0.0),))
    assert rx.equilibrium_gate(idle)["fy"]["residual_n"] == 0.0


def test_block_writes_node_rotation_angles():
    block = rx.results_export_block("LC1", 0, "a" * 64)
    for c in ("XY", "YZ", "ZX"):
        assert f",NODE,DMXI,ANG,{c}" in block
    assert "('node,thxy[deg],thyz[deg],thzx[deg]')" in block


def test_duplicate_node_row_fails_parse(tmp_path):
    export(tmp_path, dict(TABLES, reactions=[(1, 0.0, 5000.0, 0.0), (1, 0.0, 5000.0, 0.0)]))
    with pytest.raises(rx.ResultsExportError, match="duplicate id"):
        rx.parse_results(tmp_path)


@pytest.mark.parametrize("call", [
    lambda: rx.check_equilibrium(None, (0.0, 0.0, 0.0)),
    lambda: rx.check_equilibrium((x for x in (0.0, 0.0, 0.0)), (0.0, 0.0, 0.0)),
    lambda: rx.parse_results(None),
    lambda: rx.parse_results(".", tables=None),
])
def test_none_and_non_sequence_inputs_raise_results_export_error(call):
    with pytest.raises(rx.ResultsExportError):
        call()
