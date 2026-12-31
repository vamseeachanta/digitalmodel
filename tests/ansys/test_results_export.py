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
    "panel_stress": [(1, 2.0e6, 2.4e8, -1.0e8, 3.0e7)],
}


def export(tmp_path, tables=TABLES, meta=META):
    rx.write_export(tmp_path, meta, tables)
    return tmp_path


def test_round_trip_every_table_with_units_and_load_case(tmp_path):
    out = rx.parse_results(export(tmp_path, meta=dict(META, linearised_measure="EQV",
                                                       panel_1="DECK_A rsys 11")),
                           tables=tuple(rx.TABLES))
    assert (out.load_case, out.mesh_level, out.deck_hash) == ("LC1", 2, "ab" * 32)
    assert out.units == "mm-N-MPa"
    assert out.linearised_measure == "EQV"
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


def test_exact_limits_and_next_force():
    # Issue #6787 gives 0.1%. The 1 N floor meets that limit at 1000 N.
    for applied, limit in ((0, 1), (1000, 1), (10000, 10)):
        reaction = applied + limit
        forces = (-applied, 0, 0)
        result = rx.check_equilibrium((reaction, 0, 0), forces)["fx"]
        assert result["residual_n"] == result["tolerance_n"] == limit
        with pytest.raises(rx.EquilibriumError):
            rx.check_equilibrium((np.nextafter(float(reaction), np.inf), 0, 0), forces)


@pytest.mark.parametrize("vector", [b"\0\0\0", bytearray(3), {0, 1, -1}])
def test_force_components_need_an_ordered_numeric_sequence(vector):
    with pytest.raises(rx.ResultsExportError):
        rx.check_equilibrium(vector, (0, 0, 0))


@pytest.mark.parametrize("value, rel", [(1e308, 1.9), (1e308, 2.0), (10**400, 1.0)])
def test_force_comparison_requires_representable_values(value, rel):
    # Two like forces give 200% residual. An infinite tolerance cannot certify a pass.
    with pytest.raises(rx.ResultsExportError):
        rx.check_equilibrium((value, 0, 0), (value, 0, 0), rel_tol=rel)


@pytest.mark.parametrize("force", [rx.SENTINEL, rx.SENTINEL / 2, 1e308])
def test_direct_gate_cannot_cancel_unretrieved_cells(force):
    out = gate_export(reactions=((1, force, 0, 0),), applied_loads=((11, -force, 0, 0),))
    with pytest.raises(rx.ResultsExportError):
        rx.equilibrium_gate(out)


@pytest.mark.parametrize("field, value", [("units", "m-kN-Pa"), ("mesh_level", True),
                                          ("load_case", ""), ("deck_hash", None)])
def test_direct_gate_checks_export_metadata(field, value):
    fields = vars(gate_export()).copy()
    fields[field] = value
    with pytest.raises(rx.ResultsExportError):
        rx.equilibrium_gate(rx.ResultsExport(**fields))


def test_node_ids_must_not_round_to_another_nodes_axes():
    out = gate_export(reactions=((2**53 + 1, 0, 10000, 0),),
                      node_rotations=((2**53, 0, 0, 0), (11, 0, 0, 0)))
    with pytest.raises(rx.ResultsExportError):
        rx.equilibrium_gate(out)


@pytest.mark.parametrize("cell", ["1.00000000000000001", "9007199254740993"])
def test_csv_id_must_be_an_exact_integer(tmp_path, cell):
    export(tmp_path, dict(TABLES, reactions=[(cell, 0, 10000, 0)]))
    with pytest.raises(rx.ResultsExportError):
        rx.parse_results(tmp_path)


@pytest.mark.parametrize("angle", ["1e-400", "0_0"])
def test_bad_angle_cannot_become_zero(tmp_path, angle):
    export(tmp_path, dict(TABLES, node_rotations=[(1, angle, 0, 0), (2, 0, 0, 0), (11, 0, 0, 0)]))
    with pytest.raises(rx.ResultsExportError):
        rx.parse_results(tmp_path)


@pytest.mark.parametrize("old, new", [("key,value", "wrong,header"), ("units,", "units,kN\nunits,"),
                                     ("mesh_level,2", "mesh_level,2_0")])
def test_ambiguous_metadata_fails(tmp_path, old, new):
    path = export(tmp_path) / "results_meta.csv"
    path.write_text(path.read_text().replace(old, new))
    with pytest.raises(rx.ResultsExportError):
        rx.parse_results(tmp_path)


@pytest.mark.parametrize("last", [b'"0', b'\xff'])
def test_damaged_csv_fails_as_export_error(tmp_path, last):
    path = export(tmp_path) / "reactions.csv"
    path.write_bytes(b"node,fx[N],fy[N],fz[N]\n1,0,10000," + last)
    with pytest.raises(rx.ResultsExportError):
        rx.parse_results(tmp_path)


def test_empty_folder_cannot_pick_up_an_old_run(tmp_path, monkeypatch):
    monkeypatch.chdir(export(tmp_path))
    with pytest.raises(rx.ResultsExportError):
        rx.parse_results("")


def test_metadata_fits_vwrite_format():
    # ANSYS *VWRITE permits 80 format characters including 15 for ('mesh_level,').
    block = rx.results_export_block("L" * 64, 10**65 - 1, "a" * 64)
    assert max(map(len, block.splitlines())) == 80
    with pytest.raises(rx.ResultsExportError):
        rx.results_export_block("L", 10**65, "a" * 64)


@pytest.mark.parametrize("from_csv", [False, True])
def test_integer_conversion_cannot_hide_a_two_newton_miss(tmp_path, from_csv):
    # At 2**55 the float spacing is 8 N. Rounding before summation loses 2 N > 1 N.
    large = 2**55
    tables = dict(TABLES, reactions=[(1, large + 2, 0, 0), (2, -large, 0, 0)],
                  applied_loads=[(11, 0, 0, 0)])
    with pytest.raises(rx.ResultsExportError):
        out = rx.parse_results(export(tmp_path, tables)) if from_csv else gate_export(**tables)
        rx.equilibrium_gate(out)


def test_numpy_time_is_not_a_force_or_mesh_level():
    duration = np.timedelta64(1, "ns")
    with pytest.raises(rx.ResultsExportError):
        rx.check_equilibrium((duration, 0, 0), (0, 0, 0))
    with pytest.raises(rx.ResultsExportError):
        rx.results_export_block("L", duration, "a" * 64)


def test_apdl_padded_fields_and_zero_floor(tmp_path):
    path = export(tmp_path) / "reactions.csv"
    path.write_text("node,fx[N],fy[N],fz[N]\n"
                    "        1.,  0.0000000000000000E+00,  0.1000000000000000E+05,  0.0000000000000000E+00\n")
    force = rx.equilibrium_gate(rx.parse_results(tmp_path), abs_floor_n=0)
    assert force["fy"]["reaction_n"] == 10000
    assert force["fx"]["tolerance_n"] == 0


# --- element_stress and buckling writers (#6787 remainder) ------------------------------


def test_default_block_is_unchanged_by_the_optional_tables():
    digest = "a" * 64
    assert rx.results_export_block("LC1", 2, digest) == rx.results_export_block(
        "LC1", 2, digest, tables=("reactions", "applied_loads", "node_rotations"))


def test_element_stress_writer_uses_the_element_table_and_selected_elements():
    block = rx.results_export_block("LC1", 0, "a" * 64,
                                    tables=("reactions", "applied_loads", "node_rotations",
                                            "element_stress"))
    lines = block.splitlines()
    assert "ETABLE,DMXSEQV,S,EQV" in lines
    assert "*GET,DMXEMAX,ELEM,0,NUM,MAX" in lines
    assert "*IF,ESEL(DMXI),EQ,1,THEN" in lines
    get = lines.index("*GET,DMXS,ELEM,DMXI,ETAB,DMXSEQV")
    assert lines[get - 1] == f"DMXS={rx.SENTINEL:.15E}"   # preset, so an unretrieved cell fails
    assert "('element,seqv[MPa]')" in lines
    assert lines[get + 1:get + 3] == ["*VWRITE,DMXI,DMXS", "(F10.0,',',E24.16)"]
    writes = {w for _, w in parse_deck(block).writes}
    assert "element_stress.csv" in writes
    # The element table is written in /POST1 at SET,LAST.
    assert lines.index("SET,LAST") < lines.index("ETABLE,DMXSEQV,S,EQV") < len(lines) - 1
    assert lines[-1] == "FINISH"


@pytest.mark.parametrize("tables", [(), ("buckling",), ("linearised_stress",), ("reactions", "reactions"),
                                    ("element_stress",), "reactions", None, ("nope",)])
def test_static_block_refuses_tables_it_cannot_write(tables):
    with pytest.raises(rx.ResultsExportError):
        rx.results_export_block("LC1", 0, "a" * 64, tables=tables)


def test_appended_element_stress_block_round_trips_through_the_parser(tmp_path):
    deck = APDLGenerator().generate_full_script(APDLScriptConfig())
    full = rx.append_results_export(deck, "LC1", 2, tables=rx.STATIC_TABLES + ("element_stress",))
    assert full.endswith(rx.results_export_block("LC1", 2, hashlib.sha256(deck.encode()).hexdigest(),
                                                 tables=rx.STATIC_TABLES + ("element_stress",)))
    # Fake solver output in the block's *VWRITE format (F10.0 id, E24.16 value).
    export(tmp_path)
    (tmp_path / "element_stress.csv").write_text(
        "element,seqv[MPa]\n       7.,  0.9512500000000000E+02\n       9.,  0.1205000000000000E+03\n")
    out = rx.parse_results(tmp_path, tables=("element_stress",))
    assert out.tables["element_stress"] == ((7.0, 95.125), (9.0, 120.5))


def test_buckling_block_loops_every_set_and_reads_the_load_factor():
    block = rx.buckling_export_block("LC1-buckle", 1, "b" * 64)
    lines = block.splitlines()
    assert lines[:3] == ["! ===== Buckling export (#6787), schema 1, units mm-N-MPa =====",
                         "FINISH", "/POST1"]
    assert "*GET,DMXNSET,ACTIVE,0,SET,NSET" in lines
    loop = lines.index("*DO,DMXI,1,DMXNSET")
    assert lines[loop + 1] == "SET,,,,,,,DMXI"          # NSET is the 7th SET field
    assert lines[loop + 2:loop + 4] == [f"DMXF={rx.SENTINEL:.15E}", "*GET,DMXF,ACTIVE,0,SET,FREQ"]
    assert lines[loop + 4:loop + 6] == ["*VWRITE,DMXI,DMXF", "(F10.0,',',E24.16)"]
    assert "('mode,factor[-]')" in lines
    assert {w for _, w in parse_deck(block).writes} == {"results_meta.csv", "buckling.csv"}
    assert "('load_case,LC1-buckle')" in lines and "('deck_hash," + "b" * 64 + "')" in lines
    assert max(map(len, lines)) <= 80


def test_appended_buckling_block_and_parse(tmp_path):
    deck = "/PREP7\nET,1,SHELL181\n"
    full = rx.append_buckling_export(deck, "LC1", 0)
    assert full == deck + rx.buckling_export_block("LC1", 0, hashlib.sha256(deck.encode()).hexdigest())
    rx.write_export(tmp_path, dict(META, mesh_level=0), {"buckling": [(1, 3.75), (2, 5.5)]})
    out = rx.parse_results(tmp_path, tables=("buckling",))
    assert out.tables["buckling"] == ((1.0, 3.75), (2.0, 5.5))


@pytest.mark.parametrize("cell", ["", "nan", "inf", f"{rx.SENTINEL:.15E}"])
def test_buckling_factor_never_read_as_zero_or_unretrieved(tmp_path, cell):
    rx.write_export(tmp_path, META, {"buckling": [(1, 3.75)]})
    (tmp_path / "buckling.csv").write_text(f"mode,factor[-]\n1,{cell}\n")
    with pytest.raises(rx.ResultsExportError):
        rx.parse_results(tmp_path, tables=("buckling",))


def test_buckling_block_refuses_bad_metadata():
    with pytest.raises(rx.ResultsExportError):
        rx.buckling_export_block("bad case", 0, "a" * 64)
    with pytest.raises(rx.ResultsExportError):
        rx.append_buckling_export("  ", "LC1", 0)


def test_element_stress_and_buckling_snapshots():
    # Any change to these block texts is deliberate and updates the digests.
    static = rx.results_export_block("LC1", 2, "0" * 64, tables=rx.STATIC_TABLES + ("element_stress",))
    buckle = rx.buckling_export_block("LC1", 2, "0" * 64)
    assert hashlib.sha256(static.encode()).hexdigest()[:16] == "4b4fc69f237ec594"
    assert hashlib.sha256(buckle.encode()).hexdigest()[:16] == "c1ce37a8036eafc8"


def test_element_stress_preserves_existing_deck_component():
    # DMXESEL holds element 1 while the deck requests stress for element 2.
    deck = "ESEL,S,ELEM,,1\nCM,DMXESEL,ELEM\nESEL,S,ELEM,,2\n"
    # Check emitted commands only. A licensed run would need to check the CSV
    # and independently reselect DMXESEL to verify its membership.
    for extra in ((), ("linearised_stress",), ("panel_stress",),
                  ("linearised_stress", "panel_stress")):
        full = rx.append_results_export(
            deck, "LC1", 2, tables=rx.STATIC_TABLES + ("element_stress",) + extra,
            paths=[(1, 2)] if "linearised_stress" in extra else None,
            panels=[("P1", 0)] if "panel_stress" in extra else None,
        )
        assert full.startswith(deck)
        block = full[len(deck):].splitlines()
        assert not any(line.startswith(("CM,", "CMDELE,")) or "DMXESEL" in line for line in block)
        panel_selections = ["CMSEL,S,P1"] if "panel_stress" in extra else []
        assert [line for line in block if line.startswith("CMSEL,")] == panel_selections
        close = block.index("*CFCLOS")
        assert not any(line.startswith(("ESEL,", "ALLSEL,", "CMSEL,")) for line in block[:close])
        guard = block.index("*IF,ESEL(DMXI),EQ,1,THEN")
        read = block.index("*GET,DMXS,ELEM,DMXI,ETAB,DMXSEQV")
        write = block.index("*VWRITE,DMXI,DMXS")
        assert guard < read < write < block.index("*ENDIF") < close < block.index("ALLSEL,ALL")


def test_element_stress_keeps_the_deck_element_selection():
    block = rx.results_export_block("LC1", 0, "a" * 64,
                                    tables=rx.STATIC_TABLES + ("element_stress",))
    lines = block.splitlines()
    etable = lines.index("ETABLE,DMXSEQV,S,EQV")
    assert lines.index("SET,LAST") < lines.index("NSEL,ALL") < etable
    assert lines.index("*CFCLOS", etable) < lines.index("ALLSEL,ALL") < lines.index("*CFOPEN,reactions,csv")
    assert not any(line.startswith(("ESEL,", "ALLSEL,", "CMSEL,")) for line in lines[:etable])
    # The default block neither saves nor restores a selection.
    default = rx.results_export_block("LC1", 0, "a" * 64).splitlines()
    assert not any(line.startswith(("CM,", "CMSEL")) for line in default)


LIN = rx.STATIC_TABLES + ("linearised_stress",)


def test_linearised_writer_defines_each_path_by_nodes_and_reads_section_results():
    block = rx.results_export_block("LC1", 0, "a" * 64, tables=LIN, paths=[(10, 20), (31, 42)])
    lines = block.splitlines()
    assert "('linearised_measure,EQV')" in lines
    assert "('path,membrane[MPa],membrane_bending[MPa]')" in lines
    for k, (inside, outside) in enumerate([(10, 20), (31, 42)], start=1):
        start = lines.index(f"! path {k}: node {inside} (inside) to node {outside} (outside)")
        assert lines[start + 1:start + 5] == ["PATH,DMXLP,2", f"PPATH,1,{inside}",
                                              f"PPATH,2,{outside}", "PRSECT"]
        # MEMBRANE is valid only with INSIDE; SUM is read at both ends (PyMAPDL 0.74.1 *GET SECTION).
        assert lines[start + 5:start + 11] == [
            f"DMXM={rx.SENTINEL:.15E}", "*GET,DMXM,SECTION,MEMBRANE,INSIDE,S,EQV",
            f"DMXB1={rx.SENTINEL:.15E}", "*GET,DMXB1,SECTION,SUM,INSIDE,S,EQV",
            f"DMXB2={rx.SENTINEL:.15E}", "*GET,DMXB2,SECTION,SUM,OUTSIDE,S,EQV"]
        assert lines[start + 11:start + 18] == [
            "DMXB=DMXB1", "*IF,DMXB2,GT,DMXB1,THEN", "DMXB=DMXB2", "*ENDIF",
            f"DMXK={k}", "*VWRITE,DMXK,DMXM,DMXB", "(F10.0,',',E24.16,',',E24.16)"]
    assert {w for _, w in parse_deck(block).writes} >= {"results_meta.csv", "linearised_stress.csv"}
    assert lines.index("ALLSEL,ALL") < lines.index("PRSECT") and lines[-1] == "FINISH"
    # Linearisation runs in a rectangular results system; the deck's RSYS is restored after.
    save, rect, close = (lines.index(x) for x in ("*GET,DMXRSYS,ACTIVE,0,RSYS", "RSYS,0",
                                                  "*CFOPEN,linearised_stress,csv"))
    assert save < rect < close < lines.index("PRSECT")
    assert lines.index("PRSECT") < lines.index("RSYS,DMXRSYS") < lines.index("FINISH", save)
    assert not any(line.startswith("RSYS") for line in
                   rx.results_export_block("LC1", 0, "a" * 64).splitlines())
    assert max(map(len, lines)) <= 80


def test_linearised_writer_stress_intensity_option_and_order_with_element_stress():
    block = rx.results_export_block("LC1", 0, "a" * 64,
                                    tables=rx.STATIC_TABLES + ("element_stress", "linearised_stress"),
                                    paths=[(1, 2)], measure="INT")
    lines = block.splitlines()
    assert "('linearised_measure,INT')" in lines
    assert "*GET,DMXB2,SECTION,SUM,OUTSIDE,S,INT" in lines
    # Paths use every element after the selected element stresses have been written.
    assert lines.index("ETABLE,DMXSEQV,S,EQV") < lines.index("ALLSEL,ALL") < lines.index("PRSECT")


@pytest.mark.parametrize("kwargs", [
    dict(tables=LIN),                                   # no paths
    dict(tables=LIN, paths=[]),
    dict(tables=LIN, paths=[(5, 5)]),                   # zero-length path
    dict(tables=LIN, paths=[(0, 5)]),
    dict(tables=LIN, paths=[(True, 5)]),
    dict(tables=LIN, paths=[(1.0, 5)]),
    dict(tables=LIN, paths=[(1, 2, 3)]),
    dict(tables=LIN, paths="12"),
    dict(tables=LIN, paths=[(1, 2)], measure="TOTAL"),
    dict(paths=[(1, 2)]),                               # paths without the table
    dict(measure="INT"),
    dict(tables=rx.STATIC_TABLES + ("linearised_stress", "element_stress"), paths=[(1, 2)]),
])
def test_linearised_writer_refuses_bad_paths_and_options(kwargs):
    with pytest.raises(rx.ResultsExportError):
        rx.results_export_block("LC1", 0, "a" * 64, **kwargs)


def test_appended_linearised_block_round_trips_through_the_parser(tmp_path):
    deck = APDLGenerator().generate_full_script(APDLScriptConfig())
    full = rx.append_results_export(deck, "LC1", 2, tables=LIN, paths=[(10, 20)])
    assert full.endswith(rx.results_export_block("LC1", 2, hashlib.sha256(deck.encode()).hexdigest(),
                                                 tables=LIN, paths=[(10, 20)]))
    # Fake solver output in the block's *VWRITE format (F10.0 id, E24.16 values).
    export(tmp_path, meta=dict(META, linearised_measure="INT"))
    (tmp_path / "linearised_stress.csv").write_text(
        "path,membrane[MPa],membrane_bending[MPa]\n"
        "        1.,  0.1205000000000000E+03,  0.1802500000000000E+03\n"
        "        2.,  0.0000000000000000E+00,  0.6400000000000000E+02\n")   # pure bending
    out = rx.parse_results(tmp_path, tables=("linearised_stress",))
    assert out.tables["linearised_stress"] == ((1.0, 120.5, 180.25), (2.0, 0.0, 64.0))
    assert out.linearised_measure == "INT"


@pytest.mark.parametrize("meta", [META, dict(META, linearised_measure="TOTAL")])
def test_linearised_table_needs_a_known_measure(tmp_path, meta):
    rx.write_export(tmp_path, meta, {"linearised_stress": [(1, 120.5, 180.25)]})
    with pytest.raises(rx.ResultsExportError, match="linearised_measure"):
        rx.parse_results(tmp_path, tables=("linearised_stress",))


@pytest.mark.parametrize("row", [(1, 180.25, 120.5),            # columns swapped
                                 (1, -1.0, 10.0), (1, 0.0, -1.0),
                                 (1, 10.0, f"{rx.SENTINEL:.15E}"), (1, "", 10.0)])
def test_membrane_above_membrane_bending_or_bad_cell_fails(tmp_path, row):
    # f(M) <= max(f(M + B), f(M - B)) for a seminorm f (von Mises or Tresca intensity).
    rx.write_export(tmp_path, dict(META, linearised_measure="EQV"), {"linearised_stress": [row]})
    with pytest.raises(rx.ResultsExportError):
        rx.parse_results(tmp_path, tables=("linearised_stress",))


def test_membrane_equal_to_membrane_bending_passes(tmp_path):
    # Zero bending: membrane-plus-bending equals membrane exactly.
    rx.write_export(tmp_path, dict(META, linearised_measure="EQV"), {"linearised_stress": [(1, 75.0, 75.0)]})
    assert rx.parse_results(tmp_path, tables=("linearised_stress",)).tables["linearised_stress"] == (
        (1.0, 75.0, 75.0),)


def test_linearised_block_snapshot_and_unchanged_defaults():
    lin = rx.results_export_block("LC1", 2, "0" * 64, tables=LIN, paths=[(10, 20)])
    assert hashlib.sha256(lin.encode()).hexdigest()[:16] == "42e4f7f560912951"
    # The default and element-stress blocks keep their digests.
    default = rx.results_export_block("LC1", 2, "0" * 64)
    assert "linearised" not in default and "PRSECT" not in default


PAN = rx.STATIC_TABLES + ("panel_stress",)


def test_panel_midpoint_uses_both_layers_after_layer_one():
    # Hand check for two equal-thickness SHELL181 layers with linear SX (MPa).
    # With KEYOPT(8)=1, SHELL,MID averages the selected bottom and top faces.
    bottom, interface, top = -20.0, -60.0, -100.0
    assert (bottom + interface) / 2 == -40.0

    deck = "/PREP7\nET,1,SHELL181\nKEYOPT,1,8,1\nFINISH\n/POST1\nLAYER,1\n"
    lines = rx.append_results_export(deck, "LC1", 0, tables=PAN, panels=[("P", 0)]).splitlines()
    mid = lines.index("SHELL,MID")
    assert mid < lines.index("ETABLE,DMXPSX,S,X")
    layer = next(line for line in reversed(lines[:mid]) if line.startswith("LAYER,"))
    upper_face = {"LAYER,1": interface, "LAYER,0": top}[layer]
    assert (bottom + upper_face) / 2 == -60.0


def test_panel_writer_sums_volume_weighted_membrane_stress_per_component():
    block = rx.results_export_block("LC1", 0, "a" * 64, tables=PAN,
                                    panels=[("DECK_A", 11), ("bhd.2", 0)])
    lines = block.splitlines()
    assert "('panel_1,DECK_A rsys 11')" in lines and "('panel_2,bhd.2 rsys 0')" in lines
    assert "('panel,volume[mm3],vsx[N.mm],vsy[N.mm],vsxy[N.mm]')" in lines
    # Mid-surface (TOP/BOT average) and the deck's RSYS saved before, restored after.
    save, mid, sabs, open_ = (lines.index(x) for x in (
        "*GET,DMXPRSYS,ACTIVE,0,RSYS", "SHELL,MID", "SABS,0", "*CFOPEN,panel_stress,csv"))
    assert save < lines.index("LAYER,0") < mid < sabs < open_
    for k, (name, kcn) in enumerate([("DECK_A", 11), ("bhd.2", 0)], start=1):
        start = lines.index(f"! panel {k}: component {name}, results system {kcn}")
        # RSYS before ETABLE: component results are rotated when ETABLE fills the table.
        assert lines[start + 1:start + 15] == [
            "ESEL,NONE", f"CMSEL,S,{name}", "*GET,DMXPN,ELEM,0,COUNT",
            "*IF,DMXPN,GT,0,THEN", f"RSYS,{kcn}", "ETABLE,DMXPV,VOLU",
            "ETABLE,DMXPSX,S,X", "ETABLE,DMXPSY,S,Y", "ETABLE,DMXPSXY,S,XY",
            "SMULT,DMXPVX,DMXPSX,DMXPV", "SMULT,DMXPVY,DMXPSY,DMXPV",
            "SMULT,DMXPVXY,DMXPSXY,DMXPV", "SSUM", f"DMXPV0={rx.SENTINEL:.15E}"]
        assert lines[start + 15] == "*GET,DMXPV0,SSUM,0,ITEM,DMXPV"
        assert lines[start + 16:start + 22] == [
            f"DMXPX={rx.SENTINEL:.15E}", "*GET,DMXPX,SSUM,0,ITEM,DMXPVX",
            f"DMXPY={rx.SENTINEL:.15E}", "*GET,DMXPY,SSUM,0,ITEM,DMXPVY",
            f"DMXPXY={rx.SENTINEL:.15E}", "*GET,DMXPXY,SSUM,0,ITEM,DMXPVXY"]
        assert lines[start + 22:start + 26] == [
            f"DMXK={k}", "*VWRITE,DMXK,DMXPV0,DMXPX,DMXPY,DMXPXY",
            "(F10.0,',',E24.16,',',E24.16,',',E24.16,',',E24.16)", "*ENDIF"]
    assert lines[-3:] == ["*CFCLOS", "RSYS,DMXPRSYS", "FINISH"]
    assert not any("/" in line for line in lines if line.startswith(("DMX", "*GET")))  # no APDL division
    assert {w for _, w in parse_deck(block).writes} >= {"results_meta.csv", "panel_stress.csv"}
    assert max(map(len, lines)) <= 80
    # ETABLE and SMULT labels have at most eight characters (PyMAPDL 0.74.1 etable docstring).
    labels = {line.split(",")[1] for line in lines if line.startswith(("ETABLE", "SMULT"))}
    assert labels and max(map(len, labels)) <= 8


def test_panel_writer_sets_algebraic_values_before_every_product_and_sum():
    # A deck that leaves SABS,1 active would make SMULT and SSUM use absolute
    # values (PyMAPDL 0.74.1 sabs, smult and ssum docstrings): a compressed
    # panel would export positive SX/SY and opposite signs would not cancel.
    deck = "/PREP7\nSABS,1\n/SOLU\nSOLVE\n"
    lines = rx.append_results_export(deck, "LC1", 0, tables=PAN,
                                     panels=[("P1", 0), ("P2", 11)]).splitlines()
    sabs = [i for i, line in enumerate(lines) if line.upper().startswith("SABS")]
    assert [lines[i] for i in sabs] == ["SABS,1", "SABS,0"]
    first_op = min(i for i, line in enumerate(lines) if line.startswith(("SMULT", "SSUM")))
    assert sabs[0] < lines.index("SET,LAST") < sabs[1] < first_op
    assert lines.index("SHELL,MID") < sabs[1] < lines.index("CMSEL,S,P1")


def test_panel_writer_runs_last_after_element_stress_and_linearised_stress():
    lines = rx.results_export_block(
        "LC1", 0, "a" * 64, tables=rx.STATIC_TABLES + rx._OPTIONAL, paths=[(1, 2)],
        panels=[("P1", 0)]).splitlines()
    assert (lines.index("ETABLE,DMXSEQV,S,EQV") < lines.index("PRSECT")
            < lines.index("SHELL,MID") < lines.index("CMSEL,S,P1"))
    # SHELL,MID must not reach the element_stress table, which keeps the deck's layer.
    assert lines.index("*CFCLOS", lines.index("ETABLE,DMXSEQV,S,EQV")) < lines.index("SHELL,MID")


@pytest.mark.parametrize("kwargs", [
    dict(tables=PAN),                                    # no panels
    dict(tables=PAN, panels=[]),
    dict(tables=PAN, panels=[("1DECK", 0)]),             # must begin with a letter
    dict(tables=PAN, panels=[("ALL", 0)]),               # reserved component names
    dict(tables=PAN, panels=[("dmxesel", 0)]),
    dict(tables=PAN, panels=[("A" * 33, 0)]),
    dict(tables=PAN, panels=[("DECK A", 0)]),
    dict(tables=PAN, panels=[("DECK", 1)]),              # global cylindrical, not Cartesian
    dict(tables=PAN, panels=[("DECK", 10)]),
    dict(tables=PAN, panels=[("DECK", True)]),
    dict(tables=PAN, panels=[("DECK", 11.0)]),
    dict(tables=PAN, panels=[("DECK", 0), ("deck", 11)]),  # duplicate component
    dict(tables=PAN, panels=[("DECK",)]),
    dict(panels=[("DECK", 0)]),                          # panels without the table
    dict(tables=PAN + ("element_stress",), panels=[("DECK", 0)]),   # out of order
    dict(tables=PAN + ("panel_stress",), panels=[("DECK", 0)]),
])
def test_panel_writer_refuses_bad_panels_and_options(kwargs):
    with pytest.raises(rx.ResultsExportError):
        rx.results_export_block("LC1", 0, "a" * 64, **kwargs)


def test_appended_panel_block_round_trips_and_gives_volume_weighted_means(tmp_path):
    deck = APDLGenerator().generate_full_script(APDLScriptConfig())
    full = rx.append_results_export(deck, "LC1", 2, tables=PAN, panels=[("DECK_A", 11)])
    assert full.endswith(rx.results_export_block("LC1", 2, hashlib.sha256(deck.encode()).hexdigest(),
                                                 tables=PAN, panels=[("DECK_A", 11)]))
    # Two 500 x 500 x 10 mm shells (2.5e6 mm3 each) at SX 100 and 140 MPa, SY -20 and -60 MPa,
    # SXY 30 and 10 MPa: hand means 120, -40 and 20 MPa. Fake output in the *VWRITE format.
    export(tmp_path, meta=dict(META, panel_1="DECK_A rsys 11"))
    (tmp_path / "panel_stress.csv").write_text(
        "panel,volume[mm3],vsx[N.mm],vsy[N.mm],vsxy[N.mm]\n"
        "        1.,  0.5000000000000000E+07,  0.6000000000000000E+09,"
        " -0.2000000000000000E+09,  0.1000000000000000E+09\n")
    out = rx.parse_results(tmp_path, tables=("panel_stress",))
    assert out.panels == ((1, "DECK_A", 11),)
    (mean,) = rx.panel_mean_stress(out)
    assert mean == {"panel": 1, "component": "DECK_A", "rsys": 11, "volume_mm3": 5.0e6,
                    "sx_mpa": 120.0, "sy_mpa": -40.0, "sxy_mpa": 20.0}


@pytest.mark.parametrize("rows", [
    ((1, 2e6, 2.4e8, 0, 0), (1, 2e6, 2e7, 0, 0)),
    ((1, rx.SENTINEL, 2.4e8, 0, 0),),
    ((1, 2e6, 0, -rx.SENTINEL, 0),),
    ((1.5, 2e6, 2.4e8, 0, 0),),
    ((),),
    ((1, 2e6, 0, 0),),
])
def test_direct_panel_rows_are_checked_before_averaging(rows):
    out = rx.ResultsExport("LC1", 0, "a" * 64, rx.UNITS,
                           {"panel_stress": rows}, panels=((1, "P", 0),))
    with pytest.raises(rx.ResultsExportError, match="panel_stress"):
        rx.panel_mean_stress(out)


def test_panel_means_from_unequal_element_volumes():
    # Thickness 10 mm and 20 mm, equal area 1e4 mm2, SX 90 and 120 MPa:
    # (90 x 1e5 + 120 x 2e5) / 3e5 = 110 MPa (the plain average would be 105 MPa).
    out = rx.ResultsExport("LC1", 0, "a" * 64, rx.UNITS,
                           {"panel_stress": ((1.0, 3.0e5, 3.3e7, 0.0, -6.0e6),)},
                           panels=((1, "P", 0),))
    (mean,) = rx.panel_mean_stress(out)
    assert (mean["sx_mpa"], mean["sy_mpa"], mean["sxy_mpa"]) == pytest.approx((110.0, 0.0, -20.0))


@pytest.mark.parametrize("row", [(1, 0.0, 0.0, 0.0, 0.0),           # empty component
                                 (1, -5.0e6, 1.0, 1.0, 1.0),
                                 (1, f"{rx.SENTINEL:.15E}", 1.0, 1.0, 1.0),   # unretrieved sum
                                 (1, 5.0e6, f"{rx.SENTINEL:.15E}", 1.0, 1.0),
                                 (1, 5.0e6, "nan", 1.0, 1.0), (1, 5.0e6, "", 1.0, 1.0)])
def test_panel_row_with_no_volume_or_bad_cell_fails(tmp_path, row):
    rx.write_export(tmp_path, dict(META, panel_1="P rsys 0"), {"panel_stress": [row]})
    with pytest.raises(rx.ResultsExportError):
        rx.parse_results(tmp_path, tables=("panel_stress",))


@pytest.mark.parametrize("meta", [META,                                     # no panel metadata
                                  dict(META, panel_1="P rsys 0", panel_2="Q rsys 0"),
                                  dict(META, panel_1="P rsys 5"),           # not 0 or > 10
                                  dict(META, panel_1="P"),
                                  dict(META, panel_one="P rsys 0")])
def test_panel_rows_must_match_panel_metadata(tmp_path, meta):
    rx.write_export(tmp_path, meta, {"panel_stress": [(1, 5.0e6, 1.0, 1.0, 1.0)]})
    with pytest.raises(rx.ResultsExportError, match="panel"):
        rx.parse_results(tmp_path, tables=("panel_stress",))


def test_panel_mean_stress_refuses_a_missing_table():
    out = rx.ResultsExport("LC1", 0, "a" * 64, rx.UNITS, {"reactions": ((1.0, 0.0, 0.0, 0.0),)})
    with pytest.raises(rx.ResultsExportError, match="panel_stress"):
        rx.panel_mean_stress(out)


def test_panel_block_snapshot_and_unchanged_earlier_blocks():
    pan = rx.results_export_block("LC1", 2, "0" * 64, tables=PAN, panels=[("DECK_A", 11)])
    assert hashlib.sha256(pan.encode()).hexdigest()[:16] == "bc86a2322601ce98"  # layer and selection guards
    default = rx.results_export_block("LC1", 2, "0" * 64)
    assert "panel" not in default and "SHELL" not in default
