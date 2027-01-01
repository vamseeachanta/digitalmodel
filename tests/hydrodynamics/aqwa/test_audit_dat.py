"""DAT regression cases: AQWA Reference Manual 2025 R1 sections 5 and 10."""
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.aqwa.aqwa_dat_files import AqwaDATFiles
from digitalmodel.hydrodynamics.aqwa.viscous_damping_determination import ViscousDampingDetermination

ROOT = Path(__file__).resolve().parents[3]


def test_deck6_template():
    path = ROOT / "src/digitalmodel/base_configs/modules/aqwa/template_decks/D05266mm_06.deck"
    grid = AqwaDATFiles()._parse_deck6(path.read_text().splitlines())
    assert len(grid.frequencies) == 50
    assert grid.frequencies[0] == pytest.approx(0.1000, rel=0.0001)
    assert grid.periods[0] == pytest.approx(62.83, rel=0.0001)
    assert len(grid.directions_deg) == 9
    assert grid.directions_deg == list(range(-180, 181, 45))


@pytest.mark.parametrize("card,value", [("HRTZ", 0.5 / (2*np.pi)), ("FREQ", 0.5), ("PERD", 4*np.pi)])
def test_deck6_units(card, value):
    grid = AqwaDATFiles()._parse_deck6([f"      {card}    1    1{value:10.6f}"])
    assert grid.frequencies[0] == pytest.approx(0.5, rel=1e-5)


def test_unknown_deck6_card():
    with pytest.raises(ValueError, match="card"):
        AqwaDATFiles()._parse_deck6(["      JUNK    1    1       1.0"])


def test_absent_deck4_is_absent():
    assert AqwaDATFiles()._parse_deck4([]) == {}


def test_writer_cog_roundtrip_and_validators(tmp_path):
    parser = AqwaDATFiles()
    line = parser.get_dc_01_body({}, {"data": {"raw": [
        {"structure": 1, "node": 98000, "X": 1.25, "Y": -2., "Z": 3.}
    ]}})[0]
    parsed = parser._parse_deck1([line])
    assert parsed.cog_element == 98000
    assert parsed.cog_coordinates == (1.25, -2., 3.)
    dat = tmp_path / "input.dat"
    dat.write_text("DECK 0\nOPTIONS LDRG\nDECK 1\n" + line)
    parser.validate_ldrg_option(str(dat))
    parser.validate_cog_element(str(dat))
    with pytest.raises(ValueError, match="CoG"):
        parser.validate_cog_element(str(dat), expected_element=97000)
    dat.write_text("DECK 1\n" + line)
    with pytest.raises(ValueError, match="LDRG"):
        parser.validate_ldrg_option(str(dat))


def test_roll_and_pitch_arms_include_vertical_offset():
    from digitalmodel.hydrodynamics.aqwa.aqwa_dat_files import DATDeckOneMetadata
    from types import SimpleNamespace
    inspection = SimpleNamespace(deck_one=DATDeckOneMetadata(98000, (0, 0, 0), []))
    result = ViscousDampingDetermination()._build_drag_properties(
        [{"centroid": (3, 4, 12), "cd_normal": 1., "area": 10}], inspection)
    assert result["roll"][0]["lever_arm"] == pytest.approx(np.sqrt(160))
    assert result["pitch"][0]["lever_arm"] == pytest.approx(np.sqrt(153))


def test_deck6_keeps_structure_grids_separate():
    parser = AqwaDATFiles()
    lines = ["FDR1", "      FREQ    1    2       0.2       0.4",
             "      DIRN    1    1     -90.0", "END", "FDR2",
             "      FREQ    1    1       0.7", "      DIRN    1    1      45.0", "END"]
    assert parser._parse_deck6(lines).frequencies == [0.2, 0.4]
    assert parser._parse_deck6(lines, structure=2).frequencies == [0.7]
    assert parser._parse_deck6(lines, structure=2).directions_deg == [45.0]
    with pytest.raises(ValueError, match="structure"):
        parser._parse_deck6(lines, structure=3)


def test_committed_deck6_examples_and_validators():
    import re
    import subprocess

    parser = AqwaDATFiles()
    paths = subprocess.check_output(["git", "ls-files"], cwd=ROOT, text=True).splitlines()
    count = 0
    accepted = {"LDRG": 0, "CoG": 0}
    for relative in paths:
        path = ROOT / relative
        if path.suffix.lower() != ".dat" or "aqwa" not in relative:
            continue
        if not re.search(r"DECK\s+6\b", path.read_text(errors="replace"), re.I):
            continue
        count += 1
        decks = parser._read_decks_from_file(str(path))
        grid = parser._parse_deck6(decks[6])
        assert all(value > 0 for value in grid.frequencies)
        # These validators must not fail on unrelated deck-6 syntax.
        for label, validate in (("LDRG", parser.validate_ldrg_option),
                                ("CoG", parser.validate_cog_element)):
            try:
                validate(str(path))
            except ValueError as exc:
                # Both validators inspect deck 1 before checking their criterion.
                assert "LDRG" in str(exc) or "CoG" in str(exc)
            else:
                accepted[label] += 1
    # 22 committed example decks carry a deck 6; project-specific decks
    # were moved to the private data repository.
    assert count == 22
    assert accepted == {"LDRG": 0, "CoG": 21}


def test_adjacent_node_mass_fields():
    parser = AqwaDATFiles()
    raw = [{"structure": 1, "node": 98000, "mass": 38940000}]
    assert parser._parse_deck3(parser.get_dc_03_body({}, {"data": {"raw": raw}})) == 38940000


@pytest.mark.parametrize("card", ["FREQ", "PERD", "HRTZ"])
def test_ten_second_roundtrip(card):
    parser = AqwaDATFiles()
    data = {"raw": {"period": [10]}, "element_type": card}
    lines = parser.get_dc_06_body({}, {"data": data})
    assert parser._parse_deck6(lines).periods == pytest.approx([10], rel=1e-6)


@pytest.mark.parametrize("period", [0, -10, True, np.nan])
def test_invalid_writer_period(period):
    data = {"raw": {"period": [period]}, "element_type": "HRTZ"}
    with pytest.raises(ValueError, match="period"):
        AqwaDATFiles().get_dc_06_body({}, {"data": data})


def test_deck7_matrix_types(tmp_path):
    path = tmp_path / "matrices.dat"

    def matrix(card, scale):
        return "".join(f"      {card}{i:10d}" + "".join(
            f"{i * scale if j == i else 0:10.1f}" for j in range(1, 7)
        ) + "\n" for i in range(1, 7))

    stiffness = "DECK 7\n" + matrix("LSTF", 10000)
    path.write_text(stiffness)
    parser = AqwaDATFiles()
    result = parser.inspect_dat_file(path)
    assert result.drag_matrix is None
    # LSTF is read as a matrix; it never supplies the AQ-03 restoring totals.
    assert result.restoring == {}
    assert parser._parse_deck7(stiffness.splitlines()[1:], "LSTF").matrix[3, 3] == 40000
    path.write_text(stiffness + matrix("FIDP", 100) + matrix("FIAM", 1000))
    result = parser.inspect_dat_file(path)
    assert result.drag_matrix.matrix[2, 2] == 300
    assert result.added_mass_matrix.matrix[2, 2] == 3000


@pytest.mark.parametrize("card", ["FIDP", "FIAM", "LSTF"])
def test_deck7_row_outside_columns_16_20(card):
    # AQWA 2025 R1, 11.3.1 and 11.6.1: row number I5 in columns 16-20.
    record = f"      {card}    3     " + "".join(f"{x:10.1f}" for x in [0, 0, 300, 0, 0, 0])
    with pytest.raises(ValueError, match="columns 16-20"):
        AqwaDATFiles()._parse_deck7([record], card)


def test_deck7_writer_layout_reads_back():
    data = {"raw": {"added_damping": {"rxx": 4e6, "ryy": 5e6}}, "element_type": "FIDP"}
    lines = AqwaDATFiles().get_dc_07_body({}, {"data": data})
    assert all(line[10:15].isspace() and line[15:20].strip().isdigit() for line in lines)
    matrix = AqwaDATFiles()._parse_deck7(lines).matrix
    assert (matrix[3, 3], matrix[4, 4]) == (4e6, 5e6)


def test_inactive_ldrg(tmp_path):
    path = tmp_path / "options.dat"
    path.write_text("DECK 0\n* OPTIONS LDRG END\nOPTIONS END\n")
    with pytest.raises(ValueError, match="LDRG"):
        AqwaDATFiles().validate_ldrg_option(path)


@pytest.mark.parametrize("lines", [
    ["      FREQ    1    2       0.2                 0.8"],
    ["      FREQ    1    7" + "".join(f"{n:10d}" for n in range(1, 8))],
    ["      FREQ    0  101       0.2       1.2"],
    ["      DIRN    0   43      -180       180"],
    ["      DIRN    1    2       -90         0", "      DIRN    3    4         0        90"],
])
def test_invalid_deck6_layout_or_grid(lines):
    # AQWA Reference Manual 2025 R1, 10.3 and 10.4.
    with pytest.raises(ValueError):
        AqwaDATFiles()._parse_deck6(lines)


@pytest.mark.parametrize("header", ["WFS2", "07 WFS2", "WF10"])
def test_deck7_foreign_matrix_is_not_structure_one(header):
    lines = [header, "FIDP 1 10 0 0 0 0 0"]
    assert AqwaDATFiles()._parse_deck7(lines) is None


@pytest.mark.parametrize("header,field", [
    ("WFS0", "1"), ("WFS?", "1"), ("WFS1\nWFS1", "1"), ("WFS1", "NaN"),
])
def test_deck7_invalid_matrix(header, field):
    lines = [*header.splitlines(), f"FIDP 1 {field} 0 0 0 0 0"]
    with pytest.raises(ValueError):
        AqwaDATFiles()._parse_deck7(lines)


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1 + 0j, "1", "invalid", 1.5, 0,
])
def test_deck7_invalid_structure(tmp_path, bad):
    path = tmp_path / "structure.dat"
    path.write_text("DECK 7\nWFS1\nFIDP 1 10 0 0 0 0 0\n")
    with pytest.raises((ValueError, TypeError), match="Deck 7 structure"):
        AqwaDATFiles().inspect_dat_file(path, deck7_structure=bad)


def test_deck7_missing_coefficient_column():
    rows = ["FIDP " + str(i) + " 1 2 NaN 4 5 6" for i in range(1, 7)]
    with pytest.raises(ValueError, match="finite"):
        AqwaDATFiles()._parse_deck7(rows)


@pytest.mark.parametrize("identifier", ["AB", "01", " A"])
def test_deck7_user_identifier_and_final_row(identifier):
    # AQWA 2025 R1, sections 11.2 and 11.3.1. The A2 field does not select the body.
    last = " END  LSTF         6" + "".join(f"{x:10.1f}" for x in (0, 0, 0, 0, 0, 42))
    lines = [f"    {identifier}    WF10", last]
    parse = AqwaDATFiles()._parse_deck7
    assert parse(lines, "LSTF", 1) is None
    assert parse(lines, "LSTF", np.int32(10)).matrix[5, 5] == 42


@pytest.mark.parametrize("card", ["FIDP", "LSTF"])
def test_deck7_end_on_data_requires_next_header(card):
    last = f" END  {card}         6" + "       0.0" * 6
    with pytest.raises(ValueError, match="Missing Deck 7 structure"):
        AqwaDATFiles()._parse_deck7(["WFS1", last, "LSTF 3 0 0 500 0 0 0"], "LSTF")


@pytest.mark.parametrize("record", [
    "    AB    WFS?", "    01    WFS2   * body", "bad record",
    " END  LSTF         3" + "       1.0" * 5,
])
def test_deck7_malformed_record_refused(record):
    with pytest.raises(ValueError):
        AqwaDATFiles()._parse_deck7(["WFS1", record], "LSTF")


@pytest.mark.parametrize("missing", ["", "NaN", "bad"])
def test_astf_missing_column(missing):
    rows = [f"      ASTF{i:10d}" + "       0.0" * 3 + f"{missing:>10}" + "       0.0" * 2
            for i in range(1, 7)]
    with pytest.raises(ValueError):
        AqwaDATFiles()._parse_deck7(["WFS1", *rows], "ASTF", np.int32(1))


def test_deck6_database_copy_outside_fdr_is_refused():
    lines = ["FDR1", "      FREQ    1    1       0.3", "END", "FDR2", "END", "      CPDB"]
    with pytest.raises(ValueError, match="FDR"):
        AqwaDATFiles()._parse_deck6(lines, structure=2)


def _fidp(row, value, prefix="      "):
    return f"{prefix}FIDP{row:10d}" + "".join(
        f"{value if col == row else 0:10.3E}" for col in range(1, 7))


@pytest.mark.parametrize("mark", ["*", "!", "/"])
@pytest.mark.parametrize("column", [1, 3, 5])
def test_deck7_indented_comment_is_not_data(mark, column):
    # Aqwa 2025 R1 §3.1.4: the first nonblank character marks a comment.
    comment = _fidp(4, -1e8, prefix=f"{mark:>{column}}".ljust(6))
    lines = ["    AB    WFS1", _fidp(4, 1e8), comment, "END"]
    assert AqwaDATFiles()._parse_deck7(lines).matrix[3, 3] == 1e8


@pytest.mark.parametrize("terminator", [
    "          NONE", "    07    NONE", "07 NONE", "          FINI", "    07    FINI",
])
def test_deck7_omission_and_series_end(terminator):
    # Aqwa 2025 R1 §§3.1.1–3.1.2 and 3.4.3: NONE and FINI carry no matrix data.
    lines = ["          WFS1", " END" + _fidp(3, 300)[4:], terminator]
    assert AqwaDATFiles()._parse_deck7(lines).matrix[2, 2] == 300
    assert AqwaDATFiles()._parse_deck7([terminator]) is None
    with pytest.raises(ValueError, match="Missing Deck 7 structure"):
        AqwaDATFiles()._parse_deck7([terminator, _fidp(3, 300)])


def test_repository_deck7_none_with_identifier(tmp_path):
    source = ROOT / "docs/domains/aqwa/examples/102_restart/11_wind/LIBR_NE.dat"
    text = source.read_text(encoding="utf-8", errors="ignore")
    head, tail = text.split("DECK  7", 1)
    assert tail.splitlines()[2].rstrip() == "          NONE"
    path = tmp_path / "LIBR_NE.dat"
    path.write_text(head + "DECK  7" + tail.replace("          NONE", "    07    NONE", 1))
    assert AqwaDATFiles().inspect_dat_file(path).drag_matrix is None
