"""Restoring precedence through actual DAT parsing and G0 validation."""
import numpy as np
import pytest

from digitalmodel.hydrodynamics.aqwa.aqwa_dat_files import AqwaDATFiles
from digitalmodel.marine_ops.marine_analysis.aqwa_enhanced_parser import (
    AQWAEnhancedParser,
    AQWAFileError,
)
from tests.hydrodynamics.aqwa.test_audit_workflow import SyntheticLIS, case


class PrecedenceLIS(SyntheticLIS):
    def __init__(self, restoring, structure=np.int32(2)):
        self.restoring = restoring
        self.structure = structure

    def parse_lis_file(self, path):
        result = super().parse_lis_file(path)
        result["frequencies"] = np.array([1e-6, 0.5, 10.])
        result["structure"] = self.structure
        return result

    def matrix(self, value):
        result = super().matrix(value)
        result["frequencies"] = np.array([1e-6, 0.5, 10.])
        return result

    def extract_restoring_coefficients(self, path):
        return {"diagonal": self.restoring}


def row(i, value, card="LSTF"):
    return f"    AB{card}     {i:5}" + "".join(
        f"{value if i == j else 0:>10}" for j in range(1, 7))


BASE = "\n".join(row(i, i * 100) for i in range(1, 7))
ELEMENTS = "    02    ELM1\n      ITNK\n END\n          ELM2 hull\n END\n          FINI\n"
WAVES = "          WFS1\n      GMXX\n END\n    07    WFS2\n"
TOTAL = {"C33": 300., "C44": 380., "C55": 500.}


def run_case(tmp_path, lis_diagonal):
    module, dataset, config = case(tmp_path)
    module.lis_parser = PrecedenceLIS(lis_diagonal)
    dat = dataset["manifest"][0]["dat"]
    with dat.open("a") as stream:
        stream.write("\n" + ELEMENTS + WAVES + BASE + "\n")
        stream.write("  * DECK 2\n  !   GMYY\n    / " + row(4, -100, "ASTF")[6:])
        stream.write("\n END" + row(4, "-2D1", "ASTF")[4:])
    return module._process_case(dataset, config)["records"][0]


def test_restoring_prioritizes_lis_values(tmp_path):
    lis = {"C33": 1111., "C44": 2222., "C55": 3333.}
    record = run_case(tmp_path, lis)
    assert record["inspection"].restoring == TOTAL
    assert record["restoring"] == pytest.approx(lis)


def test_restoring_falls_back_to_dat_when_lis_missing(tmp_path):
    record = run_case(tmp_path, {})
    assert record["restoring"] == pytest.approx(TOTAL)


def test_descriptive_deck_heading_preserves_aq03_mass(tmp_path):
    module, dataset, config = case(tmp_path)
    module.lis_parser = PrecedenceLIS({"C33": 2e8, "C44": 2e8, "C55": 2e8})
    mass = module.dat_parser.get_dc_03_body({}, {"data": {"raw": [
        {"structure": 2, "node": 98000, "mass": 1_000_000}
    ]}})
    dat = dataset["manifest"][0]["dat"]
    dat.write_text(
        dat.read_text() + "\n* DECK 3 - MATERIAL PROPERTIES\n"
        + "\n".join(mass) + "\n" + ELEMENTS + WAVES
        + "* DECK 3 - just a comment inside WFS\n" + BASE + "\n END"
    )

    record = module._process_case(dataset, config)["records"][0]
    evidence = record["qa_gates"]["AQ-03"]["evidence"]
    assert evidence["natural_frequency_rad_s"]["heave"] == pytest.approx(
        np.sqrt(2e8 / (1e6 + 2e8))
    )
    assert evidence["inertia"]["I33"] == 1e6
    assert record["inspection"].restoring == {**TOTAL, "C44": 400.}


@pytest.mark.parametrize("card", ["ASTF", "LSTF", "GMXX", "GMYY", "ITNK"])
def test_shifted_modifier_requires_supplied_totals(tmp_path, card):
    module, dataset, config = case(tmp_path)
    module.lis_parser = PrecedenceLIS({})
    dat = dataset["manifest"][0]["dat"]
    # Move the keyword one column right without moving any numeric fields.
    shifted = row(4, -100_000_000, card).replace(f"AB{card} ", f"AB {card}")
    header = "ELM2 hull" if card == "ITNK" else "WFS2"
    records = (ELEMENTS + WAVES).replace(header, header + "\n" + shifted)
    rows = "\n".join(row(i, i * 100_000_000) for i in range(1, 7))
    dat.write_text(dat.read_text() + "\n" + records + rows + "\n END")

    config["hydrostatics"]["restoring"] = {"C33": 3e8, "C44": 3e8, "C55": 5e8}
    record = module._process_case(dataset, config)["records"][0]
    evidence = record["qa_gates"]["AQ-03"]["evidence"]
    assert evidence["natural_frequency_rad_s"]["roll"] == pytest.approx(
        np.sqrt(3e8 / (1e9 + 2e8))
    )
    assert record["inspection"].restoring == {}
    config["hydrostatics"].pop("restoring")
    with pytest.raises(ValueError, match="Missing required hydrostatic coefficient C33"):
        module._process_case(dataset, config)


def test_unassigned_shifted_modifier_blocks_dat_totals(tmp_path):
    dat = tmp_path / "input.dat"
    dat.write_text(ELEMENTS + WAVES + BASE + "\n END\n       GMYY")
    assert AqwaDATFiles().inspect_dat_file(dat, deck7_structure=2).restoring == {}


def test_real_lis_fallback_only_when_restoring_section_absent(tmp_path):
    module, dataset, config = case(tmp_path)
    module.lis_parser = AQWAEnhancedParser()
    inputs = dataset["manifest"][0]
    dat, lis = inputs["dat"], inputs["lis"]
    grid = [0.2, 0.5, 1.2]
    listing = [
        "H Y D R O D Y N A M I C   P A R A M E T E R S   F O R   S T R U C T U R E   2",
        "R.A.O.S-VARIATION WITH WAVE DIRECTION", "(SECS) (RAD/S) (DEGREES) (RAD/M)",
        *[f"{2*np.pi/w} {w} 0" + " 1 0" * 6 for w in grid], "END OF RAOS",
    ]
    for name, value in [("DAMPING", 1e7), ("ADDED-MASS", 2e8)]:
        listing.append(f"{name}-VARIATION WITH WAVE PERIOD/FREQUENCY")
        values = " ".join(map(str, (np.eye(6) * value).ravel()))
        listing.extend(f"{i} {w} {values}" for i, w in enumerate(grid, 1))
        listing.append("END OF TABLE")
    matrix = [" ".join(map(str, r)) for r in np.eye(6) * 2e8]
    listing.extend(["ADDED MASS AT INFINITE FREQUENCY", *matrix, "END OF TABLE"])
    lis.write_text("\n".join(listing))
    config["hydrostatics"]["restoring"] = {"C33": 3e8, "C44": 3e8, "C55": 5e8}
    rows = "\n".join(row(i, i * 100_000_000) for i in range(1, 7))
    base = dat.read_text() + "\n" + ELEMENTS + WAVES + rows + "\n"
    adjustment = row(4, -20_000_000, "ASTF")
    dat.write_text(base + adjustment + "\n END")
    record = module._process_case(dataset, config)["records"][0]
    assert record["restoring"]["C44"] == 4e8 - 2e7

    dat.write_text(base + adjustment.replace("ABASTF ", "AB ASTF") + "\n END")
    record = module._process_case(dataset, config)["records"][0]
    roll = record["critical"]["frequency_dependent"]["roll"]
    assert roll["natural_frequency_rad_s"] == pytest.approx(0.5)
    listing.append("HYDROSTATIC RESTORING COEFFICIENTS")
    for count in (0, 5):
        lis.write_text("\n".join(listing + matrix[:count]))
        with pytest.raises(AQWAFileError, match="six complete finite matrix rows"):
            module._process_case(dataset, config)


@pytest.mark.parametrize("card", ["FIAM", "AIAM", "WAMS", "AAMS", "SSTF", "JUNK"])
def test_non_damping_rows_do_not_supply_drag(tmp_path, card):
    dat = tmp_path / "input.dat"
    dat.write_text("          WFS1\n" + row(3, 250000, card) + "\n END\n          FINI")
    assert AqwaDATFiles().inspect_dat_file(dat).drag_matrix is None


def test_drag_uses_selected_frequency_independent_damping_rows(tmp_path):
    dat = tmp_path / "input.dat"
    dat.write_text("\n".join([
        "WFS1", row(4, 999, "FIDP"), " END", "WFS2",
        row(3, 40, "FIDP"), row(3, 250000, "FIAM"), " END" + row(3, 2, "AIDP")[4:],
    ]))
    drag = AqwaDATFiles().inspect_dat_file(dat, deck7_structure=np.int32(2)).drag_matrix
    assert drag.matrix[2, 2] == 42
    assert np.count_nonzero(drag.matrix) == 1


@pytest.mark.parametrize("value", ["NaN", "1D999", "1j", "1_0", ""])
def test_invalid_damping_fields_do_not_supply_drag(tmp_path, value):
    dat = tmp_path / "input.dat"
    dat.write_text("\n".join(["WFS1", row(2, 20, "FIDP"), row(3, value, "FIDP"), " END"]))
    assert AqwaDATFiles().inspect_dat_file(dat).drag_matrix is None


@pytest.mark.parametrize("change", [
    ("ELM2 hull", "ELM2 hull\n  / DECK 7\n    02ITNK\n      FINI"),
    ("ELM2 hull", "ELM3"), (" END\n07    FINI", " END07GMYY        10"),
    ("WFS2", "WFS2\n      GMXX"), ("WFS2", "WFS3"),
    (row(5, 500), ""), ("       300", "       NaN"), ("       100", "       1j "),
    ("       600", "       BAD"), (row(4, 400), row(4, 400) + "\n" + row(4, 400)),
    ("WFS2", "WFS2\n07    FINI"), ("       200", "     1D999"),
    (" END\n07    FINI", ""), (" END\n07    FINI", " END\n      GMYY"),
])
def test_uncertain_dat_requires_totals(tmp_path, change):
    module, dataset, config = case(tmp_path)
    module.lis_parser = PrecedenceLIS({})
    dat = dataset["manifest"][0]["dat"]
    prefix = dat.read_text() + "\nDECK 5\n" + "1 " * 36 + "\n"
    records = ELEMENTS + WAVES + BASE + "\n END\n07    FINI"
    assert change[0] in records
    dat.write_text(prefix + records.replace(*change))
    with pytest.raises(ValueError, match="Missing required hydrostatic coefficient C33"):
        module._process_case(dataset, config)
    config["hydrostatics"]["restoring"] = TOTAL
    assert module._process_case(dataset, config)["records"][0]["restoring"] == TOTAL


def test_blank_column_and_invalid_structure(tmp_path):
    path = tmp_path / "input.dat"
    path.write_text("DECK 5\n" + "1 " * 36 + "\n" + ELEMENTS + WAVES + "\n".join(
        line[:30] + " " * 10 + line[40:] for line in BASE.splitlines()) + "\n END")
    parser = AqwaDATFiles()
    assert parser.inspect_dat_file(path).restoring == {}
    assert parser.inspect_dat_file(path, deck7_structure=2).restoring == {}
    for invalid in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1),
                    np.datetime64("NaT"), 1j, "2", 0, 100, np.int32(100), 1.5):
        with pytest.raises((TypeError, ValueError)):
            parser.inspect_dat_file(path, deck7_structure=invalid)
        with pytest.raises((TypeError, ValueError, OSError)):
            parser.inspect_dat_file(invalid)


def heave(record):
    return record["qa_gates"]["AQ-03"]["evidence"]["natural_frequency_rad_s"]["heave"]


def masses(*pairs):
    raw = [{"structure": s, "node": 98000, "mass": m} for s, m in pairs]
    return AqwaDATFiles().get_dc_03_body({}, {"data": {"raw": raw}})


@pytest.mark.parametrize("pairs, expected", [
    # Structure 2 owns 1,000,000 kg: sqrt(2e8 / (1e6 + 2e8)) = 0.997509 rad/s.
    (((1, 9_000_000), (2, 1_000_000)), np.sqrt(200 / 201)),
    (((2, 1_000_000), (1, 9_000_000)), np.sqrt(200 / 201)),
    # Structure 2 has no STRC mass: configured I33 of 1e9 gives sqrt(200/1200).
    (((1, 9_000_000), (3, 1_000_000)), np.sqrt(200 / 1200)),
])
def test_deck3_mass_follows_selected_strc(tmp_path, pairs, expected):
    module, dataset, config = case(tmp_path)
    module.lis_parser = PrecedenceLIS({"C33": 2e8, "C44": 2e8, "C55": 2e8})
    dat = dataset["manifest"][0]["dat"]
    text = "".join(f"\n* DECK 3 - MATERIAL\n          MATE\n" + "\n".join(masses(p)) + "\n END"
                   for p in pairs)
    dat.write_text(dat.read_text() + text + "\n")
    assert heave(module._process_case(dataset, config)["records"][0]) == pytest.approx(expected)


def test_deck3_mass_before_first_strc_is_ambiguous():
    lines = ["          MATE", "   1     98000  500000.0", *masses((2, 1_000_000)), " END"]
    assert AqwaDATFiles()._parse_deck3(lines, np.int32(2)) == 0.0
    assert AqwaDATFiles()._parse_deck3(lines[2:], np.int32(2)) == 1e6
    for invalid in (True, np.nan, None, np.timedelta64(2), 2.0j, "2", 0, 100):
        with pytest.raises((TypeError, ValueError)):
            AqwaDATFiles()._parse_deck3(lines[2:], invalid)


def test_unterminated_element_block_does_not_absorb_deck3(tmp_path):
    module, dataset, config = case(tmp_path)
    module.lis_parser = PrecedenceLIS({"C33": 2e8, "C44": 2e8, "C55": 2e8})
    dat = dataset["manifest"][0]["dat"]
    elements = ELEMENTS.replace("ELM2 hull\n END\n", "ELM2 hull\n" + BASE + "\n")
    assert "ELM2 hull\n END" not in elements
    deck3 = "* DECK 3 - MATERIAL\n          MATE\n" + "\n".join(masses((2, 1_000_000))) + "\n END\n"
    dat.write_text(dat.read_text() + "\n" + elements + deck3 + "          WFS2\n" + BASE + "\n END\n")
    record = module._process_case(dataset, config)["records"][0]
    # DAT mass 1e6 kg, not configured I33 1e9 kg: sqrt(200/201) = 0.997509 rad/s.
    assert heave(record) == pytest.approx(np.sqrt(200 / 201))
    assert record["inspection"].restoring == {}
    module.lis_parser = PrecedenceLIS({})
    with pytest.raises(ValueError, match="Missing required hydrostatic coefficient C33"):
        module._process_case(dataset, config)


def test_unterminated_selected_wave_block_gives_no_drag(tmp_path):
    dat = tmp_path / "input.dat"
    dat.write_text("\n".join(["WFS1", row(3, 40, "FIDP"), "          FINI", row(4, 5, "FIDP")]))
    assert AqwaDATFiles().inspect_dat_file(dat).drag_matrix is None


@pytest.mark.parametrize("line", [
    " END" + row(3, 20, "AIDP")[4:].replace("ABAIDP ", "AB AIDP"),
    row(3, 20, "AIDP").replace("ABAIDP ", "AB AIDP"),
    row(3, 20, "FIDP").replace("ABFIDP ", "AFIDP  "),
])
def test_displaced_damping_row_gives_no_drag(tmp_path, line):
    dat = tmp_path / "input.dat"
    dat.write_text("\n".join(["WFS1", row(3, 40, "FIDP"), line, " END"]))
    assert AqwaDATFiles().inspect_dat_file(dat).drag_matrix is None
    dat.write_text("\n".join(["WFS1", row(3, 40, "FIDP"), " END" + row(3, 20, "AIDP")[4:]]))
    assert AqwaDATFiles().inspect_dat_file(dat).drag_matrix.matrix[2, 2] == 60


@pytest.mark.parametrize("structure", [51, np.int32(99), 99])
def test_lis_structures_above_50_keep_working(tmp_path, structure):
    module, dataset, config = case(tmp_path)
    module.lis_parser = PrecedenceLIS({"C33": 2e8, "C44": 2e8, "C55": 2e8}, structure)
    dat = dataset["manifest"][0]["dat"]
    n = int(structure)
    dat.write_text(dat.read_text() + f"\n          ELM{n}\n END\n          WFS{n}\n" + BASE + "\n END\n")
    record = module._process_case(dataset, config)["records"][0]
    # Configured I33 1e9 kg: sqrt(2e8 / (1e9 + 2e8)) = 0.408248 rad/s.
    assert heave(record) == pytest.approx(np.sqrt(200 / 1200))
    assert record["inspection"].restoring == TOTAL | {"C44": 400.}


def test_internal_tank_separator_keeps_element_block_open(tmp_path):
    # A FINI in columns 7-10 separates tanks (§6.14.7); the later ITNK row
    # still belongs to ELM2, and the Deck 3 mass after END stays in Deck 3.
    dat = tmp_path / "input.dat"
    dat.write_text("\n".join([
        "          ELM2", "      ITNK", "      FINI", "      ITNK", " END",
        "* DECK 3", "          MATE", *masses((2, 1_000_000)), " END",
        "          WFS2", BASE, " END",
    ]))
    parser = AqwaDATFiles()
    decks = parser._read_decks_from_file(dat)
    assert decks[2] == ["          ELM2", "      ITNK", "      FINI", "      ITNK", " END"]
    assert parser.inspect_dat_file(dat, deck7_structure=2).mass == 1e6
    assert parser.inspect_dat_file(dat, deck7_structure=2).restoring == {}  # ITNK adjusts C44.
    dat.write_text(dat.read_text().replace("      ITNK", "      QPPL"))
    assert parser.inspect_dat_file(dat, deck7_structure=2).restoring == TOTAL | {"C44": 400.}
