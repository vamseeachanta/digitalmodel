# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Callers find the AQWA deck and report whether the listing matches it (#2107).

Fixtures are hand-counted: the listing has 3 frequencies (0.200, 0.400 and
0.600 rad/s) and 2 headings (0 and 90 degrees), so 3 added-mass rows, 3
damping rows and 3 x 2 = 6 RAO rows. Values are ordinal and carry no
physical meaning.
"""

import json
from math import pi
from pathlib import Path

import pytest
from click.testing import CliRunner

from digitalmodel.hydrodynamics.aqwa.dat_frequency import read_frequency_grid_file
from digitalmodel.hydrodynamics.diffraction.aqwa_converter import AQWAConverter
from digitalmodel.hydrodynamics.diffraction.aqwa_deck_check import (
    CHECKED,
    FREQUENCIES_CHECKED,
    NOT_CHECKED,
    deck_layout,
    find_companion_deck,
    parse_listing_with_deck,
)
from digitalmodel.hydrodynamics.diffraction.aqwa_result_extractor import (
    AQWAResultExtractor,
)
from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
    AQWARunResult,
    AQWARunStatus,
)
from digitalmodel.hydrodynamics.diffraction.batch_processor import (
    BatchConfiguration,
    BatchProcessor,
)

FREQUENCIES = (0.2, 0.4, 0.6)
HEADINGS = (0.0, 90.0)

REPO = Path(__file__).resolve().parents[3]
SHIP_DIR = REPO / "docs" / "domains" / "aqwa" / "examples" / "03_dat" / "001_ship_raos"
SHIP_LIS = SHIP_DIR / "001_SHIP_RAOS.LIS"


def _listing(folder, name="RUN.LIS", frequencies=FREQUENCIES, headings=HEADINGS):
    coefficients = " ".join(f"{k + 1:.4E}" for k in range(12))
    lines = []
    for table in ("ADDED MASS", "DAMPING"):
        lines.append(f"{table}-VARIATION WITH WAVE PERIOD/FREQUENCY")
        lines.extend(f"  {2 * pi / f:.6f} {f:.3f} {coefficients}" for f in frequencies)
    lines.append("R.A.O.S-VARIATION WITH WAVE PERIOD/FREQUENCY")
    for heading in headings:
        for j, f in enumerate(frequencies):
            pairs = " ".join(f"{10 * j + k + 1:.4f} 0.0000" for k in range(6))
            lines.append(f"  {2 * pi / f:.6f} {f:.3f} {heading:.2f} {pairs}")
    path = Path(folder) / name
    path.write_text("\n".join(lines), encoding="utf-8")
    return path


def _card(keyword, index, value, structure=1):
    return f"     {structure}{keyword}{index:5d}{index:5d}{value:10.4f}"


def _fdr(structure, frequencies, headings):
    cards = [_card("FREQ", i + 1, f, structure) for i, f in enumerate(frequencies)]
    cards += [_card("DIRN", i + 1, h, structure) for i, h in enumerate(headings)]
    return [f"          FDR{structure}", *cards, " END"]


def _deck(
    folder,
    name="run.dat",
    frequencies=FREQUENCIES,
    headings=HEADINGS,
    *,
    deck2=("          ELM1", " END"),
    deck6=None,
):
    deck6 = deck6 if deck6 is not None else _fdr(1, frequencies, headings)
    text = "\n".join(
        [
            "*********************************** DECK  2 ************************************",
            *deck2,
            "*********************************** DECK  6 ************************************",
            *deck6,
            "",
        ]
    )
    path = Path(folder) / name
    path.write_text(text, encoding="ascii")
    return path


# ---- finding the deck ----


def test_companion_deck_is_found_whatever_the_case(tmp_path):
    lis = _listing(tmp_path)
    deck = _deck(tmp_path, name="run.dat")
    (tmp_path / "other.dat").write_text("", encoding="ascii")
    assert find_companion_deck(lis) == deck


def test_no_companion_deck(tmp_path):
    assert find_companion_deck(_listing(tmp_path)) is None


def test_two_decks_differing_only_in_case_are_refused(tmp_path):
    lis = _listing(tmp_path)
    _deck(tmp_path, name="run.dat")
    _deck(tmp_path, name="RUN.DAT")
    if len(list(tmp_path.glob("*.*"))) < 3:
        pytest.skip("case-insensitive file system")
    with pytest.raises(ValueError, match="Ambiguous AQWA deck"):
        find_companion_deck(lis)


# ---- comparing listing and deck ----


def test_without_a_deck_the_result_says_not_checked(tmp_path):
    check = parse_listing_with_deck(_listing(tmp_path), None)["deck_check"]
    assert check["status"] == NOT_CHECKED == "not checked against the deck"
    assert check["deck"] is None
    assert (check["listed_frequency_count"], check["listed_heading_count"]) == (3, 2)
    assert check["declared_frequency_count"] is None


def test_matching_deck_is_checked(tmp_path):
    parsed = parse_listing_with_deck(_listing(tmp_path), _deck(tmp_path))
    check = parsed["deck_check"]
    assert check["status"] == CHECKED
    assert (check["declared_frequency_count"], check["declared_heading_count"]) == (
        3,
        2,
    )
    assert (check["listed_frequency_count"], check["listed_heading_count"]) == (3, 2)
    assert len(parsed["added_mass"]) == len(parsed["damping"]) == 3
    assert len(parsed["raos"]) == 6


def test_frequency_count_mismatch_is_refused(tmp_path):
    deck = _deck(tmp_path, frequencies=(0.2, 0.4, 0.6, 0.8))
    with pytest.raises(ValueError, match="declared 4, observed 3"):
        parse_listing_with_deck(_listing(tmp_path), deck)


def test_heading_count_mismatch_is_refused(tmp_path):
    deck = _deck(tmp_path, headings=(0.0, 45.0, 90.0))
    with pytest.raises(ValueError, match="declared 3, observed 2"):
        parse_listing_with_deck(_listing(tmp_path), deck)


def test_symmetric_deck_checks_frequencies_only(tmp_path):
    deck2 = ("          ELM1", "     1SYMX", " END")
    deck = _deck(tmp_path, headings=(0.0, 45.0, 90.0), deck2=deck2)
    assert deck_layout(deck) == {"structures": [1], "symmetry": ["SYMX"]}
    check = parse_listing_with_deck(_listing(tmp_path), deck)["deck_check"]
    assert check["status"] == FREQUENCIES_CHECKED
    assert "SYMX" in check["reason"]
    assert (check["declared_frequency_count"], check["declared_heading_count"]) == (
        3,
        None,
    )


def test_symmetric_deck_still_refuses_a_frequency_mismatch(tmp_path):
    deck2 = ("          ELM1", "     1SYMY", " END")
    deck = _deck(tmp_path, frequencies=(0.2, 0.4), deck2=deck2)
    with pytest.raises(ValueError, match="declared 2, observed 3"):
        parse_listing_with_deck(_listing(tmp_path), deck)


def test_multi_structure_deck_is_not_checked(tmp_path):
    deck2 = ("          ELM1", " END", "          ELM2", " END")
    deck6 = _fdr(1, FREQUENCIES, HEADINGS) + ["          FDR2", " END"]
    deck = _deck(tmp_path, deck2=deck2, deck6=deck6)
    assert deck_layout(deck)["structures"] == [1, 2]
    check = parse_listing_with_deck(_listing(tmp_path), deck)["deck_check"]
    assert check["status"] == NOT_CHECKED
    assert "structures [1, 2]" in check["reason"]


def _with_deck1_bodies(deck, bodies):
    """Prepend a Deck 1 with one ``STRC n`` card per body, as aqwa_backend writes it."""
    deck1 = ["*********************************** DECK  1 ************************************",
             "          COOR", "      NOD5"]
    deck1 += [f"{' ':>6s}STRC{' ':>4s}{n:>5d}" for n in bodies]
    deck.write_text("\n".join([*deck1, " END", deck.read_text(encoding="ascii")]), encoding="ascii")
    return deck


def test_multi_body_deck_with_one_shared_header_is_not_checked(tmp_path):
    # Two bodies under one ELM1 and one FDR1 header: on main only the headers
    # were counted, so this deck was reported as checked against body 1.
    deck = _with_deck1_bodies(_deck(tmp_path), (1, 2))
    assert deck_layout(deck)["structures"] == [1, 2]
    check = parse_listing_with_deck(_listing(tmp_path), deck)["deck_check"]
    assert check["status"] == NOT_CHECKED
    assert "structures [1, 2]" in check["reason"]


def test_single_body_strc_card_keeps_the_check(tmp_path):
    deck = _with_deck1_bodies(_deck(tmp_path), (1,))
    assert deck_layout(deck)["structures"] == [1]
    assert parse_listing_with_deck(_listing(tmp_path), deck)["deck_check"]["status"] == CHECKED


def test_strc_card_without_a_number_is_refused(tmp_path):
    deck = _deck(tmp_path)
    deck.write_text(f"{' ':>6s}STRC\n" + deck.read_text(encoding="ascii"), encoding="ascii")
    with pytest.raises(ValueError, match="STRC card"):
        deck_layout(deck)


def test_external_database_deck_is_not_checked(tmp_path):
    deck6 = [
        "          FDR1",
        "      FILE          run.hyd",
        "      CSTR    1",
        "      CPDB",
        " END",
    ]
    deck = _deck(tmp_path, deck6=deck6)
    check = parse_listing_with_deck(_listing(tmp_path), deck)["deck_check"]
    assert check["status"] == NOT_CHECKED
    assert "FILE/CSTR/CPDB" in check["reason"]


def test_malformed_deck_is_refused(tmp_path):
    deck6 = ["          FDR1", _card("XXXX", 1, 0.2), " END"]
    with pytest.raises(ValueError, match="Unknown deck-6 card"):
        parse_listing_with_deck(_listing(tmp_path), _deck(tmp_path, deck6=deck6))


def test_strict_mode_compares_a_multi_structure_deck(tmp_path):
    deck2 = ("          ELM1", " END", "          ELM2", " END")
    deck6 = _fdr(1, FREQUENCIES, HEADINGS) + _fdr(2, (0.2,), (0.0,))
    deck = _deck(tmp_path, deck2=deck2, deck6=deck6)
    check = parse_listing_with_deck(_listing(tmp_path), deck, strict=True)["deck_check"]
    assert check["status"] == CHECKED
    with pytest.raises(ValueError, match="declared 1, observed 3"):
        parse_listing_with_deck(_listing(tmp_path), deck, structure=2, strict=True)


# ---- callers ----


def test_converter_without_deck_notes_not_checked(tmp_path):
    _listing(tmp_path)
    converter = AQWAConverter(tmp_path, "RUN", find_deck=True)
    results = converter.convert_to_unified_schema(100.0)
    assert converter.deck_check["status"] == NOT_CHECKED
    assert "Deck check: not checked against the deck" in results.notes


def test_converter_finds_and_checks_the_deck(tmp_path):
    _listing(tmp_path)
    deck = _deck(tmp_path)
    converter = AQWAConverter(tmp_path, "RUN", find_deck=True)
    results = converter.convert_to_unified_schema(100.0)
    assert converter.deck_check["status"] == CHECKED
    assert "Deck check: checked (run.dat)" in results.notes
    assert str(deck) in results.source_files
    assert results.raos.heave.magnitude.shape == (3, 2)


def test_converter_refuses_a_listing_shorter_than_its_deck(tmp_path):
    _listing(tmp_path)
    _deck(tmp_path, frequencies=(0.2, 0.4, 0.6, 0.8))
    with pytest.raises(ValueError, match="declared 4, observed 3"):
        AQWAConverter(tmp_path, "RUN", find_deck=True).convert_to_unified_schema(100.0)


def _cli_convert(tmp_path, *extra):
    from digitalmodel.hydrodynamics.diffraction.cli import cli

    return CliRunner().invoke(
        cli,
        [
            "convert-aqwa",
            str(tmp_path),
            "RUN",
            "-d",
            "100",
            "-o",
            str(tmp_path / "out"),
            "--no-validate",
            "-f",
            "summary",
            *extra,
        ],
    )


def test_cli_reports_not_checked_without_a_deck(tmp_path):
    _listing(tmp_path)
    result = _cli_convert(tmp_path)
    assert result.exit_code == 0, result.output
    assert "[NOT CHECKED AGAINST THE DECK]" in result.output


def test_cli_finds_the_deck_and_refuses_a_mismatch(tmp_path):
    _listing(tmp_path)
    _deck(tmp_path, headings=(0.0, 45.0, 90.0))
    result = _cli_convert(tmp_path)
    assert result.exit_code == 1
    assert "declared 3, observed 2" in result.output


def test_cli_uses_a_named_deck(tmp_path):
    _listing(tmp_path)
    named = _deck(tmp_path, name="declared.dat")
    result = _cli_convert(tmp_path, "--deck", str(named))
    assert result.exit_code == 0, result.output
    assert "[CHECKED] Deck check: checked (declared.dat)" in result.output


def _batch(tmp_path, **config):
    processor = BatchProcessor(
        [
            BatchConfiguration(
                vessel_name="RUN",
                source_type="aqwa",
                source_path=tmp_path,
                water_depth=100.0,
                output_dir=tmp_path / "out",
                export_formats=["summary"],
                validate=False,
                **config,
            )
        ]
    )
    return processor, processor.process_configuration(processor.configurations[0])


def test_batch_flags_a_listing_without_deck(tmp_path):
    _listing(tmp_path)
    processor, result = _batch(tmp_path)
    assert result.status == "warning"
    assert result.deck_check["status"] == NOT_CHECKED
    processor.report.results.append(result)
    processor.export_report(tmp_path / "report.json")
    exported = json.loads((tmp_path / "report.json").read_text())
    assert exported["results"][0]["deck_check"]["status"] == NOT_CHECKED


def test_batch_checks_the_deck_and_refuses_a_mismatch(tmp_path):
    _listing(tmp_path)
    _deck(tmp_path)
    _, result = _batch(tmp_path)
    assert result.status == "success"
    assert result.deck_check["status"] == CHECKED
    bad = _deck(tmp_path, name="bad.dat", frequencies=(0.2, 0.4))
    _, result = _batch(tmp_path, dat_file=bad)
    assert result.status == "error"
    assert "declared 2, observed 3" in result.error_message


def _run(tmp_path, input_file=None):
    run = AQWARunResult(
        status=AQWARunStatus.COMPLETED, output_dir=tmp_path, spec_name="RUN"
    )
    run.input_file = input_file
    return run


def test_extractor_compares_with_the_run_deck(tmp_path):
    lis = _listing(tmp_path)
    deck = _deck(tmp_path, name="input.dat")
    run = _run(tmp_path, input_file=deck)
    run.lis_file = lis
    extracted = AQWAResultExtractor(water_depth=100.0).extract(run)
    assert extracted.success, extracted.error_message
    assert extracted.deck_check["status"] == CHECKED
    assert extracted.deck_check["deck"] == str(deck)


def test_extractor_refuses_a_mismatch_and_a_missing_recorded_deck(tmp_path):
    _listing(tmp_path)
    _deck(tmp_path, headings=(90.0,))
    extracted = AQWAResultExtractor(water_depth=100.0).extract(
        _run(tmp_path, input_file=tmp_path / "run.dat")
    )
    assert not extracted.success
    assert "declared 1, observed 2" in extracted.error_message
    run = _run(tmp_path, input_file=tmp_path / "gone.dat")
    run.lis_file = tmp_path / "RUN.LIS"
    extracted = AQWAResultExtractor(water_depth=100.0).extract(run)
    assert not extracted.success
    assert "Recorded AQWA input deck not found" in extracted.error_message


def test_extractor_without_deck_reports_not_checked(tmp_path):
    _listing(tmp_path)
    extracted = AQWAResultExtractor(water_depth=100.0).extract(_run(tmp_path))
    assert extracted.success, extracted.error_message
    assert extracted.deck_check["status"] == NOT_CHECKED


@pytest.mark.skipif(not SHIP_LIS.exists(), reason="shipped AQWA example absent")
def test_shipped_example_finds_its_deck_and_checks():
    """001_SHIP_RAOS.LIS beside 001_ship_raos.dat: 8 HRTZ, 9 DIRN, one structure."""
    deck = find_companion_deck(SHIP_LIS)
    assert deck is not None and deck.name == "001_ship_raos.dat"
    frequencies, headings = read_frequency_grid_file(deck)
    assert (len(frequencies), len(headings)) == (8, 9)
    check = parse_listing_with_deck(SHIP_LIS, deck)["deck_check"]
    assert check["status"] == CHECKED
    assert (check["listed_frequency_count"], check["listed_heading_count"]) == (8, 9)


def test_titled_structures(tmp_path):
    deck = _deck(tmp_path, deck2=["          ELM1 Hull", " END", "          ELM2 Float", " END"],
                 deck6=["          FDR1 Hull", *_fdr(1, FREQUENCIES, HEADINGS)[1:],
                        "          FDR2 Float", *_fdr(2, (0.2,), HEADINGS)[1:]])
    assert deck_layout(deck)["structures"] == [1, 2]
    assert parse_listing_with_deck(_listing(tmp_path), deck)["deck_check"]["status"] == NOT_CHECKED


@pytest.mark.parametrize("status", [None, "pending", AQWARunStatus.COMPLETED])
def test_run_metadata(tmp_path, status):
    _listing(tmp_path)
    run = _run(str(tmp_path))
    run.status = status
    assert AQWAResultExtractor(water_depth=100).extract(run).success == (status == AQWARunStatus.COMPLETED)


@pytest.mark.parametrize("name", ["RUN.LIS", "RUN.dat"])
def test_local_run_file_wins(tmp_path, monkeypatch, name):
    monkeypatch.chdir(tmp_path)
    folder = tmp_path / "batch"
    folder.mkdir()
    _listing(folder)
    _deck(folder, name="RUN.dat")
    (tmp_path / name).write_text("stale")
    run = _run(folder, Path("RUN.dat"))
    run.lis_file = Path("RUN.LIS")
    result = AQWAResultExtractor(water_depth=100).extract(run)
    assert result.success and result.deck_check["status"] == CHECKED
    assert result.lis_file == folder / "RUN.LIS"


@pytest.mark.parametrize("names", [("RUN", "RUN"), ("Test Ship", "Test_Ship"), ("Test Ship", "test_ship")])
def test_overlapping_exports(tmp_path, names):
    configs = [BatchConfiguration(name, "aqwa", tmp_path, depth, tmp_path / "out", ["summary"])
               for name, depth in zip(names, (30, 75))]
    with pytest.raises(ValueError, match="Duplicate"):
        BatchProcessor(configs).run(parallel=False)
    assert not (tmp_path / "out").exists()


@pytest.mark.parametrize("formats", [[], ["raos_csv"]])
def test_empty_or_unknown_exports(tmp_path, formats):
    _listing(tmp_path)
    _deck(tmp_path)
    config = BatchConfiguration("RUN", "aqwa", tmp_path, 30, tmp_path / "out", formats)
    result = BatchProcessor([config]).process_configuration(config)
    assert result.status == "error" and "export_formats" in result.error_message


def _sample_listing(tmp_path):
    sample = Path(__file__).parents[1] / "bemrosetta/fixtures/sample_aqwa.lis"
    path = tmp_path / "RUN.LIS"
    path.write_bytes(sample.read_bytes())
    return path


@pytest.mark.parametrize(("old", "new"), [
    ("1025.00 KG/M**3", "1.025 TONNE/M**3"),
    ("0.0010  180.00", "0.0010  NaN"),
    ("8.30E+07", "\n1"),
    ("20.94   0.300", "10.00   0.300"),
])
def test_corrupt_or_non_si_listing(tmp_path, old, new):
    path = _sample_listing(tmp_path)
    text = path.read_text()
    assert old in text
    path.write_text(text.replace(old, new, 1))
    assert not AQWAResultExtractor(water_depth=100).extract(_run(tmp_path)).success


def test_ambiguous_listing(tmp_path):
    path = _sample_listing(tmp_path)
    text = path.read_text()
    second = text.replace("2.50E+07", "5.00E+07").replace("0.8800", "0.2200")
    path.write_text("STRUCTURE 1\n" + text + "\nSTRUCTURE 2\n" + second)
    assert not AQWAResultExtractor(water_depth=100).extract(_run(tmp_path)).success


def test_complete_phase_exponent(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.aqwa_lis_parser import AQWALISParser

    path = _sample_listing(tmp_path)
    path.write_text(path.read_text().replace("-24.00", "-2.40E+01"))
    assert AQWALISParser(path).parse_all()["raos"][0.4, 90]["yaw"][1] == -24


@pytest.mark.parametrize(("old", "new", "reason"), [
    ("8.20E+07", "NaN", "finite"),
    ("3.80E+06", "inf", "finite"),
    ("20.94   0.300   1.20E+06", "10.00   0.300   1.20E+06", "period"),
    ("20.94   0.300     90.00", "10.00   0.300     90.00", "period"),
    ("0.8800", "-0.8800", "non-negative|nonnegative"),
    ("DEGREES/M;", "RADIANS/M;", "amplitude units"),
    ("PHASE IN DEGREES", "PHASE IN RADIANS", "phase units"),
])
def test_checked_rows_require_valid_data(tmp_path, old, new, reason):
    path = _sample_listing(tmp_path)
    deck = _deck(tmp_path, frequencies=(0.3, 0.4, 0.5, 0.6, 0.7), headings=(0, 90, 180))
    assert parse_listing_with_deck(path, deck)["deck_check"]["status"] == CHECKED
    path.write_text(path.read_text().replace(old, new, 1))
    with pytest.raises(ValueError, match=reason):
        parse_listing_with_deck(path, deck)


def test_numpy_listing_count(tmp_path):
    import numpy as np
    from digitalmodel.hydrodynamics.diffraction.aqwa_lis_parser import AQWALISParser

    parser = AQWALISParser(_sample_listing(tmp_path))
    assert len(parser.parse_all(expected_frequency_count=np.int32(5))["frequencies"]) == 5
    with pytest.raises(ValueError):
        parser.parse_all(expected_frequency_count=np.timedelta64(5, "s"))


def test_listing_declaration_rejects_time_values(tmp_path):
    import numpy as np
    from digitalmodel.hydrodynamics.diffraction.aqwa_lis_parser import AQWALISParser

    parser = AQWALISParser(_sample_listing(tmp_path))
    with pytest.raises(ValueError, match="only numbers"):
        parser.parse_all(expected_headings_deg=[0, np.timedelta64(90, "ns"), 180])


@pytest.mark.parametrize("quantity", ["AMPLITUDE", "PHASE"])
def test_spaced_rao_declaration(tmp_path, quantity):
    path = _sample_listing(tmp_path)
    deck = _deck(tmp_path, frequencies=(0.3, 0.4, 0.5, 0.6, 0.7), headings=(0, 90, 180))
    text = path.read_text().replace("1.0200", "0.0100", 1)
    text = text.replace("AMPLITUDE IN ", "AMPLITUDE  IN ").replace("PHASE IN ", "PHASE\tIN  ")
    path.write_text(text)
    assert parse_listing_with_deck(path, deck)["deck_check"]["status"] == CHECKED
    old = "DEGREES/M" if quantity == "AMPLITUDE" else "DEGREES)"
    path.write_text(text.replace(old, old.replace("DEGREES", "RADIANS")))
    with pytest.raises(ValueError, match=f"{quantity.lower()} units"):
        parse_listing_with_deck(path, deck)


@pytest.mark.parametrize(("old", "new"), [
    ("WATER DENSITY = 1025.00 KG/M**3", "WATER  DENSITY = 1.025 TONNE/M**3"),
    ("WATER DENSITY = 1025.00 KG/M**3", "UNIT  SYSTEM: TONNE, M, S"),
])
def test_spaced_non_si_declaration_is_refused(tmp_path, old, new):
    path = _sample_listing(tmp_path)
    path.write_text(path.read_text().replace(old, new, 1))
    deck = _deck(tmp_path, frequencies=(0.3, 0.4, 0.5, 0.6, 0.7), headings=(0, 90, 180))
    with pytest.raises(ValueError, match="non-SI"):
        parse_listing_with_deck(path, deck)


def test_truncated_direction_row_is_not_a_continuation(tmp_path):
    path = _listing(tmp_path)
    lines = path.read_text().splitlines()
    row = next(i for i, line in enumerate(lines) if " 0.400 90.00 " in line)
    lines[row] = lines[row].rsplit(" ", 1)[0]  # drop the yaw phase
    assert len(lines[row].split()) == 14
    path.write_text("\n".join(lines))
    with pytest.raises(ValueError, match="Incomplete RAO row"):
        parse_listing_with_deck(path, _deck(tmp_path))


def test_blank_direction_continuation_rows_are_read(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.aqwa_lis_parser import AQWALISParser

    raos = AQWALISParser(SHIP_LIS).parse_rao_table()
    assert raos[0.407, -180.0]["surge"] == (0.6665, -90.39)
