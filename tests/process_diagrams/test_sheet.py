"""Sheet assembly, rendering, and drafting lint."""

from __future__ import annotations

from pathlib import Path
import xml.etree.ElementTree as ET

import numpy as np
import pytest

from digitalmodel.process_diagrams import Sheet, TitleBlock, symbols
from digitalmodel.process_diagrams.sheet import (
    ZONE_LETTERS,
    note_flag,
    off_page_connector,
)
from digitalmodel.process_diagrams.tags import TagError


@pytest.fixture
def sheet() -> Sheet:
    return Sheet(
        width=800, height=600,
        title_block=TitleBlock(
            drawing_number="AE-0000-PID-1001", title="INLET SEPARATION",
            originator="ACEENGINEER", revision="A", sheet="1 OF 3",
            date="2026-09-03",
        ),
        aria_label="Test sheet",
    )


class TestRendering:
    def test_renders_well_formed_svg(self, sheet):
        sheet.add(symbols.vessel_vertical(200, 300, 30, 70))
        root = ET.fromstring(sheet.render())
        assert root.tag == "svg"
        assert root.get("viewBox") == "0 0 800 600"

    def test_carries_an_aria_label_for_screen_readers(self, sheet):
        assert ET.fromstring(sheet.render()).get("aria-label") == "Test sheet"

    def test_zone_grid_letters_run_bottom_to_top(self, sheet):
        out = sheet.render()
        # Four rows: A at the bottom of the sheet, D at the top.
        for letter in ZONE_LETTERS[-4:]:
            assert f">{letter}</text>" in out

    def test_title_block_carries_the_controlled_document_fields(self, sheet):
        out = sheet.render()
        assert "AE-0000-PID-1001" in out
        assert "INLET SEPARATION" in out
        assert "A · 1 OF 3" in out
        assert "SCALE: NONE" in out          # P&IDs are never to scale
        assert "NOT FOR CONSTRUCTION" in out  # default status stamp

    def test_status_stamp_can_be_changed_on_issue(self, sheet):
        sheet.title_block.status = "ISSUED FOR REVIEW"
        assert "ISSUED FOR REVIEW" in sheet.render()

    def test_notes_column_numbers_notes_from_one(self, sheet):
        assert sheet.note("First note.") == 1
        assert sheet.note("Second note.") == 2
        out = sheet.render()
        assert "1. First note." in out and "2. Second note." in out

    def test_no_notes_column_when_there_are_no_notes(self, sheet):
        assert "NOTES" not in sheet.render()


class TestTagValidation:
    def test_instruments_are_validated_as_they_are_placed(self, sheet):
        sheet.add_instrument(100, 100, "LIC-401", kind="bpcs")
        assert sheet.loops() == {"401": ["LIC-401"]}

    def test_a_malformed_tag_fails_at_build_time(self, sheet):
        with pytest.raises(TagError):
            sheet.add_instrument(100, 100, "NOTATAG", kind="field")

    def test_loops_group_controller_with_final_element(self, sheet):
        sheet.add_instrument(100, 100, "LIC-401", kind="bpcs")
        sheet.add_control_valve(200, 100, "LV-401")
        assert sheet.loops()["401"] == ["LIC-401", "LV-401"]


class TestLint:
    def test_clean_sheet_reports_nothing(self, sheet):
        sheet.add_control_valve(200, 100, "LV-401", fail="FC")
        assert sheet.lint() == []

    def test_control_valve_without_a_fail_action_is_a_defect(self, sheet):
        sheet.add_control_valve(200, 100, "LV-401", fail=None)
        assert sheet.lint() == ["control valve LV-401 has no fail action annotated"]

    def test_duplicate_tags_are_reported(self, sheet):
        sheet.add_instrument(100, 100, "LIC-401", kind="bpcs")
        sheet.add_instrument(300, 100, "LIC-401", kind="bpcs")
        assert sheet.lint() == ["tag LIC-401 is used 2 times"]

    def test_duplicate_that_differs_only_by_case_is_reported(self, sheet):
        # F4 (#8197): identity is the parsed letters and loop, not raw text.
        sheet.add_instrument(100, 100, "LIC-401", kind="bpcs")
        sheet.add_instrument(300, 100, "lic-401", kind="bpcs")
        assert sheet.lint() == ["tag LIC-401 is used 2 times"]

    def test_duplicate_that_differs_only_by_sis_suffix_is_reported(self, sheet):
        sheet.add_instrument(100, 100, "PZHH-102 (SIS)", kind="sis")
        sheet.add_instrument(300, 100, "PZHH-102", kind="sis")
        assert sheet.lint() == ["tag PZHH-102 is used 2 times"]

    def test_duplicate_across_instrument_and_valve_with_spacing(self, sheet):
        sheet.add_instrument(100, 100, " lv-401 ", kind="field")
        sheet.add_control_valve(200, 100, "LV-401(SIS)", fail="FC")
        sheet.add_control_valve(300, 100, "LV-401", fail="FC")
        assert sheet.lint() == ["tag LV-401 is used 3 times"]

    def test_same_loop_different_letters_is_not_a_duplicate(self, sheet):
        sheet.add_instrument(100, 100, "LIC-401", kind="bpcs")
        sheet.add_control_valve(200, 100, "LV-401", fail="FC")
        sheet.add_instrument(300, 100, "LIC-401A", kind="bpcs")
        assert sheet.lint() == []

    def test_fail_open_is_accepted_and_annotated(self, sheet):
        # The anti-surge recycle valve is normally the only FO on a
        # compressor sheet; it must survive lint and appear on the drawing.
        sheet.add_control_valve(200, 100, "UV-501", fail="FO", actuator="piston")
        assert sheet.lint() == []
        assert ">FO</text>" in sheet.render()


class TestAnnotation:
    def test_off_page_connector_points_the_way_it_is_told(self):
        right = off_page_connector(0, 100, ["TO PID-1003"], direction="right")
        left = off_page_connector(0, 100, ["FROM PID-1001"], direction="left")
        assert "TO PID-1003" in right and "FROM PID-1001" in left
        assert right != left

    def test_connector_carries_line_number_and_destination(self):
        out = off_page_connector(0, 100, ['16"-RG-5003-F1A', "PID-1004 / D-2"])
        # The inch mark is escaped, or the document stops parsing.
        assert "16&quot;-RG-5003-F1A" in out and "PID-1004 / D-2" in out
        ET.fromstring(f'<svg xmlns="http://www.w3.org/2000/svg">{out}</svg>')

    def test_ampersands_and_quotes_in_labels_are_escaped(self, sheet):
        # "SHELL & TUBE" and a 12" line number both break a raw document.
        sheet.note('EXCHANGER, SHELL & TUBE on 12"-PG-1001-A1A')
        sheet.title_block.title = "AMINE & DEHYDRATION"
        out = sheet.render()
        ET.fromstring(out)
        assert "SHELL &amp; TUBE" in out and "AMINE &amp; DEHYDRATION" in out

    def test_note_flag_shows_its_number(self):
        assert ">3</text>" in note_flag(100, 100, 3)


class TestSymbols:
    @pytest.mark.parametrize(
        "kind,expected",
        [("field", "circle"), ("bpcs", "rect"), ("sis", "rect"),
         ("computer", "path"), ("interlock", "path")],
    )
    def test_bubble_kind_selects_the_geometry(self, kind, expected):
        assert f"<{expected}" in symbols.bubble(50, 50, "PT", "101", kind=kind)

    def test_bpcs_is_a_circle_in_a_square_and_sis_a_diamond_in_a_square(self):
        # ISA-5.1-2009: the square means shared display / shared control; the
        # inner shape selects BPCS vs SIS. It does NOT mean DCS vs PLC.
        bpcs = symbols.bubble(50, 50, "PIC", "101", kind="bpcs")
        sis = symbols.bubble(50, 50, "PZHH", "101", kind="sis")
        assert "<circle" in bpcs and "<rect" in bpcs
        assert "<rect" in sis and "<circle" not in sis

    def test_every_symbol_is_well_formed_xml(self):
        fragments = [
            symbols.bubble(50, 50, "PT", "101"),
            symbols.gate(100, 100), symbols.globe(150, 100), symbols.ball(200, 100),
            symbols.check(250, 100), symbols.relief_valve(300, 100),
            symbols.orifice(350, 100),
            symbols.control_valve(400, 100, actuator="solenoid", fail="FC"),
            symbols.vessel_vertical(100, 200, 20, 40),
            symbols.vessel_horizontal(200, 200, 40, 20),
            symbols.column(300, 250, 30, 100, packed_beds=[(180, 220)]),
            symbols.exchanger_shell_tube(400, 200, 17),
            symbols.exchanger_plate_fin(450, 200, 20, 15),
            symbols.air_cooler(500, 200, 30),
            symbols.turbomachine(560, 200, 25, 20, expanding=True),
            symbols.pump(620, 200), symbols.pump(660, 200, flip=True),
            symbols.generator(700, 200), symbols.transformer(740, 200),
            symbols.breaker(780, 200), symbols.busbar(0, 800, 260),
        ]
        ET.fromstring('<svg xmlns="http://www.w3.org/2000/svg">'
                      + "".join(fragments) + "</svg>")

    def test_pump_impeller_flips_for_a_right_to_left_run(self):
        assert symbols.pump(100, 100) != symbols.pump(100, 100, flip=True)


class TestInstrumentBubbleText:
    """F5: the bubble is drawn from the parsed tag, not the raw text."""

    def test_sis_suffix_is_not_drawn_on_the_loop_line(self, sheet):
        sheet.add_instrument(100, 100, "PZHH-102 (SIS)", kind="sis")
        assert sheet._elements[-1] == symbols.bubble(100, 100, "PZHH", "102", kind="sis")
        assert "(SIS)" not in sheet._elements[-1]

    def test_lower_case_tag_is_drawn_in_upper_case(self, sheet):
        sheet.add_instrument(100, 100, "  lic-401a ", kind="bpcs")
        assert sheet._elements[-1] == symbols.bubble(100, 100, "LIC", "401A", kind="bpcs")

    def test_numpy_integer_coordinates_are_accepted(self, sheet):
        np = pytest.importorskip("numpy")
        sheet.add_instrument(np.int32(100), np.float64(100.5), "LIC-401")
        assert sheet._elements[-1] == symbols.bubble(100, 100.5, "LIC", "401")

    @pytest.mark.parametrize("bad", [float("nan"), float("inf"), True, None, "100", 1j])
    def test_bad_coordinates_are_refused(self, sheet, bad):
        with pytest.raises((TypeError, ValueError)):
            sheet.add_instrument(bad, 100, "LIC-401")
        with pytest.raises((TypeError, ValueError)):
            sheet.add_instrument(100, bad, "LIC-401")
        assert sheet._tags == [] and sheet._elements == []

    @pytest.mark.parametrize("bad", [None, 401, True, b"LIC-401"])
    def test_non_text_tag_is_refused(self, sheet, bad):
        with pytest.raises(TagError, match="must be text"):
            sheet.add_instrument(100, 100, bad)
        assert sheet._tags == []


class TestDependencyStatement:
    """The package says what it imports: NumPy comes in through the coordinate check."""

    def test_package_docstring_names_numpy(self):
        import subprocess
        import sys

        import digitalmodel.process_diagrams as package

        code = ("import sys, digitalmodel.process_diagrams; "
                "print('numpy' in sys.modules)")
        loaded = subprocess.run([sys.executable, "-c", code], capture_output=True,
                                text=True, check=True).stdout.strip()
        assert loaded == "True"
        assert "standard library" not in package.__doc__
        assert "NumPy" in package.__doc__

    def test_report_does_not_claim_standard_library_only(self):
        from pathlib import Path

        root = Path(__file__).resolve().parents[2]
        builder = root / "scripts/reports/build_process_diagrams_module_report.py"
        report = root / "docs/reports/modules/process_diagrams/index.html"
        for path in (builder, report):
            assert "standard library only" not in path.read_text(encoding="utf-8"), path


class TestAgentPackLintClaims:
    """The public agent pack states what lint does after F4 (#8197).

    process_diagrams is not in tests/docs/test_routed_pack_functions.py, so
    these are the only checks that the pack's lint statements follow the code.
    """

    PACK = (Path(__file__).resolve().parents[2]
            / "src/digitalmodel/process_diagrams/docs/agent-pack.md")

    def test_pack_does_not_state_the_old_raw_spelling_key(self):
        text = self.PACK.read_text(encoding="utf-8")
        assert "exact raw duplicate tags only" not in text
        assert "keys by raw spelling" not in text
        assert "case variants," not in text

    def test_pack_states_the_parsed_key_and_s08_fixed(self, sheet):
        sheet.add_instrument(100, 100, "LIC-101", kind="bpcs")
        sheet.add_instrument(300, 100, "lic-101", kind="bpcs")
        assert sheet.lint() == ["tag LIC-101 is used 2 times"]
        text = self.PACK.read_text(encoding="utf-8")
        assert "duplicate tags keyed on parsed letters and loop" in text
        s08 = next(line for line in text.splitlines() if line.startswith("| S08 |"))
        assert "Fixed by F4 (#8197)" in s08
        assert s08.rstrip().endswith("| fixed (#8197) |")

    def test_pack_sheet_test_count_is_the_pins(self):
        # 33 is the count at 308950485 and does not change when later PRs
        # add tests to this file: 26 at the pin + 4 duplicate-lint + 3 pack.
        text = self.PACK.read_text(encoding="utf-8")
        row = next(line for line in text.splitlines()
                   if line.startswith("| `tests/process_diagrams/test_sheet.py` |"))
        assert "Recount: 33 at `308950485`" in row
        assert 26 + 4 + 3 == 33


@pytest.mark.parametrize("value", [float("nan"), None, b"PT-101", 101])
@pytest.mark.parametrize("method", ["add_instrument", "add_control_valve"])
def test_non_text_tag_is_refused_with_tag_error(sheet, method, value):
    with pytest.raises(TagError, match="must be text"):
        getattr(sheet, method)(100, 100, value)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True, None, "", "1"])
def test_invalid_control_valve_position_leaves_sheet_unchanged(sheet, bad):
    for x, y in ((bad, 10), (10, bad)):
        with pytest.raises((ValueError, TypeError)):
            sheet.add_control_valve(x, y, "FV-101", fail=None)
    assert sheet.lint() == []


@pytest.mark.parametrize("bad", [float("nan"), None, True, "", "two words", 0, -1, 1e308])
def test_sheet_marker_id_requires_nonempty_text_without_spaces(sheet, bad):
    with pytest.raises((TypeError, ValueError)):
        sheet.render(marker_id=bad)


def test_sheet_marker_id_round_trips_xml_characters(sheet):
    marker = 'pipe"&arrow'
    assert ET.fromstring(sheet.render(marker)).find("defs/marker").get("id") == marker


@pytest.mark.parametrize("option", [
    {"actuator": "typo"}, {"actuator": None}, {"actuator": float("nan")},
    {"vertical_run": "False"}, {"fail": False}, {"fail": 0},
])
def test_valve_rejects_options_that_would_draw_the_wrong_symbol(sheet, option):
    with pytest.raises((TypeError, ValueError)):
        sheet.add_control_valve(0, -10, "FV-101", **option)
    assert sheet.lint() == []


def test_blank_valve_action_is_missing(sheet):
    sheet.add_control_valve(10, 20, "FV-101", fail="  ")
    assert sheet.lint() == ["control valve FV-101 has no fail action annotated"]


@pytest.mark.parametrize("coordinate", [10**400, 1e308, -1e308])
def test_control_valve_requires_distinct_body_edges(sheet, coordinate):
    # The 24-unit body must not collapse to a single x coordinate.
    with pytest.raises(ValueError, match="cx"):
        sheet.add_control_valve(coordinate, 0, "FV-101")
    with pytest.raises(ValueError, match="cy"):
        sheet.add_control_valve(0, coordinate, "FV-101", vertical_run=True)
    assert not sheet.loops()


def test_review_282_zone_row_limit(sheet):
    sheet.zone_rows = 8
    assert ">H</text>" in sheet.render()
    sheet.zone_rows = 9
    with pytest.raises(ValueError, match="zone_rows"):
        sheet.render()


def test_review_282_sheet_numeric_domain(sheet):
    for field in ("zone_rows", "zone_columns", "width", "height"):
        original = getattr(sheet, field)
        for bad in (True, np.bool_(False), np.nan, None, np.ma.masked, np.timedelta64(1, "s"),
                    np.datetime64("2026-01-01"), 1j, "bad", np.ma.masked_all(3)):
            setattr(sheet, field, bad)
            with pytest.raises((TypeError, ValueError), match=field):
                sheet.render()
        setattr(sheet, field, np.int32(original))
    sheet.zone_rows = np.int32(8)
    assert ">H</text>" in sheet.render()


@pytest.mark.parametrize("bad", [float("nan"), None, b"PT-101", 101], ids=repr)
def test_sheet_refuses_non_text_tags_with_tag_error(sheet, bad):
    # #8459: these raised AttributeError from inside parse_tag.
    with pytest.raises(TagError, match="must be text"):
        sheet.add_instrument(100, 100, bad, kind="bpcs")
    with pytest.raises(TagError, match="must be text"):
        sheet.add_control_valve(100, 100, bad)
