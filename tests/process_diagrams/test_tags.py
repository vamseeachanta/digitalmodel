"""ISA-5.1 tag and line-number grammar."""

from __future__ import annotations

import json
import os
import subprocess
import sys
from pathlib import Path

import pytest

import digitalmodel.process_diagrams as process_diagrams

from digitalmodel.process_diagrams.tags import (
    LineNumber,
    TagError,
    parse_line_number,
    parse_tag,
)


class TestInstrumentTags:
    def test_splits_variable_modifier_functions_and_loop(self):
        tag = parse_tag("PDIC-1204")
        assert (tag.variable, tag.variable_modifier) == ("P", "D")
        assert tag.functions == "IC"
        assert tag.loop == "1204"
        assert tag.letters == "PDIC"

    def test_describes_each_letter(self):
        assert parse_tag("PDIC-1204").describe() == (
            "pressure, differential, indicate, control"
        )
        assert parse_tag("FQI-416").describe() == (
            "flow, integrate or totalise, indicate"
        )

    def test_z_in_second_position_is_the_sis_modifier(self):
        # As a succeeding letter Z means "actuator" and never appears second;
        # position tags put Z first (ZV, ZC, ZT).
        tag = parse_tag("SZ-404")
        assert tag.variable_modifier == "Z"
        assert tag.is_safety_function

        position_tag = parse_tag("ZV-403")
        assert position_tag.variable == "Z"
        assert position_tag.variable_modifier is None
        assert not position_tag.is_safety_function

    def test_review_282_threshold_does_not_establish_trip(self):
        for raw in ("LAHH-101", "LSHH-102"):
            tag = parse_tag(raw)
            assert tag.has_hh_ll
            assert tag.is_trip is None
        assert parse_tag("PZHH-401").has_hh_ll
        assert parse_tag("LSLL-102").has_hh_ll
        assert not parse_tag("LAH-102").has_hh_ll
        assert parse_tag("LAH-102").function_modifier == "H"

    @pytest.mark.parametrize(
        "tag,expected",
        [("PZHH-401", True), ("AZHH-305", True), ("SZ-404", True),
         ("PSHH-401", False), ("LAHH-401", False), ("TIC-409", False)],
    )
    def test_safety_function_detection(self, tag, expected):
        assert parse_tag(tag).is_safety_function is expected

    def test_sis_suffix_form_is_also_accepted(self):
        assert parse_tag("PSHH-401 (SIS)").is_safety_function

    def test_same_loop_groups_controller_and_final_element(self):
        assert parse_tag("LIC-401").same_loop(parse_tag("LV-401"))
        assert not parse_tag("LIC-401").same_loop(parse_tag("LV-408"))

    @pytest.mark.parametrize(
        "text,functions,modifier,description",
        [("LSHH-102", "S", "HH", "level, switch, high-high"),
         ("PSL-205", "S", "L", "pressure, switch, low"),
         ("TSH-310", "S", "H", "temperature, switch, high"),
         ("FQL-416", "Q", "L", "flow, integrate or totalise, low")],
    )
    def test_switch_followed_only_by_a_level_is_a_function(
            self, text, functions, modifier, description):
        # #7985 F1: S, Q and X are also succeeding letters. Read as a variable
        # modifier they left no function letter, so LSHH parsed as
        # "level, safety, high-high" with no switch.
        tag = parse_tag(text)
        assert (tag.variable_modifier, tag.functions, tag.function_modifier) == (
            None, functions, modifier)
        assert tag.describe() == description

    def test_modifier_that_is_not_a_function_letter_stays_a_modifier(self):
        tag = parse_tag("PDHH-101")
        assert (tag.variable_modifier, tag.functions, tag.function_modifier) == ("D", "", "HH")
        # PSV keeps the ISA-5.1 reading: pressure, safety modifier, valve.
        assert parse_tag("PSV-101").variable_modifier == "S"
        assert parse_tag("PSV-101").functions == "V"

    def test_case_and_whitespace_are_normalised(self):
        assert parse_tag("  pdic-1204 ").letters == "PDIC"

    @pytest.mark.parametrize(
        "bad",
        ["P-101",          # no succeeding function letter
         "PDIC1204",       # no separator
         "1AB-101",        # digit as first letter
         "PDIC-",          # no loop number
         "P#C-101"],       # not a letter
    )
    def test_rejects_malformed_tags(self, bad):
        with pytest.raises(TagError):
            parse_tag(bad)


class TestLineNumbers:
    def test_splits_all_five_fields(self):
        line = parse_line_number('12"-PG-1001-A1A-IH')
        assert line == LineNumber(
            raw='12"-PG-1001-A1A-IH', size_in=12.0, service="PG",
            sequence="1001", piping_class="A1A", insulation="IH",
        )
        assert line.is_insulated

    def test_insulation_code_is_optional(self):
        line = parse_line_number('6"-NGL-6003-F1A')
        assert line.insulation is None
        assert not line.is_insulated

    @pytest.mark.parametrize(
        "text,size",
        [('1-1/2"-FG-2001-C1A', 1.5), ('3/4"-VT-9001-A1A', 0.75), ('24"-FL-7002-A1A', 24.0)],
    )
    def test_fractional_and_whole_sizes(self, text, size):
        assert parse_line_number(text).size_in == pytest.approx(size)

    def test_cryogenic_line_carries_a_low_temperature_class(self):
        # 304L cryogenic class with cold conservation — the cold flare header
        # must be a distinct system from the warm carbon-steel one.
        cold = parse_line_number('12"-FLC-7003-S1D-C')
        warm = parse_line_number('24"-FL-7002-A1A')
        assert cold.piping_class != warm.piping_class
        assert cold.service != warm.service

    @pytest.mark.parametrize("bad", ['1/0"-PG-1001-A1A', '1-1/0"-PG-1001-A1A',
                                     '0"-PG-1001-A1A', '0/4"-PG-1001-A1A'])
    def test_rejects_zero_size_and_zero_denominator(self, bad):
        # #7985 F2: a zero denominator raised ZeroDivisionError, not TagError,
        # and a zero size parsed as a 0 in line.
        with pytest.raises(TagError, match="size"):
            parse_line_number(bad)

    @pytest.mark.parametrize("bad", ["12-PG-1001-A1A", '12"-PG-A1A', "PG-1001-A1A"])
    def test_rejects_malformed_line_numbers(self, bad):
        with pytest.raises(TagError):
            parse_line_number(bad)


NOT_TEXT = [float("nan"), None, b"PT-101", 101, True, 1.5j, __import__("numpy").int32(7),
            __import__("datetime").timedelta(1), ["PT-101"]]


@pytest.mark.parametrize("value", NOT_TEXT, ids=lambda v: type(v).__name__)
@pytest.mark.parametrize("parse", [parse_tag, parse_line_number])
def test_non_text_is_refused_with_tag_error(parse, value):
    with pytest.raises(TagError, match="must be text"):
        parse(value)


def test_numpy_text_parses_like_str():
    np = pytest.importorskip("numpy")
    assert parse_tag(np.str_("PT-101")).loop == "101"
    assert parse_line_number(np.str_('2"-PG-1001-A1A')).size_in == 2.0


# Import set of the package (#8505): the package docstring and report section 2
# say it uses the standard library plus NumPy, which digitalmodel.common.validate
# loads for the tag input checks, and no plotting or CAD library.
IMPORT_ROOT = Path(__file__).resolve().parents[2]
PROBE = (
    "import json, sys\n"
    "import digitalmodel.process_diagrams\n"
    "print(json.dumps(sorted({m.split('.')[0] for m in sys.modules})))\n"
)


def loaded_top_level_modules():
    env = dict(os.environ)
    env["PYTHONPATH"] = os.pathsep.join(
        [str(IMPORT_ROOT / "src")] + [p for p in [env.get("PYTHONPATH")] if p])
    out = subprocess.run([sys.executable, "-c", PROBE], check=True,
                         capture_output=True, text=True, cwd=IMPORT_ROOT, env=env)
    return set(json.loads(out.stdout.strip().splitlines()[-1]))


def test_import_loads_numpy_and_no_plotting_or_cad_library():
    loaded = loaded_top_level_modules()
    assert "numpy" in loaded
    assert not loaded & {"matplotlib", "plotly", "cadquery", "OCP", "ezdxf", "pandas"}


def test_docstring_names_numpy():
    assert "Standard library plus NumPy" in process_diagrams.__doc__
    assert "Pure standard library" not in process_diagrams.__doc__


def test_report_section_2_names_numpy():
    html = (IMPORT_ROOT / "docs/reports/modules/process_diagrams/index.html").read_text(encoding="utf-8")
    assert "standard library plus NumPy" in html
    assert "standard library only" not in html


def test_revision_f_names_the_reviewed_commit_truthfully():
    """The newest revision naming the reviewed commit calls it a merge commit only if git shows two parents (#8505)."""
    report = json.loads((IMPORT_ROOT / "docs/reports/modules/process_diagrams/changes.json").read_text(encoding="utf-8"))
    manifest = json.loads((IMPORT_ROOT / "docs/reports/modules/process_diagrams/manifest.json").read_text(encoding="utf-8"))
    sha = manifest["reviewed_source_revision"]
    naming = [item for item in report if sha[:8] in item["change"]]
    assert naming, f"no revision names the reviewed commit {sha[:8]}"
    entry = naming[-1]  # the newest entry that names it, so a later rebind entry is checked, not F
    says_merge = "merge commit of the pull request" in entry["change"]
    try:
        parents = subprocess.run(["git", "-C", str(IMPORT_ROOT), "log", "-1", "--format=%P", sha],
                                 capture_output=True, text=True, check=True).stdout.split()
    except (OSError, subprocess.CalledProcessError) as error:
        pytest.skip(f"reviewed revision not readable from git: {error}")
    assert says_merge == (len(parents) > 1), (sha, parents)


class TestNonTextInputs:
    """#8459: a non-text tag was an AttributeError from ``.strip()``."""

    NON_TEXT = [float("nan"), None, b"PT-101", 101, 1.5]

    @pytest.mark.parametrize("bad", NON_TEXT, ids=repr)
    def test_instrument_tag_refuses_non_text(self, bad):
        with pytest.raises(TagError, match="instrument tag must be text"):
            parse_tag(bad)

    @pytest.mark.parametrize("bad", NON_TEXT, ids=repr)
    def test_line_number_refuses_non_text(self, bad):
        with pytest.raises(TagError, match="line number must be text"):
            parse_line_number(bad)

    def test_numpy_str_is_text(self):
        np = pytest.importorskip("numpy")
        assert parse_tag(np.str_("PT-101")).letters == "PT"
