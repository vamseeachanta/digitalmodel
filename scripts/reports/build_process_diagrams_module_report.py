# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the process_diagrams module report (#7985) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed standard text or table is used.
"""
import dataclasses
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/process_diagrams"
SPEC = kit.ReportSpec(
    slug="process_diagrams",
    title="Process diagrams (P&ID) module report",
    subtitle="ISA-5.1 tag and line-number grammar, pipe-run geometry, sheet lint and the connected-sheet check",
    package=PACKAGE,
    reviewed_revision="850cc4dd8a73bcb3ed2842541c41128568ff534f",
    builder="scripts/reports/build_process_diagrams_module_report.py",
    report_test="tests/reporting/test_process_diagrams_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in
             ("__init__", "tags", "geometry", "check", "sheet", "symbols")],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7985: public API inventory, a synthetic tag, line-number, "
              "pipe-run, connected-sheet and sheet-lint example checked against hand derivations, "
              "fixes F1 (S, Q or X before a bare function modifier is the function letter) and F2 "
              "(zero line size and zero denominator refused with TagError), open findings F3 to F5."},
             {"revision": "B", "date": "2026-12-26", "change":
              "Rebinds the reviewed source revision to main commit 640d3625 (the merge of "
              "#8006), which holds the bound bytes. Revision A named branch commit 81e74a4d, "
              "which the squash merge dropped, so the reviewed-revision test failed on main "
              "(#8189). No reported value changes."},
             {"revision": "C", "date": "2026-12-26", "change":
              "Fix F4 (#8197): Sheet.lint counts a repeated tag by parsed letters and loop, so case "
              "and the (SIS) suffix no longer hide it; H6 lint updated; open findings F3 and F5."},
             {"revision": "D", "date": "2026-12-26", "change":
              "Binds revision C to main commit 02865036 (the merge of #8203), which holds "
              "the same reviewed sources as branch commit e656e188. No reported value changes."},
             {"revision": "E", "date": "2026-12-26", "change":
              "Records inline SVG output and input checks for marker IDs and control valves "
              "and flags blank fail actions and collapsed valve edges (#6324). The worked results are unchanged."},
             {"revision": "F", "date": "2026-12-26", "change":
              "Binds revision E to main commit 2a58a10a (the merge of #6324), which holds "
              "the bound bytes. Revision E named commit 2c7eaf5c, which is not on main, so the "
              "reviewed-revision test failed on main (#8905). No reported value changes."},
             {"revision": "G", "date": "2026-12-27", "change":
              "Distinguish HH/LL thresholds from trip logic and validate sheet dimensions and zone counts."},
             {"revision": "H", "date": "2026-12-28", "change":
              "Pin the reviewed package on main and record the shared validator used to rebuild it. Worked values are unchanged."},
             {"revision": "I", "date": "2026-12-29", "change":
              "Fix #8459: parse_tag and parse_line_number refuse a non-text input (None, NaN, bytes, "
              "numbers) with TagError instead of AttributeError, and check_sheet reports a non-text "
              "item tag or index entry as invalid-tag. Binds branch commit 4ba15edf, to be rebound "
              "to its main merge. Worked values are unchanged."},
             {"revision": "J", "date": "2026-12-29", "change":
              "Bind revision I to its squash commit 8d0064e4 on main. Worked values are unchanged."},
              {"revision": "K", "date": "2026-12-30", "change":
               "Fixes F5 (#8198): the instrument bubble is drawn from the parsed tag, letter "
               "block on top and loop number alone below, both upper case, so a (SIS) suffix "
               "is no longer drawn on the loop line. Section 2 now says the package loads NumPy "
               "on import. Binds branch commit c811e761, which holds the merged "
               "sheet.py and __init__.py bytes, to be rebound to its main merge."},
              {"revision": "L", "date": "2026-12-30", "change":
               "Pin the reviewed sources to 850cc4dd on main. Package bytes and worked results are unchanged."}],
    readme_intro=("inventories the public tag, line-number, geometry, check and sheet API of\n"
                  "`src/digitalmodel/process_diagrams`, works one synthetic example against\n"
                  "hand derivations and records fixes F1, F2, F4 and F5, the refusal of non-text tags (#8459)\n"
                  "and open finding F3. All inputs\n"
                  "are synthetic; agreement of the letter tables and symbols with ISA-5.1-2009 is `NOT_EVALUATED`."),
    inventory_modules=[],
)
# Synthetic inputs, chosen so every expected value follows from the grammar by hand.
INPUTS = {
    "tags": ["PDIC-1204", "LSHH-102", "PSV-101", "PZHH-401", "FQI-416"],
    "line_numbers": ['12"-PG-1001-A1A-IH', '1-1/2"-FG-2001-C1A', '3/4"-VT-9001-A1A'],
    "refused_line_numbers": ['0"-PG-1001-A1A', '1/0"-PG-1001-A1A'],
    "runs": {"one_hop": [0, 100, 50, [40]], "two_hops": [0, 100, 50, [40, 70]],
             "reversed": [100, 0, 50, [40]], "endpoint": [0, 100, 50, [100]],
             "near_start_F3": [0, 100, 50, [3]], "close_pair_F3": [0, 100, 50, [40, 45]]},
    "polyline": [[0, 0], [30, 0], [30, 40], [60, 80]],
    "check": {
        "lines": {"L1": '6"-PG-1001-A1A', "L2": '6"-PG-1002-B1A',
                  "L3": '4"-PG-1003-A1A', "L4": '6"-PG-1004-B1A'},
        "items": {"V1": ["valve", "LV-101", 6.0], "I1": ["instrument", "LIC-101", None],
                  "V2": ["valve", "FV-102", 6.0], "I2": ["instrument", "LIC-101", None]},
        "connections": [["L1", "V1", False], ["V1", "L2", False], ["L3", "V2", False],
                        ["V2", "L4", True]],
        "index": ["LIC-101", "LV-101", "PT-103"],
    },
    "sheet": {"instruments": ["LIC-101", "lic-101", "PZHH-102 (SIS)", "PZHH-102"],
              "valve_without_fail": "LV-101"},
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.process_diagrams import (
        Sheet, TagError, TitleBlock, horizontal, parse_line_number, parse_tag, vertical,
    )
    from digitalmodel.process_diagrams.check import Connection, Item, check_sheet
    from digitalmodel.process_diagrams.geometry import run_length

    tags = {}
    for text in INPUTS["tags"]:
        tag = parse_tag(text)
        tags[text] = {"variable": tag.variable, "variable_modifier": tag.variable_modifier,
                      "functions": tag.functions, "function_modifier": tag.function_modifier,
                      "loop": tag.loop, "safety": tag.is_safety_function, "hh_ll": tag.has_hh_ll,
                      "describe": tag.describe()}
    lines = {}
    for text in INPUTS["line_numbers"]:
        line = parse_line_number(text)
        lines[text] = {"size_in": line.size_in, "service": line.service, "sequence": line.sequence,
                       "piping_class": line.piping_class, "insulation": line.insulation}
    refused = {}
    for text in INPUTS["refused_line_numbers"]:
        try:
            parse_line_number(text)
            refused[text] = "accepted"
        except TagError as error:
            refused[text] = f"TagError: {error}"
    runs = {name: horizontal(*args) for name, args in INPUTS["runs"].items()}
    runs["vertical_one_hop"] = vertical(0, 100, 50, [40])
    c = INPUTS["check"]
    findings = check_sheet(
        c["lines"], {name: Item(kind, tag, size) for name, (kind, tag, size) in c["items"].items()},
        [Connection(a, b, spec_break=brk) for a, b, brk in c["connections"]], c["index"])
    sheet = Sheet(800, 600, TitleBlock(drawing_number="PID-1001", title="SYNTHETIC"))
    for text in INPUTS["sheet"]["instruments"]:
        sheet.add_instrument(300, 200, text, kind="bpcs")
    sheet.add_control_valve(300, 300, INPUTS["sheet"]["valve_without_fail"], fail=None)
    svg = sheet.render()
    return kit.canonical({
        "inputs": INPUTS,
        "tags": tags,
        "line_numbers": lines,
        "refused_line_numbers": refused,
        "runs": runs,
        "run_length": run_length([tuple(p) for p in INPUTS["polyline"]]),
        "check_findings": [[f.rule_id, f.item] for f in findings],
        "sheet": {"lint": sheet.lint(), "loops": sheet.loops(),
                  "svg_starts_with_svg": svg.startswith("<svg"),
                  "suffix_drawn_on_loop_line_F5": ">102 (SIS)<" in svg},
    })


def sections(data):
    """The ten section bodies."""
    t, ln, runs = data["tags"], data["line_numbers"], data["runs"]
    tag_rows = [(f"<code>{kit.html.escape(k)}</code>", v["variable"], v["variable_modifier"] or "–",
                 v["functions"] or "–", v["function_modifier"] or "–",
                 "yes" if v["safety"] else "no", "yes" if v["hh_ll"] else "no",
                 kit.html.escape(v["describe"])) for k, v in t.items()]
    line_rows = [(f"<code>{kit.html.escape(k)}</code>", f'{v["size_in"]:.3f}', v["service"],
                  v["sequence"], v["piping_class"], v["insulation"] or "–") for k, v in ln.items()]
    run_rows = [(kit.html.escape(name), f"<code>{kit.html.escape(path)}</code>")
                for name, path in runs.items()]
    finding_rows = [(kit.html.escape(rule), kit.html.escape(item)) for rule, item in data["check_findings"]]
    numbers = kit.number_rows([
        ("Size of 1-1/2\" line", ln['1-1/2"-FG-2001-C1A']["size_in"], "in", "[T, H2]"),
        ("Size of 3/4\" line", ln['3/4"-VT-9001-A1A']["size_in"], "in", "[T, H2]"),
        ("Size of 12\" line", ln['12"-PG-1001-A1A-IH']["size_in"], "in", "[T, H2]"),
        ("Polyline run length", data["run_length"], "user units", "[G, H4]"),
        ("Connected-sheet findings", len(data["check_findings"]), "count", "[C, H5]"),
        ("Sheet lint problems", len(data["sheet"]["lint"]), "count", "[S, H6]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("tags", "tag text → Tag (letters, loop, safety, HH/LL); line-number text → LineNumber (size in inches)"),
        ("geometry", "SVG user units, y down → SVG path data; run length in user units"),
        ("check", "line numbers, items (size in inches), connections, index → Finding list"),
        ("sheet", "sheet size in user units, title block, fragments → SVG text and lint strings"),
        ("symbols", "position and size in user units → SVG fragments"),
    ])
    return [
        "<p>The public functions of <code>process_diagrams</code> reproduce the hand derivation of every value in this report: five instrument tags split into letters and loop [H1], three line numbers with sizes 12.000, 1.500 and 0.750 in [H2], six pipe runs with line-crossing hops [H3], a polyline length of 120.000 user units [H4], six connected-sheet findings [H5] and the sheet lint [H6]. Four defects are fixed: F1, <code>parse_tag</code> read <code>LSHH-102</code> as level, safety, high-high with no switch; F2, <code>parse_line_number</code> accepted a zero size and raised <code>ZeroDivisionError</code> on a zero denominator; F4, <code>Sheet.lint</code> missed a repeated tag that differed by case or the (SIS) suffix; F5, <code>Sheet.add_instrument</code> drew the raw tag text in the bubble. Finding F3 is open. Agreement of the letter tables and symbols with ISA-5.1-2009 is NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The package builds P&amp;ID sheets as inline SVG fragments; it loads NumPy on import, through the coordinate check in <code>sheet.py</code>. The shared validators require positive finite sheet dimensions and nonnegative integer zone counts, with at most eight rows. Report scope is the tag and line-number grammar, the pipe-run geometry, the connected-sheet check and the sheet scaffold. The symbol primitives in <code>symbols.py</code> are inventoried but their drawn geometry is not compared with the standard's figures.</p>{inventory}",
        "<p>All inputs are synthetic. Tags and line numbers follow the formats in the package docstrings; the connected sheet has four lines, two valves and two instruments chosen so each check rule fires once or not at all.</p>"
        + kit.table(["Input", "Value", "Basis"], [
            ("Instrument tags", "PDIC-1204, LSHH-102, PSV-101, PZHH-401, FQI-416", "Synthetic"),
            ("Line numbers", "12\"-PG-1001-A1A-IH, 1-1/2\"-FG-2001-C1A, 3/4\"-VT-9001-A1A", "Synthetic"),
            ("Refused line numbers (F2)", "0\"-PG-1001-A1A, 1/0\"-PG-1001-A1A", "Synthetic"),
            ("Horizontal runs", "x from 0 to 100 (or 100 to 0) at y = 50; crossings 40; 40 and 70; 100; 3; 40 and 45", "Synthetic"),
            ("Polyline", "(0, 0), (30, 0), (30, 40), (60, 80)", "Synthetic"),
            ("Connected sheet", "L1 6\" PG A1A – V1 (LV-101, 6\") – L2 6\" PG B1A; L3 4\" PG A1A – V2 (FV-102, 6\") – L4 6\" PG B1A with a marked spec break; I1 and I2 both LIC-101; index LIC-101, LV-101, PT-103", "Synthetic"),
            ("Sheet", "bubbles LIC-101, lic-101, PZHH-102 (SIS), PZHH-102; control valve LV-101 with no fail action", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[T] A tag is a first letter, an optional variable modifier, succeeding letters, an optional function modifier (HH, LL, H or L, longest first) and the loop number. Z in second position is the safety-system modifier. Another modifier letter is a modifier only when letters follow it; after F1 a letter that is also a succeeding letter (S, Q, X) and is followed only by a function modifier is the function. A line number is size\"-service-sequence-class[-insulation]; the size is whole, a fraction or whole-fraction, and must be positive after F2. [G] A run jumps each crossing strictly inside it with a semicircle of radius 7 (from x − 7 to x + 7 in the direction of travel); a crossing at an endpoint is a connection. The run length is the sum of segment lengths. [C] The check compares tags (letters and loop) with the index, groups loops by role, compares a line's size with each valve or inline item it joins, and compares service and class across direct joins and across the unmarked ports of one device. [S] The sheet lint reports control valves with no fail action and a tag (letters and loop, as in the check) used more than once.</p>",
        "<p>[H1] HH and LL mark thresholds. Automatic trip action is not established without documented control logic. PDIC-1204: P first, D is a modifier (IC follows), functions IC, no function modifier. LSHH-102: S followed only by HH, so S is the function (F1). PSV-101: S followed by V is the safety modifier, function V. PZHH-401 identifies a safety-system high-high threshold (Z and HH). Automatic trip action remains unknown until the control logic is checked. FQI-416: Q followed by I is the modifier.</p>"
        + kit.table(["Tag", "First", "Modifier", "Functions", "Function modifier", "Safety", "HH/LL", "Description"],
                    tag_rows, "Table 5.1. Parsed tags.")
        + "<p>[H2] 1-1/2 = 1 + 1/2 = 1.500 in; 3/4 = 0.750 in; 12 = 12.000 in. Zero size and the denominator 0 are refused with TagError (F2).</p>"
        + kit.table(["Line number", "Size (in)", "Service", "Sequence", "Class", "Insulation"],
                    line_rows, "Table 5.2. Parsed line numbers.")
        + "<p>[H3] One hop at 40: lines to 33, an arc to 47, a line to 100. Two hops add an arc from 63 to 77. A reversed run steps −7, so the arc goes from 47 to 33. A crossing at 100 is the endpoint: no hop. A crossing at 3 starts the hop at −4, behind the run's start, and crossings at 40 and 45 send the path back from 47 to 38 (F3).</p>"
        + kit.table(["Run", "Path data"], run_rows, "Table 5.3. Pipe-run path data.")
        + "<p>[H4] 30 + 40 + √(30² + 40²) = 30 + 40 + 50 = 120 user units.</p>"
        "<p>[H5] FV-102 is not in the index; I2 repeats LIC-101; PT-103 is in the index but not on the sheet; loop 102 has a final element (FV) and no controller; L3 is 4 in and V2 is 6 in with no reducer; L1 (A1A) and L2 (B1A) meet across V1 with no marked spec break. The marked break between V2 and L4 gives no finding. Loop 101 has LIC and LV, so it is complete.</p>"
        + kit.table(["Rule", "Item"], finding_rows, "Table 5.4. Connected-sheet findings in the order returned.")
        + "<p>[H6] The lint reports LV-101 with no fail action, LIC-101 used 2 times (LIC-101 and lic-101) and PZHH-102 used 2 times (PZHH-102 (SIS) and PZHH-102), after F4.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run of the public functions with H1 to H6, written as literals in the test. A negative control regenerates a consistent report with a wrong line size and requires the hand checks to fail. Two clean builds must give identical bytes, equal to the committed files, and every manifest digest is read back. The module tests <code>tests/process_diagrams/</code> hold the regression tests of F1, F2, F4 and F5.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed). <code>parse_tag</code> took S, Q or X after the first letter as the variable modifier whenever two letters followed, even when they were only a function modifier. LSHH-102, PSL-205 and TSH-310 therefore parsed with no function letter and described as \"safety\" rather than \"switch\". Such a letter is now the function; PSV-101 and FQI-416 keep their modifier reading and PDHH-101 keeps D as the modifier because D is not a succeeding letter.</p>"
        "<p>F2 (fixed). <code>parse_line_number</code> returned a 0 in line for 0\" and raised <code>ZeroDivisionError</code>, not <code>TagError</code>, for 1/0\"; the connected-sheet check had to catch it separately. Both now raise <code>TagError</code>.</p>"
        "<p>F3 (open). <code>horizontal</code> and <code>vertical</code> draw a hop within 7 units of an endpoint, or two hops closer than 14 units, so the path runs behind its start or doubles back. A refusal or merge of such crossings is a drafting decision for the owner of the sheet style.</p>"
        "<p>F4 (fixed). <code>Sheet.lint</code> counted duplicates by raw tag text, so case and the (SIS) suffix hid a repeated tag that <code>check_sheet</code> reports. The lint now keys on the parsed letters and loop, as <code>check_sheet</code> does.</p>"
        "<p>F5 (fixed, #8198). <code>Sheet.add_instrument</code> split the raw text at the first hyphen, so the bubble's loop line read \"102 (SIS)\" and lower-case input was drawn in lower case. The bubble now carries the parsed letter block and loop number in upper case; the (SIS) suffix stays on the recorded tag.</p>"
        "<p>NOT_EVALUATED: the letter tables and bubble, valve and signal symbols against ISA-5.1-2009 (licensed standard, not checked for this report); project legend conventions; rendering in a browser; the hazard review and relief study that the NOT FOR CONSTRUCTION stamp refers to.</p>",
        "<p>F3 should get an issue with a failing test before a fix. Comparing the letter tables with ISA-5.1-2009 needs the standard; until then the tables are the package's reading, and a project legend sheet governs. A rendering test that parses the SVG with an XML parser would close part of the symbol gap without the standard.</p>",
        f"<ul><li>[T] {kit.source_link(PACKAGE + '/tags.py')}: tag and line-number grammar.</li>"
        f"<li>[G] {kit.source_link(PACKAGE + '/geometry.py')}: pipe runs, hops and run length.</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/check.py')}: connected-sheet check.</li>"
        f"<li>[S] {kit.source_link(PACKAGE + '/sheet.py')}: sheet scaffold, lint and loops.</li>"
        f"<li>[Y] {kit.source_link(PACKAGE + '/symbols.py')}: symbol primitives (inventory only).</li>"
        "<li>ANSI/ISA-5.1-2009, Instrumentation Symbols and Identification: named by the package; not read for this report.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H6]: hand derivations in section 5.</li></ul>"
        "<h3>Continual improvement</h3><p>Check trip actions against approved cause-and-effect charts when they become available.</p>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    # The shared validator is a build dependency outside the reviewed package.
    build_spec = dataclasses.replace(SPEC, sources=[*SPEC.sources, "src/digitalmodel/common/validate.py"])
    kit.build(build_spec, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
