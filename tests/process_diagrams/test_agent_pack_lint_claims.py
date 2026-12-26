"""The public agent pack states what Sheet.lint does after F4 (#8197).

process_diagrams is not in tests/docs/test_routed_pack_functions.py, so this
file is the only check that the pack's lint statements follow the code.
"""

from pathlib import Path

from digitalmodel.process_diagrams import Sheet, TitleBlock

PACK = (Path(__file__).resolve().parents[2]
        / "src/digitalmodel/process_diagrams/docs/agent-pack.md")


def _pack():
    return PACK.read_text(encoding="utf-8")


def test_lint_really_keys_case_variants_together():
    sheet = Sheet(width=800, height=600,
                  title_block=TitleBlock(drawing_number="X-1", title="LINT"))
    sheet.add_instrument(100, 100, "LIC-101", kind="bpcs")
    sheet.add_instrument(300, 100, "lic-101", kind="bpcs")
    assert sheet.lint() == ["tag LIC-101 is used 2 times"]


def test_pack_does_not_state_the_old_raw_spelling_key():
    text = _pack()
    assert "exact raw duplicate tags only" not in text
    assert "keys by raw spelling" not in text
    assert "case variants," not in text


def test_pack_states_the_parsed_letters_and_loop_key_and_s08_fixed():
    text = _pack()
    assert "duplicate tags keyed on parsed letters and loop" in text
    s08 = next(line for line in text.splitlines() if line.startswith("| S08 |"))
    assert "Fixed by F4 (#8197)" in s08
    assert s08.rstrip().endswith("| fixed (#8197) |")
