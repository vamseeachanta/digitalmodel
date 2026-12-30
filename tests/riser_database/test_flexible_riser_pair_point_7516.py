"""Catalogue pairs must share buoy-frame x and y (#7516 after-merge read).

Source: the converted public OrcaFlex examples held in
docs/domains/orcaflex/examples/modular/: A02 Steep S and A02 Pliant S
(07_lines.yml: '10" upper/lower East', '10" upper/lower West',
'Umb upper/lower' on 6D buoy 'Arch'), A01 Pliant wave riser
('10" Pliant Detailed Up/Dn' on 'Clamp') and A02 Lazy S detailed
('10" up N', '10" down N' on 'Arch').
"""

from __future__ import annotations

import datetime
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.common import validate
from digitalmodel.riser_database import flexible_riser_cases as cases
from digitalmodel.riser_database.flexible_riser_cases import extract_row

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "docs/domains/orcaflex/examples/modular"
LAZY = EXAMPLES / "A02/A02 Lazy S detailed"
STEEP = EXAMPLES / "A02/A02 Steep S"
PLIANT = EXAMPLES / "A02/A02 Pliant S"


@pytest.mark.parametrize("source", [STEEP, PLIANT], ids=["steep", "pliant"])
@pytest.mark.parametrize("upper, lower", [
    ('10" upper East', '10" lower West'),   # (0, -2) against (0, 2): 4 m apart
    ('10" upper West', '10" lower East'),   # (0, 2) against (0, -2)
    ('Umb upper', '10" lower East'),        # (0, 0) against (0, -2): 2 m apart
    ('10" upper East', 'Umb lower'),        # (0, -2) against (0, 0)
])
def test_lower_line_from_another_point_on_the_buoy_is_refused(source, upper, lower):
    with pytest.raises(ValueError, match="unsupported connection geometry"):
        extract_row(source, upper, lower_line_name=lower)


@pytest.mark.parametrize("source, upper, lower, z_gap", [
    (STEEP, '10" upper East', '10" lower East', 0.0),
    (STEEP, '10" upper West', '10" lower West', 0.051),  # z 0.178 against 0.127
    (STEEP, 'Umb upper', 'Umb lower', 0.051),            # z 0.127 against 0.178
    (PLIANT, '10" upper East', '10" lower East', 0.0),
    (PLIANT, '10" upper West', '10" lower West', 0.0),
    (PLIANT, 'Umb upper', 'Umb lower', 0.0),
    # x, y differ by 5.3e-17 m (export rounding); z by 1.0 m (spar top, bottom).
    (EXAMPLES / "A01/A01 Pliant wave riser", '10" Pliant Detailed Up',
     '10" Pliant Detailed Dn', 1.0),
])
def test_true_pairs_meet_at_one_buoy_frame_x_y(source, upper, lower, z_gap):
    row = extract_row(source, upper, lower_line_name=lower)
    up = row["end_b"]["position_m"]
    down = row["lower_line"]["end_a"]["position_on_buoy_m"]
    assert max(abs(up[0] - down[0]), abs(up[1] - down[1])) < 1e-15
    assert abs(up[2] - down[2]) == pytest.approx(z_gap, abs=1e-9)


def test_a02_converted_line_order_matches_original():
    for source in (LAZY, STEEP):
        path = EXAMPLES.parent / "raw/A02" / f"{source.name}.yml"
        original = yaml.safe_load(path.read_text(encoding="utf-8"))["Lines"]
        lines = cases._include(source, "07_lines.yml")["Lines"]
        assert [line["Name"] for line in lines] == [line["Name"] for line in original]
        if source == STEEP:
            # The unnamed-line regression removes the last Steep S name.
            assert lines[-1]["Name"] == '10" lower West'


def test_lazy_s_detailed_north_set_connections():
    groups = cases._include(LAZY, "01_general.yml")["Groups"]["Structure"]
    assert groups['10" N set'] == "Risers and umbilicals"
    members = {name for name, group in groups.items() if group == '10" N set'}
    assert members == {'10" up N', '10" down N'}

    lines = cases._include(LAZY, "07_lines.yml")["Lines"]
    upper, lower = lines[0], lines[4]
    assert (upper["Name"], lower["Name"]) == ('10" up N', '10" down N')
    end_b = upper[cases._CONNECTION][1]
    end_a = lower[cases._CONNECTION][0]
    assert end_b[0] == end_a[0] == "Arch"
    # Finite arch-frame coordinates in metres, allowing for export rounding.
    assert validate.finite_values("End B", end_b[1:4]) == pytest.approx([-0.5, -3, 0.19], abs=1e-12)
    assert validate.finite_values("End A", end_a[1:4]) == pytest.approx([0.5, -3, 0.19], abs=1e-12)


def test_lazy_s_detailed_gutter_pair_is_refused():
    # 01_general.yml groups both lines in 10" N set. Their arch connections
    # are 1 m apart along the gutter, outside the catalogue geometry.
    with pytest.raises(ValueError, match="unsupported connection geometry"):
        extract_row(EXAMPLES / "A02/A02 Lazy S detailed", '10" up N',
                    lower_line_name='10" down N')


BAD_TEXT = [True, np.True_, 1, np.int64(1), np.timedelta64(1, "s"), float("nan"),
            np.float64("nan"), 1 + 0j, datetime.datetime(2026, 1, 1),
            datetime.timedelta(seconds=1), b'10" lower East', np.ma.masked,
            ['10" lower East']]


@pytest.mark.parametrize("value", BAD_TEXT, ids=repr)
def test_lower_line_name_must_be_text(value):
    with pytest.raises(TypeError, match="lower_line_name must be text"):
        extract_row(STEEP, '10" upper East', lower_line_name=value)


@pytest.mark.parametrize("value", BAD_TEXT + [None], ids=repr)
def test_line_name_must_be_text(value):
    with pytest.raises(TypeError, match="line_name must be text"):
        extract_row(STEEP, value)


@pytest.mark.parametrize("value", [None, True, np.int64(1), float("nan"), b"dir"], ids=repr)
def test_source_dir_must_be_a_path(value):
    with pytest.raises(TypeError, match="source_dir must be text"):
        extract_row(value, '10" upper East', lower_line_name='10" lower East')


@pytest.mark.parametrize("name", ["", "   "])
def test_empty_names_are_refused(name):
    with pytest.raises(ValueError, match="must not be empty"):
        extract_row(STEEP, '10" upper East', lower_line_name=name)
    with pytest.raises(ValueError, match="must not be empty"):
        extract_row(STEEP, name)


@pytest.mark.parametrize("move_first", [False, True])
def test_unrelated_unnamed_line_does_not_hide_east_pair(monkeypatch, move_first):
    original = cases._include

    def patched(source_dir, name):
        data = original(source_dir, name)
        if name == "07_lines.yml":
            lines = data["Lines"]
            removed = lines[-1].pop("Name")
            assert removed == '10" lower West'
            if move_first:
                lines.insert(0, lines.pop())
        return data

    monkeypatch.setattr(cases, "_include", patched)
    row = extract_row(STEEP, '10" upper East', lower_line_name='10" lower East')
    assert row["lower_line"]["line_name"] == '10" lower East'
    with pytest.raises(ValueError, match="no line named"):
        extract_row(STEEP, '10" upper East', lower_line_name='10" lower West')


def test_unknown_lower_line_is_a_value_error():
    with pytest.raises(ValueError, match="no line named 'missing'"):
        extract_row(STEEP, '10" upper East', lower_line_name="missing")


def test_null_end_a_cannot_select_an_unnamed_vessel(monkeypatch):
    original = cases._include
    upper, lower = '10" upper East', '10" lower East'
    expected = extract_row(STEEP, upper, lower_line_name=lower)
    lines = original(STEEP, "07_lines.yml")
    vessels = original(STEEP, "06_vessels.yml")
    vessels["Vessels"].insert(0, {"InitialPosition": [150, 30, 0], "Orientation": [0, 0, 90]})

    def patched(source_dir, name):
        if name == "06_vessels.yml":
            return vessels
        if name == "07_lines.yml":
            return lines
        return original(source_dir, name)

    monkeypatch.setattr(cases, "_include", patched)
    assert extract_row(STEEP, upper, lower_line_name=lower) == expected
    line = next(item for item in lines["Lines"] if item["Name"] == upper)
    line[cases._CONNECTION][0][0] = None  # YAML ~
    with pytest.raises(ValueError, match="name"):
        extract_row(STEEP, upper, lower_line_name=lower)


@pytest.mark.parametrize("name", BAD_TEXT + [None, "", "  ", np.int32(1),
                                            np.datetime64("2026-01-01")], ids=repr)
def test_invalid_reference_cannot_match_an_equally_invalid_name(name):
    with pytest.raises(ValueError, match="name"):
        cases._named([{"Name": name}], name)


def test_missing_name_column_is_a_lookup_error():
    with pytest.raises(ValueError, match="FPSO"):
        cases._named([{}, {}], "FPSO")


@pytest.mark.parametrize("items", [None, "FPSO", [np.ma.masked], [None], {"Name": "FPSO"}])
def test_named_requires_a_list_of_records(items):
    with pytest.raises(TypeError, match="items"):
        cases._named(items, "FPSO")


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), "1:30", True, None, 1 + 2j],
                         ids=repr)
def test_connection_point_must_be_finite(monkeypatch, bad):
    original = cases._include

    def patched(source_dir, name):
        data = original(source_dir, name)
        if name == "07_lines.yml":
            lower = next(item for item in data["Lines"] if item["Name"] == '10" lower East')
            lower[cases._CONNECTION][0][1] = bad
        return data

    monkeypatch.setattr(cases, "_include", patched)
    with pytest.raises((TypeError, ValueError), match="x, y of"):
        extract_row(STEEP, '10" upper East', lower_line_name='10" lower East')
