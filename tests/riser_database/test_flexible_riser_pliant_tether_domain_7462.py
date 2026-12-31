"""Seabed tether and clamp of the pliant-wave row: refusals (#7462 after-merge read).

The bridge (``to_modular_spec`` then ``RiserClumpTypeBuilder``) writes the
clamp clump type with y = ``~`` ("same as the x value", OrcaFlex 11.6 help,
Attachments,Clumps.htm), ``AlignWith: Line axes``, no Offset, and the clamp
attachment at x = y = 0. ``extract_row`` used to drop a clump y value,
another alignment, an Offset and an attachment offset without a word, so the
row-equals-extraction test passed on a wrong row. Each case here edits a copy
of the A01 Pliant wave riser example (or its loaded data, for NumPy types
that YAML cannot hold) and expects a refusal.
"""

from __future__ import annotations

import copy
import datetime
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.riser_database import flexible_riser_cases as frc
from digitalmodel.riser_database.flexible_riser_cases import extract_row

ROOT = Path(__file__).resolve().parents[2]
SOURCE = ROOT / "docs/domains/orcaflex/examples/modular/A01/A01 Pliant wave riser"
LINE = '10" Pliant Simple'
CONN = "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"
ATT = "AttachmentType, Attachmentx, Attachmenty, Attachmentz, AttachmentzRelativeTo"


def _copy_with(tmp_path: Path, name: str, old: str, new: str) -> Path:
    """Copy the example and replace one text block in one include."""
    target = tmp_path / "A01"
    shutil.copytree(SOURCE, target)
    path = target / "includes" / name
    text = path.read_text(encoding="utf-8")
    assert text.count(old) == 1, old
    path.write_text(text.replace(old, new), encoding="utf-8")
    return target


_CLAMP_DRAG = "  DragArea:\n  - 0\n  - ~\n  - 0\n"


@pytest.mark.parametrize("old, new, match", [
    # The review's repro: DragArea [0.2, 0.5, 0.1], Cd [1.2, 0.8, 0.9], Ca [1.0, 0.6, 0.5].
    (_CLAMP_DRAG, "  DragArea:\n  - 0.2\n  - 0.5\n  - 0.1\n", "DragArea with y = ~"),
    ("  Cd:\n  - 0\n  - ~\n  - 0\n", "  Cd:\n  - 1.2\n  - 0.8\n  - 0.9\n", "Cd with y = ~"),
    ("  Ca:\n  - 0\n  - ~\n  - 0\n", "  Ca:\n  - 1.0\n  - 0.6\n  - 0.5\n", "Ca with y = ~"),
    ("  AlignWith: Line axes\n", "  AlignWith: Global axes\n", "Line axes"),
    ("  AlignWith: Line axes\n", "  AlignWith: Line axes\n  Offset: -2.0\n", "no Offset"),
], ids=["drag-area-y", "cd-y", "ca-y", "global-axes", "offset"])
def test_clump_the_bridge_cannot_write_is_refused(tmp_path, old, new, match):
    source = _copy_with(tmp_path, "01_general.yml", old, new)
    with pytest.raises(ValueError, match=match):
        extract_row(source, LINE)


def test_second_clamp_from_end_b_is_refused(tmp_path):
    # 232.5 - 56.5 = 176 m. Losing the second clamp halves the 940.407698 kg mass.
    end = "    - 176\n    - End A\n"
    source = _copy_with(tmp_path, "07_lines.yml", end,
                        end + "  - [Clamp Type, 0.2, 0, 56.5, End B]\n")
    with pytest.raises(ValueError, match="one clump attachment"):
        extract_row(source, LINE)


@pytest.mark.parametrize("name, old, new", [
    ("11_links.yml", "UnstretchedLength: 9.9", "UnstretchedLength: 1:30"),
    ("11_links.yml", "UnstretchedLength: 9.9", "UnstretchedLength: 1_0"),
    ("07_lines.yml", "    - 176\n", "    - 2:56\n"),
])
def test_yaml11_number_spellings_are_refused(tmp_path, name, old, new):
    source = _copy_with(tmp_path, name, old, new)
    with pytest.raises(TypeError, match="real scalar"):
        extract_row(source, LINE)


def test_leading_zero_length_is_decimal(tmp_path):
    source = _copy_with(tmp_path, "11_links.yml", "UnstretchedLength: 9.9", "UnstretchedLength: 010")
    assert extract_row(source, LINE)["tether"]["unstretched_length_m"] == 10.0


def test_duplicate_clump_offset_is_refused(tmp_path):
    source = _copy_with(tmp_path, "01_general.yml", "  AlignWith: Line axes\n",
                        "  AlignWith: Line axes\n  Offset: 2\n  Offset: 0\n")
    with pytest.raises(ValueError, match="duplicate"):
        extract_row(source, LINE)


def test_decimal_line_end_is_inclusive(monkeypatch):
    def edit(d, _):
        sections = _line(d)[frc._SECTIONS]
        sections[0][1], sections[1][1] = 97.1, 64.8
        _arclength(d, 231.9)  # 97.1 + 64.8 + 10 + 3.5 + 3.5 + 53

    assert _extract(monkeypatch, edit)["tether"]["line_arclength_m"] == 231.9


def test_clamp_attachment_offset_is_refused(tmp_path):
    source = _copy_with(tmp_path, "07_lines.yml", "  - - Clamp Type\n    - 0\n",
                        "  - - Clamp Type\n    - 0.2\n")
    with pytest.raises(ValueError, match="x = y = 0"):
        extract_row(source, LINE)


def test_zero_offset_and_y_equal_to_blank_are_accepted(tmp_path):
    source = _copy_with(tmp_path, "01_general.yml", "  AlignWith: Line axes\n",
                        "  AlignWith: Line axes\n  Offset: 0\n")
    assert extract_row(source, LINE)["tether"] == extract_row(SOURCE, LINE)["tether"]


# In-memory edits: each takes the loaded includes and changes one cell.
def _clump(d):
    return d["01_general.yml"]["ClumpTypes"][0]


def _link(d):
    return d["11_links.yml"]["Links"][0]


def _line(d):
    return next(x for x in d["07_lines.yml"]["Lines"] if x["Name"] == LINE)


def _set(getter, key):
    def edit(d, value):
        getter(d)[key] = value
    return edit


def _cell(getter, key, index):
    def edit(d, value):
        getter(d)[key][index] = value
    return edit


def _arclength(d, value):
    _link(d)[CONN][1][3] = value
    _line(d)[ATT][0][3] = value


CELLS = {
    "stiffness": _set(_link, "Stiffness"),
    "unstretched_length": _set(_link, "UnstretchedLength"),
    "anchor_x": lambda d, v: _link(d)[CONN][0].__setitem__(1, v),
    "anchor_z": lambda d, v: _link(d)[CONN][0].__setitem__(3, v),
    "line_x": lambda d, v: _link(d)[CONN][1].__setitem__(1, v),
    "arclength": _arclength,
    "attachment_y": lambda d, v: _line(d)[ATT][0].__setitem__(2, v),
    "clump_mass": _set(_clump, "Mass"),
    "clump_volume": _set(_clump, "Volume"),
    "clump_height": _set(_clump, "Height"),
    "clump_offset": _set(_clump, "Offset"),
    "drag_area_x": _cell(_clump, "DragArea", 0),
    "cd_z": _cell(_clump, "Cd", 2),
    "ca_x": _cell(_clump, "Ca", 0),
}

BAD = [
    (True, TypeError), (np.bool_(False), TypeError), (np.ma.masked, TypeError),
    (float("nan"), ValueError), (None, TypeError), (np.timedelta64(1, "s"), TypeError),
    (datetime.datetime(2026, 1, 1), TypeError), (datetime.timedelta(seconds=1), TypeError),
    (1 + 0j, TypeError), ("1:30", TypeError), ("abc", TypeError), ("1_0", TypeError),
    (" 1", TypeError), ("nan", TypeError), (float("inf"), ValueError),
]


def _extract(monkeypatch, edit=None, value=None):
    real = frc._include
    loaded = {}

    def fake(source_dir, name):
        if name not in loaded:
            loaded[name] = copy.deepcopy(real(source_dir, name))
        return loaded[name]

    for name in ("01_general.yml", "07_lines.yml", "11_links.yml"):
        loaded[name] = copy.deepcopy(real(SOURCE, name))
    if edit is not None:
        edit(loaded, value)
    monkeypatch.setattr(frc, "_include", fake)
    return extract_row(SOURCE, LINE)


@pytest.mark.parametrize("cell", sorted(CELLS))
@pytest.mark.parametrize("value, error", BAD, ids=[repr(v) for v, _ in BAD])
def test_every_tether_and_clamp_cell_refuses_a_non_number(monkeypatch, cell, value, error):
    with pytest.raises(error):
        _extract(monkeypatch, CELLS[cell], value)


@pytest.mark.parametrize("cell, value", [
    ("stiffness", 0.0), ("stiffness", -1.0), ("unstretched_length", 0.0),
    ("clump_volume", 0.0), ("clump_height", 0.0), ("clump_mass", -1.0),
    ("drag_area_x", -0.1), ("cd_z", -0.1), ("ca_x", -0.1),
    ("anchor_z", -5.0),  # an anchor below the seabed
    ("arclength", 300.0),  # beyond the 232.5 m line
    ("arclength", -1.0),
])
def test_out_of_domain_values_are_refused(monkeypatch, cell, value):
    with pytest.raises(ValueError, match="must be"):
        _extract(monkeypatch, CELLS[cell], value)


@pytest.mark.parametrize("edit, match", [
    (lambda d, v: _clump(d).pop("Cd"), "three clump Cd cells"),
    (lambda d, v: _clump(d).pop("AlignWith"), "Line axes"),
    (lambda d, v: _clump(d).__setitem__("Foo", 1), "does not read clump fields"),
    (lambda d, v: _clump(d)["DragArea"].pop(), "three clump DragArea cells"),
    (lambda d, v: _clump(d).pop("Mass"), "real scalar"),
    (lambda d, v: _link(d).pop("Stiffness"), "real scalar"),
    (lambda d, v: d["01_general.yml"].pop("ClumpTypes"), "ClumpTypes list"),
    (lambda d, v: d["11_links.yml"].pop("Links"), "Links list"),
    (lambda d, v: d.__setitem__("11_links.yml", None), "Links list"),
    (lambda d, v: _link(d).pop(CONN), "column on every link"),
    (lambda d, v: _link(d)[CONN][0].append("Seabed"), "blank zRelativeTo"),
    (lambda d, v: _link(d).__setitem__("ReleaseStage", 1), "blank ReleaseStage"),
], ids=["no-cd", "no-align", "extra-field", "short-drag-area", "no-mass", "no-stiffness",
        "no-clump-types", "no-links", "empty-links-file", "no-connection-column",
        "anchor-z-relative", "release-stage"])
def test_missing_or_extra_fields_are_refused(monkeypatch, edit, match):
    with pytest.raises((ValueError, TypeError), match=match):
        _extract(monkeypatch, edit)


def test_numpy_numbers_and_yaml12_text_are_read_as_numbers(monkeypatch):
    base = _extract(monkeypatch)["tether"]

    def edit(d, _):
        _link(d)["Stiffness"] = np.int64(367000)
        _link(d)["UnstretchedLength"] = "9.9"
        _link(d)[CONN][0][1:4] = [np.int32(-116), np.int64(0), np.float64(1.0)]
        _line(d)[ATT][0][3] = np.int64(176)
        _clump(d)["Mass"] = np.float64(0.470203849)
        _clump(d)["DragArea"][0] = np.int64(0)
        _clump(d)["Offset"] = np.int64(0)

    got = _extract(monkeypatch, edit)["tether"]
    # 367000 kN x 1000 = 3.67e8 N; the source text 367.00000000000006e3 gives the same to 1e-15.
    assert got["axial_stiffness_n"] == pytest.approx(3.67e8, rel=1e-15)
    assert got["anchor_position_m"] == [-116.0, 0.0, 1.0]
    assert got["unstretched_length_m"] == 9.9
    assert got["clamp"] == base["clamp"]
    assert all(type(v) is float for v in got["anchor_position_m"])
    assert type(got["axial_stiffness_n"]) is float


def test_source_stiffness_text_is_read_as_its_number():
    # PyYAML loads 367.00000000000006e3 (no exponent sign) as text; OrcaFlex reads 367e3 kN.
    raw = yaml.safe_load((SOURCE / "includes" / "11_links.yml").read_text())
    assert raw["Links"][0]["Stiffness"] == "367.00000000000006e3"
    assert extract_row(SOURCE, LINE)["tether"]["axial_stiffness_n"] == pytest.approx(3.67e8)
