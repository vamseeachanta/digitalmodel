"""L02 OC4 semi-sub fixture manifest, parity and extractor-invariant tests.

Solver-free: the committed ``.xlsx`` is read with openpyxl. The ``.owr`` is
binary and needs OrcFxAPI to open, so content parity against it runs only when
OrcFxAPI is importable; file-level pairing checks always run.

Set ``UPDATE_L02_GOLDEN=1`` to rewrite the golden summary after an intended
fixture change.
"""
from __future__ import annotations

import json
import os
import re
from pathlib import Path

import numpy as np
import pytest

openpyxl = pytest.importorskip("openpyxl")

FIXTURES = Path(__file__).resolve().parents[2] / "fixtures" / "solver"
XLSX = FIXTURES / "L02_OC4_semi_sub.xlsx"
OWR = FIXTURES / "L02_OC4_semi_sub.owr"
GOLDEN = Path(__file__).parent / "fixtures" / "golden" / "L02_OC4_semi_sub_summary.json"

DOFS = ["Surge", "Sway", "Heave", "Roll", "Pitch", "Yaw"]
SHEETS = ["Summary", "RAOs", "AddedMass", "Damping", "Discretization"]
N_FREQ = 32
HEADINGS = [0.0, 22.5, 45.0, 67.5, 90.0, 112.5, 135.0, 157.5, 180.0]
FREQ_HEAD = ["Frequency (rad/s)", "Period (s)"]
MATRIX_HEAD = [f"{i}_{j}" for i in DOFS for j in DOFS]
RAO_HEAD = [
    f"{d}_{k}_H{h}" for h in HEADINGS for d in DOFS for k in ("Mag", "Phase")
]


@pytest.fixture(scope="module")
def wb():
    if not XLSX.exists():
        pytest.skip("L02 .xlsx fixture not available")
    return openpyxl.load_workbook(XLSX, data_only=True)


def _header(wb, name):
    return [c.value for c in wb[name][1]]


def _table(wb, name):
    rows = list(wb[name].iter_rows(min_row=2, values_only=True))
    return np.array(rows, dtype=float)


def _summary_dict(wb) -> dict:
    out = {"sheets": {}}
    for name in wb.sheetnames:
        ws = wb[name]
        out["sheets"][name] = {"rows": ws.max_row, "cols": ws.max_column}
    freq = _table(wb, "RAOs")[:, 0]
    out["frequency_rad_s"] = {
        "min": round(float(freq[0]), 9),
        "max": round(float(freq[-1]), 9),
        "count": int(freq.size),
    }
    out["headings_deg"] = HEADINGS
    am = _table(wb, "AddedMass")[:, 2:].reshape(-1, 6, 6)
    dp = _table(wb, "Damping")[:, 2:].reshape(-1, 6, 6)
    out["representative"] = {
        "added_mass_surge_surge_first": round(float(am[0, 0, 0]), 3),
        "added_mass_heave_heave_last": round(float(am[-1, 2, 2]), 3),
        "damping_heave_heave_first": round(float(dp[0, 2, 2]), 6),
    }
    return out


# --- manifest -------------------------------------------------------------


def test_l02_sheet_names_and_order(wb):
    assert wb.sheetnames == SHEETS, f"L02 sheet manifest drifted: {wb.sheetnames}"


def test_l02_summary_sheet_contents(wb):
    rows = [tuple(r) for r in wb["Summary"].iter_rows(values_only=True)]
    assert rows[0] == ("Property", "Value")
    props = dict(rows[1:])
    assert props["Job"] == "L02_OC4_semi_sub"
    assert props["Frequencies"] == N_FREQ
    assert props["Headings"] == len(HEADINGS)
    assert props["Bodies"] == 1


@pytest.mark.parametrize(
    "sheet,rows,cols",
    [
        ("Summary", 6, 2),
        ("RAOs", N_FREQ + 1, 2 + 6 * 2 * len(HEADINGS)),
        ("AddedMass", N_FREQ + 1, 2 + 36),
        ("Damping", N_FREQ + 1, 2 + 36),
        ("Discretization", N_FREQ + 1, 2),
    ],
)
def test_l02_sheet_dimensions(wb, sheet, rows, cols):
    ws = wb[sheet]
    assert (ws.max_row, ws.max_column) == (rows, cols), (
        f"L02 {sheet} dimensions {(ws.max_row, ws.max_column)} != {(rows, cols)}"
    )


def test_l02_key_headings(wb):
    assert _header(wb, "RAOs") == FREQ_HEAD + RAO_HEAD
    assert _header(wb, "AddedMass") == FREQ_HEAD + MATRIX_HEAD
    assert _header(wb, "Damping") == FREQ_HEAD + MATRIX_HEAD
    assert _header(wb, "Discretization") == FREQ_HEAD


# --- report-extractor invariants ------------------------------------------


def test_l02_frequency_ordering_and_shared_grid(wb):
    ref = _table(wb, "RAOs")[:, 0]
    assert np.all(np.diff(ref) > 0), "L02 frequencies must be strictly ascending"
    for name in ("AddedMass", "Damping", "Discretization"):
        np.testing.assert_array_equal(
            _table(wb, name)[:, 0], ref, err_msg=f"{name} frequency grid differs from RAOs"
        )


def test_l02_period_consistent_with_frequency(wb):
    t = _table(wb, "RAOs")[:, :2]
    np.testing.assert_allclose(t[:, 1] * t[:, 0] / (2 * np.pi), 1.0, atol=1e-6)


def test_l02_heading_grid_integrity(wb):
    found = []
    for h in _header(wb, "RAOs")[2:]:
        m = re.fullmatch(r"(\w+)_(Mag|Phase)_H(-?[\d.]+)", h)
        assert m, f"unparseable RAO column {h!r}"
        found.append(float(m.group(3)))
    assert sorted(set(found)) == HEADINGS
    assert all(found.count(h) == 12 for h in HEADINGS), "uneven columns per heading"
    assert np.all(np.diff(HEADINGS) == 22.5)


def test_l02_values_finite_and_rao_magnitudes_nonnegative(wb):
    for name in ("RAOs", "AddedMass", "Damping"):
        assert np.isfinite(_table(wb, name)).all(), f"non-finite values in {name}"
    rao = _table(wb, "RAOs")
    mag_cols = [i for i, h in enumerate(_header(wb, "RAOs")) if "_Mag_" in h]
    assert (rao[:, mag_cols] >= 0).all()


@pytest.mark.parametrize("sheet", ["AddedMass", "Damping"])
def test_l02_matrix_symmetry_and_diagonal(wb, sheet):
    m = _table(wb, sheet)[:, 2:].reshape(N_FREQ, 6, 6)
    asym = np.abs(m - m.transpose(0, 2, 1)).max() / np.abs(m).max()
    assert asym < 1e-3, f"{sheet} asymmetry {asym:.3e} exceeds 1e-3 of peak"
    assert (np.diagonal(m, axis1=1, axis2=2) > 0).all(), f"{sheet} diagonal not positive"


# --- xlsx / owr parity ----------------------------------------------------


def test_l02_xlsx_owr_pair_committed():
    assert XLSX.exists() and OWR.exists(), "L02 .xlsx/.owr pair must both be committed"
    assert XLSX.stem == OWR.stem
    assert OWR.stat().st_size > 100_000, "L02 .owr unexpectedly small"
    assert XLSX.stat().st_size > 10_000, "L02 .xlsx unexpectedly small"


@pytest.mark.solver
def test_l02_xlsx_matches_owr_content(wb):
    orcfx = pytest.importorskip("OrcFxAPI")
    d = orcfx.Diffraction(str(OWR))
    freq_rad = np.sort(np.asarray(d.frequencies, dtype=float) * 2 * np.pi)
    np.testing.assert_allclose(freq_rad, _table(wb, "RAOs")[:, 0], rtol=1e-6)
    np.testing.assert_allclose(
        np.sort(np.asarray(d.headings, dtype=float)), HEADINGS, atol=1e-6
    )


# --- golden summary -------------------------------------------------------


def test_l02_golden_summary(wb):
    actual = _summary_dict(wb)
    if os.environ.get("UPDATE_L02_GOLDEN") == "1":
        GOLDEN.parent.mkdir(parents=True, exist_ok=True)
        GOLDEN.write_text(json.dumps(actual, indent=2, sort_keys=True) + "\n")
    assert GOLDEN.exists(), "golden missing; run with UPDATE_L02_GOLDEN=1"
    expected = json.loads(GOLDEN.read_text())
    assert actual == expected, (
        "L02 summary drifted from golden; rerun with UPDATE_L02_GOLDEN=1 if intended"
    )
