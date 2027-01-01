# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7850)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

from digitalmodel.common import validate

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_viv_analysis_module_report.py"
REPORT = ROOT / "docs/reports/modules/viv_analysis"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
# Strouhal table values as written in the module (finding F4: no cited source).
COLUMNS = ("velocity_m_s", "strouhal", "frequency_hz", "reynolds")
ST = {"smooth": 0.20, "rough": 0.21, "straked": 0.17, "helical_strake": 0.16}


def builder():
    spec = importlib.util.spec_from_file_location("viv_analysis_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15)


def _column(rows, key):
    return [r[key] for r in rows]


def assert_oracle(data):
    """Closed forms for D = 0.5 m, nu = 1e-6 m^2/s: Re = V D / nu, f_s = St V / D.

    Accepted domain: ``data`` as written by ``calculate()``. Every published
    number (inputs, all four columns of every worked, profile and sweep row,
    and both aggregates) must be present and a finite real >= 0, checked with
    digitalmodel.common.validate; NumPy integers pass, while bool, NumPy bool,
    NaN, None, masked, timedelta, datetime, complex and text values fail.
    """
    i = data["inputs"]
    d = validate.positive("outer_diameter_m", i["outer_diameter_m"])
    nu = validate.positive("kinematic_viscosity_m2_s", i["kinematic_viscosity_m2_s"])
    v0 = validate.positive("velocity_m_s", i["velocity_m_s"])
    assert (d, nu, v0) == (0.5, 1.0e-6, 1.0)
    for key, st in ST.items():
        row = data["worked"][key]
        cols = {c: validate.non_negative(f"worked.{key}.{c}", row[c]) for c in COLUMNS}
        close(cols["strouhal"], st)
        close(cols["velocity_m_s"], 1.0)
        close(cols["frequency_hz"], st * 1.0 / 0.5)
        close(cols["reynolds"], 1.0 * 0.5 / 1.0e-6)
    assert data["worked"]["smooth"]["frequency_hz"] == pytest.approx(0.4, abs=1e-12)
    depths = (0, 10, 20, 30, 40, 50)
    speeds = [1.0 - 0.01 * z for z in depths]
    for table, z_expected, v_expected in (
        ("profile", depths, speeds),
        ("velocity_sweep", None, validate.non_negative_values("sweep", i["sweep_velocity_m_s"])),
    ):
        rows = data[table]
        assert len(rows) == len(v_expected), table
        cols = {c: validate.non_negative_values(f"{table}.{c}", _column(rows, c)) for c in COLUMNS}
        if z_expected is not None:
            close(list(validate.non_negative_values("profile.depth_m", _column(rows, "depth_m"))),
                  list(z_expected))
        else:
            assert _column(rows, "depth_m") == [None] * len(rows)
        close(list(cols["velocity_m_s"]), list(v_expected))
        close(list(cols["strouhal"]), [0.20] * len(rows))
        close(list(cols["reynolds"]), [v * 0.5 / 1.0e-6 for v in v_expected])
        close(list(cols["frequency_hz"]), [0.20 * v / 0.5 for v in v_expected])
    close(validate.positive("profile_dominant_hz", data["profile_dominant_hz"]), 0.4)
    rms = validate.positive("profile_rms_hz", data["profile_rms_hz"])
    close(rms, 0.4 * math.sqrt(sum(v * v for v in speeds) / 6))
    assert rms == pytest.approx(0.30768, abs=5e-6)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["rough"]["frequency_hz"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


def test_empty_output_preserves_project(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    Path("README.md").write_text("project notes", encoding="utf-8")
    monkeypatch.setattr("sys.argv", [str(SCRIPT), "--output-dir", ""])
    with pytest.raises(SystemExit) as error:
        builder().main()
    assert error.value.code == 2
    assert Path("README.md").read_text(encoding="utf-8") == "project notes"
    assert list(tmp_path.iterdir()) == [tmp_path / "README.md"]


@pytest.mark.parametrize("previous_build", [False, True])
def test_output_conflict_precedes_any_write(tmp_path, previous_build):
    module = builder()
    if previous_build:
        module.build(tmp_path)
        module.build(tmp_path)
        (tmp_path / "index.html").unlink()
    (tmp_path / "README.md").write_text("project notes", encoding="utf-8")
    with pytest.raises(ValueError):
        module.build(tmp_path)
    assert (tmp_path / "README.md").read_text(encoding="utf-8") == "project notes"
    assert not (tmp_path / "index.html").exists()


@pytest.mark.parametrize("edit", ["review_notes", "schema_version", "sources"])
def test_edited_manifest_stops_rebuild_before_writes(tmp_path, monkeypatch, edit):
    module = builder()
    module.build(tmp_path)
    path = tmp_path / "manifest.json"
    manifest = json.loads(path.read_bytes())
    if edit == "sources":
        manifest[edit][module.CORE] = "0" * 64
    else:
        manifest[edit] = "pending engineer verification"
    path.write_text(module.json_text(manifest), encoding="utf-8")
    before = {file: file.read_bytes() for file in tmp_path.iterdir()}
    monkeypatch.setattr(module, "README", "replacement")
    with pytest.raises(ValueError, match="manifest"):
        module.build(tmp_path)
    assert {file: file.read_bytes() for file in tmp_path.iterdir()} == before


# --- after-merge read of #7919 -------------------------------------------------

CORE_SOURCE = ROOT / "src/digitalmodel/subsea/viv_analysis/vortex_shedding.py"


def _odd_values():
    import datetime

    import numpy as np
    return {
        "np_bool": lambda: np.bool_(True), "timedelta64": lambda: np.timedelta64(1, "s"),
        "datetime": lambda: datetime.datetime(2026, 1, 1), "complex": lambda: 1.0 + 0j,
        "text": lambda: "500000", "masked": lambda: np.ma.masked,
    }


ODD = _odd_values()


def _corrupt(data, table, key, how):
    if how == "missing_column":
        for r in data[table]:
            del r[key]
    elif how == "missing_cell":
        del data[table][0][key]
    elif how == "nan":
        data[table][0][key] = math.nan
    elif how == "none":
        data[table][-1][key] = None
    elif how == "bool":
        data[table][-1][key] = True
    elif how in ODD:
        data[table][-1][key] = ODD[how]()
    elif how == "zero":
        data[table][-1][key] = 0.0
    elif how == "scaled":
        data[table][-1][key] *= 1.001
    return data


@pytest.mark.parametrize("how", ["zero", "scaled", "nan", "none", "bool", "missing_cell", "missing_column", *ODD])
@pytest.mark.parametrize("table,key", [
    ("profile", "reynolds"), ("profile", "strouhal"),
    ("velocity_sweep", "strouhal"), ("velocity_sweep", "velocity_m_s"),
])
def test_corrupted_or_missing_value_fails_oracle(table, key, how):
    data = _corrupt(builder().calculate(), table, key, how)
    with pytest.raises((AssertionError, KeyError, TypeError, ValueError)):
        assert_oracle(data)


def test_profile_reynolds_zero_whenever_depth_present_fails_oracle():
    """The reader's mutation: row() returns Re = 0 whenever depth is present."""
    data = builder().calculate()
    for r in data["profile"]:
        r["reynolds"] = 0.0
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_numpy_integer_values_pass_oracle():
    import numpy as np
    data = builder().calculate()
    for r in data["profile"]:
        r["reynolds"] = np.int64(round(r["reynolds"]))
    assert_oracle(data)


def _table_cells(text, caption):
    body = text[:text.index(caption)].rsplit("<tbody>", 1)[1].split("</tbody>", 1)[0]
    return [[cell for cell in row.split("<td>")[1:]] for row in body.split("<tr>")[1:]]


def test_published_profile_and_sweep_tables_match_hand_calculation():
    """Every displayed Re, St, V and f_s in tables 5 and 6 against V D / nu and St V / D."""
    text = (REPORT / "index.html").read_text(encoding="utf-8")

    def num(cell):
        return float(cell.split("</td>")[0])

    profile = _table_cells(text, "Table 5.")
    assert len(profile) == 6
    for z, cells in zip((0, 10, 20, 30, 40, 50), profile, strict=True):
        v = 1.0 - 0.01 * z
        assert num(cells[0]) == pytest.approx(z, abs=0.05)
        assert num(cells[1]) == pytest.approx(v, abs=5e-4)
        assert num(cells[2]) == pytest.approx(v * 0.5 / 1e-6, rel=5e-4)
        assert num(cells[3]) == pytest.approx(0.4 * v, abs=5e-5)
    sweep = _table_cells(text, "Table 6.")
    assert len(sweep) == 6
    for v, cells in zip((0.0, 0.25, 0.5, 1.0, 1.5, 2.0), sweep, strict=True):
        assert num(cells[0]) == pytest.approx(v, abs=5e-3)
        assert num(cells[1]) == pytest.approx(v * 0.5 / 1e-6, rel=5e-4)
        assert num(cells[2]) == pytest.approx(0.20, abs=5e-3)
        assert num(cells[3]) == pytest.approx(0.4 * v, abs=5e-5)


def test_regime_statement_matches_module_bounds():
    """Re = 1.0 x 0.5 / 1e-6 = 5e5 lies between the module's bounds 2e5 and 3.5e6."""
    source = CORE_SOURCE.read_text(encoding="utf-8")
    assert "subcritical flow (Re < 2e5)" in source and "supercritical (Re > 3.5e6)" in source
    assert 2e5 < 1.0 * 0.5 / 1e-6 < 3.5e6
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    f3 = text.split("<b>F3, open.</b>", 1)[1].split("</li>", 1)[0]
    assert "lies in that range" not in f3
    assert "Re &gt; 3.5 × 10⁶" in f3 and "Re &lt; 2 × 10⁵" in f3
    assert "10.1017/jfm.2023.846" in text
