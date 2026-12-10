"""The script that cuts the BSEE table, on a small made-up file."""

from __future__ import annotations

import hashlib
import importlib.util
import json
import zipfile
from pathlib import Path

import pytest

SCRIPT = Path(__file__).parents[2] / "scripts" / "deckhand" / "build_bsee_annual.py"


@pytest.fixture(scope="module")
def builder():
    spec = importlib.util.spec_from_file_location("build_bsee_annual", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _row(lease, month, oil, gas, water, field):
    row = [""] * 19
    row[0], row[2], row[13] = lease, month, field
    row[5], row[6], row[7] = f"{oil:09d}", f"{gas:09d}", f"{water:09d}"
    row[12] = "SOME OPERATOR"
    return ",".join(f'"{value}"' for value in row)


@pytest.fixture
def source(tmp_path):
    rows = [
        _row(" 00016", "203101", 10, 20, 30, "WD030"),
        _row(" 00016", "203102", 1, 2, 3, "WD030"),
        _row("G00001", "203101", 0, 0, 0, "GC001"),
    ]
    archive = tmp_path / "ogora2031delimit.zip"
    with zipfile.ZipFile(archive, "w") as handle:
        handle.writestr("ogora2031delimit.txt", "\n".join(rows))
    manifest = {
        "files": [
            {
                "name": archive.name,
                "source_url": "https://www.data.bsee.gov/x.zip",
                "sha256": hashlib.sha256(archive.read_bytes()).hexdigest(),
                "downloaded_utc": "2031-03-01T00:00:00Z",
            },
            {"name": "other.zip"},
        ]
    }
    (tmp_path / "manifest.json").write_text(json.dumps(manifest), encoding="utf-8")
    return tmp_path


def test_months_are_summed_and_zero_rows_and_operators_left_out(
    builder, source, tmp_path
):
    description = builder.build(source, tmp_path / "out")
    table = (tmp_path / "out" / "bsee_annual_production.csv").read_bytes()
    assert table == (
        b"lease,field,year,oil_bbl,gas_mcf,water_bbl\n00016,WD030,2031,11,22,33\n"
    )
    assert description["csv_sha256"] == hashlib.sha256(table).hexdigest()
    year = description["years"]["2031"]
    assert (year["months_covered"], year["last_month"], year["rows"]) == (
        2,
        "203102",
        3,
    )


def test_a_file_that_differs_from_the_manifest_stops_the_build(
    builder, source, tmp_path
):
    with zipfile.ZipFile(source / "ogora2031delimit.zip", "a") as handle:
        handle.writestr("extra.txt", "x")
    with pytest.raises(SystemExit, match="sha256 differs"):
        builder.build(source, tmp_path / "out")
    assert not (tmp_path / "out").exists()
