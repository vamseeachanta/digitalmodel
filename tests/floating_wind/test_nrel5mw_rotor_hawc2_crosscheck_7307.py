"""Cross-code check of the derived NREL 5 MW rotor table against HAWCStab2 (#7307).

``docs/domains/orcaflex/wind/nrel5mw-rotor/hawc2_crosscheck.yml`` holds the
22 rows of the HAWCStab2 steady operational data of the DTU HAWC2 NREL 5 MW
model, as published in OpenFAST/openfast_toolbox
(``data/NREL5MW/hawc2/data/operational_data.opt``, Apache License 2.0), and
the differences from the ROSCO-derived ``rotor_performance.yml``. Both are
blade-element-momentum results, so the comparator class is cross-code, not an
independent measurement. These tests keep the file reproducible from the two
tables and pin the differences it reports.
"""

from __future__ import annotations

import pytest
import yaml

from digitalmodel.floating_wind.iea15_orcaflex_spec import thrust_at
from digitalmodel.floating_wind.oc4_orcaflex_spec import ROTOR_FILE, load_rotor_performance

CROSSCHECK = ROTOR_FILE.parent / "hawc2_crosscheck.yml"


@pytest.fixture(scope="module")
def check() -> dict:
    return yaml.safe_load(CROSSCHECK.read_text(encoding="utf-8"))


def test_source_is_pinned_and_classed_cross_code(check):
    src = check["source"]
    assert src["repository"] == "OpenFAST/openfast_toolbox"
    assert src["revision"] == "29901f25b30d5445b74ebce8b0701a173fc65861"
    assert src["path"] == "data/NREL5MW/hawc2/data/operational_data.opt"
    assert src["sha256"] == "ffb0716959b9b5d2d9e3c2a92df7ca8f792c0287f7e0a71fa770908df3659a55"
    assert check["comparator"]["class"] == "cross-code"


def test_hawc2_rows_transcribed(check):
    rows = check["hawc2_rows"]["value"]
    assert len(rows) == 22
    assert rows[0] == [4.0, 0.561411, 6.9, 221.541349, 111.524957]
    assert rows[7] == [11.0, 4.8e-05, 12.1, 4924.007385, 689.454385]
    assert rows[-1] == [25.0, 21.672468, 12.1, 5291.675922, 279.895353]


def test_differences_reproduce_from_both_tables(check):
    data = load_rotor_performance()
    for hawc2, diff in zip(check["hawc2_rows"]["value"], check["differences"]["value"]):
        wind, thrust_kn = hawc2[0], hawc2[4]
        derived = thrust_at(data, wind) / 1000.0
        assert diff[0] == wind
        assert diff[1] == pytest.approx(derived, rel=1e-6)
        assert diff[2] == pytest.approx((derived - thrust_kn) / thrust_kn * 100.0, abs=1e-3)


def test_reported_differences(check):
    by_wind = {row[0]: row[2] for row in check["differences"]["value"]}
    # Region 2 (7-10 m/s): derived thrust within +0.7 % to +1.8 % of HAWCStab2.
    assert by_wind[8.0] == pytest.approx(1.031, abs=1e-3)
    assert by_wind[10.0] == pytest.approx(1.774, abs=1e-3)
    # Just above rated the derived table is higher; at cut-out it is lower.
    assert by_wind[12.0] == pytest.approx(2.856, abs=1e-3)
    assert by_wind[25.0] == pytest.approx(-4.101, abs=1e-3)
    summary = check["summary"]
    assert summary["max_abs_difference_percent_7_to_25_m_s"] == pytest.approx(
        max(abs(v) for w, v in by_wind.items() if w >= 7.0), abs=1e-3)
