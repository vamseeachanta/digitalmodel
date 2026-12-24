"""The committed mudmat sensitivity table matches the module (#6300).

docs/domains/sensitivity/mudmat_bearing_capacity.csv is written by
scripts/sensitivity/sweep.py. Each row changes one flat numeric input of a case in
docs/domains/sensitivity/inputs.yaml. A change to the module that moves a result
leaves the published table stale unless the sweep is rerun; this test recomputes
every row. Drained baseline (phi' 30 deg, c' 4 kPa, B 5 m, L 8 m, D 0.7 m,
V 2500 kN, H 300 kN, M 1000 kNm): B' = 5 - 2 x 0.4 = 4.2 m, k = 0.7/4.2,
dc = 1 + 0.4 k = 1.066667, V_ult = 13302.47 kN.
"""

import csv
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity

SENS = Path(__file__).resolve().parents[2] / "docs/domains/sensitivity"
CASES = yaml.safe_load((SENS / "inputs.yaml").read_text())["mudmat_bearing_capacity"]
with (SENS / "mudmat_bearing_capacity.csv").open(newline="", encoding="utf-8") as fh:
    ROWS = list(csv.DictReader(fh))


def test_table_covers_both_cases():
    assert {row["case"] for row in ROWS} == set(CASES) == {"drained", "undrained"}


def test_drained_baseline_uses_hansen_dc():
    result = mudmat_bearing_capacity(**CASES["drained"])
    assert result.depth_factors["dc"] == pytest.approx(1 + 0.4 * 0.7 / 4.2, rel=1e-12)
    assert result.vertical_capacity_kn == pytest.approx(13302.47, abs=0.01)
    baselines = [float(r["baseline"]) for r in ROWS if r["case"] == "drained"]
    assert len(baselines) == 100
    assert baselines == pytest.approx([result.vertical_capacity_kn] * 100, rel=1e-10)


@pytest.mark.parametrize("row", ROWS, ids=lambda r: f"{r['case']}-{r['input']}-{r['input_change_pct']}")
def test_every_row_matches_module(row):
    case = dict(CASES[row["case"]])
    assert row["input"] in case
    case[row["input"]] = float(row["input_value"])
    result = mudmat_bearing_capacity(**case)
    assert math.isfinite(result.vertical_capacity_kn)
    assert result.vertical_capacity_kn == pytest.approx(float(row["result"]), rel=1e-10)
    assert result.sliding_capacity_kn == pytest.approx(float(row["secondary_result"]), rel=1e-10)
