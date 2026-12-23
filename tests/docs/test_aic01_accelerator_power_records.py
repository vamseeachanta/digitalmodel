"""Offline checks for the AIC-01 accelerator power records (issue #5855, PR #5859)."""

import math
import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = ROOT / "docs/research/ai-compute-infrastructure"
STEM = "aic-01-accelerator-power-heat-flux"
METRIC = "rated_power_per_area_w_per_cm2"
PACKAGE_METRIC = "package_rated_power_per_area_w_per_cm2"


@pytest.fixture(scope="module")
def records():
    return yaml.safe_load((DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8"))


@pytest.fixture(scope="module")
def sources():
    data = yaml.safe_load((DOC_DIR / f"{STEM}.sources.yaml").read_text("utf-8"))
    return {s["id"]: s for s in data["sources"]}


@pytest.fixture(scope="module")
def note():
    return (DOC_DIR / f"{STEM}.md").read_text("utf-8")


def by_device(records, text):
    rows = [r for r in records["records"] if text in r["device"]]
    assert len(rows) == 1, f"expected one row for {text}, got {len(rows)}"
    return rows[0]


def test_metric_is_labelled_rated_power_per_area(records):
    """Review point 2: the value is a rating divided by area, not die heat."""
    assert METRIC in records["units"]
    definition = records["metric_definition"].lower()
    assert "rated" in definition and "not" in definition and "hbm" in definition
    for row in records["records"]:
        assert "heat_flux_w_per_cm2_computed" not in row, row["id"]
        assert METRIC in row, row["id"]


def _round_down(x, nd=1):
    return math.floor(x * 10**nd + 1e-9) / 10**nd


def test_every_ratio_recomputes_from_its_inputs(records):
    """Arithmetic audit, including power_w_high and strict lower bounds (point 6)."""
    checked = 0
    for row in records["records"]:
        value = row[METRIC]
        if value is None:
            continue
        p_lo = row["power_w"]
        p_hi = row.get("power_w_high", p_lo)
        area = row["compute_die_area_mm2"]
        if isinstance(area, list):
            expected = [round(100 * p_lo / area[1], 1), round(100 * p_hi / area[0], 1)]
            assert value == expected, row["id"]
        elif row.get("area_bound") == "upper":
            exact = 100 * p_lo / area
            # A strict upper bound on area gives a strict lower bound on the ratio,
            # so the displayed value must not exceed the exact threshold.
            assert value <= exact, (row["id"], value, exact)
            assert value == _round_down(exact), row["id"]
        else:
            assert value == round(100 * p_lo / area, 1), row["id"]
        checked += 1
    assert checked >= 20


def test_tpu_v3_and_v4i_bounds_are_not_rounded_up(records):
    assert by_device(records, "TPU v3")[METRIC] == 64.2
    assert by_device(records, "TPU v4i")[METRIC] == 43.7
    assert 100 * 450 / 699.99 > by_device(records, "TPU v3")[METRIC]


def test_hgx_b300_is_split_from_gb300(records):
    """Review point 1: HGX B300 is rated 1,100 W, GB300 NVL72 1,400 W."""
    hgx = by_device(records, "HGX B300")
    gb = by_device(records, "GB300 NVL72")
    assert hgx["power_w"] == 1100 and gb["power_w"] == 1400
    assert hgx[METRIC] == [64.1, 68.8]
    assert gb[METRIC] == [81.6, 87.5]
    assert hgx["hbm_capacity"]["usable"] == 270
    assert gb["hbm_capacity"]["usable"] == 279
    assert hgx["hbm_capacity"]["value"] == gb["hbm_capacity"]["value"] == 288


def test_memory_capacity_keeps_reported_unit(records):
    """Review point 5: GiB and TB stay as reported; GDDR5 is not HBM."""
    for row in records["records"]:
        assert "hbm_capacity_gb" not in row, row["id"]
        cap = row["hbm_capacity"]
        if cap is None:
            continue
        assert cap["unit"] in {"GB", "GiB", "TB"}, row["id"]
        if row["hbm_stacks"] == 0:
            assert cap["value"] == 0, row["id"]
    assert by_device(records, "Ironwood")["hbm_capacity"] == {"value": 192, "unit": "GiB"}
    assert by_device(records, "Rubin Ultra")["hbm_capacity"]["unit"] == "TB"
    assert by_device(records, "Rubin Ultra")["hbm_capacity"]["value"] == 1
    for name, size in (("K20X", 6), ("K80", 24)):
        row = by_device(records, name)
        assert row["hbm_capacity"] is None
        assert row["other_memory"] == {"value": size, "unit": "GB", "type": "GDDR5"}


def test_module_and_system_cooling_are_separate(records):
    """Review point 4: a passive OAM module is not an air-cooled system."""
    for row in records["records"]:
        assert "cooling_module" in row and "cooling_system" in row, row["id"]
        assert "cooling_shipped" not in row, row["id"]
    mi250x = by_device(records, "MI250X")
    assert "liquid" in mi250x["cooling_system"].lower()
    assert "A84" in mi250x["sources"]


def test_note_projection_statements(note):
    """Review point 3: four dies lower the ratio; 1,800 W does not guarantee < 105."""
    assert "If four dies return, flux stays near Rubin values" not in note
    assert "67.0 to 90.6" in note
    assert "1,680 W" in note
    assert "half or less of 2025-2026 parts" not in note
    assert "every 2025-2027 rack-scale product found is liquid-cooled" not in note


def test_cited_ids_exist(records, sources, note):
    cited = set(re.findall(r"\[(A\d+)\]", note))
    for row in records["records"]:
        cited.update(row["sources"])
    missing = sorted(cited - set(sources))
    assert not missing, missing
