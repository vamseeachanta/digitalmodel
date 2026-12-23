"""Offline checks for the AIC-01 accelerator power records (issue #5855, PR #5859)."""

import copy
import math
import numbers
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


def _ratio_errors(rows):
    """Recompute every stored ratio from its inputs; return the rows that disagree."""
    errors = []
    for row in rows:
        package = row.get(PACKAGE_METRIC)
        if package is not None:
            # Round 4 point 1: the package ratio is checked before rows without a
            # die ratio are skipped, so a bad package area cannot pass.
            if package != round(100 * row["power_w"] / row["package_area_mm2"], 1):
                errors.append((row["id"], PACKAGE_METRIC, package))
        value = row[METRIC]
        if value is None:
            continue
        p_lo = row["power_w"]
        p_hi = row.get("power_w_high", p_lo)
        area = row["compute_die_area_mm2"]
        if isinstance(area, list):
            ok = value == [round(100 * p_lo / area[1], 1), round(100 * p_hi / area[0], 1)]
        elif row.get("area_bound") == "upper":
            exact = 100 * p_lo / area
            # A strict upper bound on area gives a strict lower bound on the ratio,
            # so the displayed value must not exceed the exact threshold.
            ok = value <= exact and value == _round_down(exact)
        else:
            ok = value == round(100 * p_lo / area, 1)
        if not ok:
            errors.append((row["id"], METRIC, value))
    return errors


def test_every_ratio_recomputes_from_its_inputs(records):
    """Arithmetic audit, including power_w_high, strict lower bounds and package ratios."""
    rows = records["records"]
    assert _ratio_errors(rows) == []
    assert sum(1 for r in rows if r[METRIC] is not None) >= 20
    assert sum(1 for r in rows if r.get(PACKAGE_METRIC) is not None) >= 1


def test_mi300x_package_ratio(records):
    """Round 4 point 1: 750 W over 76.8 x 72.0 mm = 5,529.6 mm2 gives 13.5634 -> 13.6 W/cm2."""
    mi300x = by_device(records, "MI300X")
    assert mi300x["power_w"] == 750
    assert mi300x["package_area_mm2"] == pytest.approx(76.8 * 72.0) == 5529.6
    assert 75000 / 5529.6 == pytest.approx(13.5634, abs=1e-4)
    assert mi300x[PACKAGE_METRIC] == 13.6
    assert mi300x[METRIC] is None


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
    # Round 4 notes: Kyber is planned and holds 144 packages, so it is listed apart from
    # the 72-GPU racks; 600 kW / 144 bounds the average package, not each package.
    assert "(GB300 NVL72, Vera Rubin NVL72, Helios, Kyber)" not in note
    assert note.count("planned 2027 Kyber rack") == 2
    assert "upper bound on average package power" in note
    assert "750 / 55.296 = 13.5634" in note


def test_cited_ids_exist(records, sources, note):
    cited = set(re.findall(r"\[(A\d+)\]", note))
    for row in records["records"]:
        cited.update(row["sources"])
    missing = sorted(cited - set(sources))
    assert not missing, missing


NUMERIC_FIELDS = (
    "power_w",
    "power_w_high",
    "compute_die_area_mm2",
    "package_area_mm2",
    METRIC,
    PACKAGE_METRIC,
)


def _is_finite_number(x):
    # bool is an int subclass; a YAML .nan or .inf must not pass as a value.
    # numbers.Real admits NumPy integer and float scalars; NumPy bool is not Real.
    return isinstance(x, numbers.Real) and not isinstance(x, bool) and math.isfinite(x)


def _non_finite_fields(rows):
    """Return (id, field, value) for every numeric field holding a non-number."""
    bad = []
    for row in rows:
        for key in NUMERIC_FIELDS:
            value = row.get(key)
            if value is None:
                continue
            values = value if isinstance(value, list) else [value]
            if not values or not all(_is_finite_number(v) for v in values):
                bad.append((row["id"], key, value))
    return bad


def test_numeric_inputs_are_finite_numbers(records):
    """Unusual inputs: no NaN, inf, bool or string where a number is computed on."""
    assert _non_finite_fields(records["records"]) == []
    assert not _is_finite_number(float("nan"))
    assert not _is_finite_number(True)


@pytest.mark.parametrize(
    "field, bad",
    [
        ("package_area_mm2", float("nan")),
        ("package_area_mm2", float("inf")),
        ("package_area_mm2", "5529.6"),
        (PACKAGE_METRIC, True),
        (PACKAGE_METRIC, float("inf")),
        (PACKAGE_METRIC, float("nan")),
        ("power_w", float("nan")),
    ],
)
def test_bad_mi300x_package_values_are_rejected(records, field, bad):
    """Round 4 point 1: the second reader's repro (R12 package area .nan) must fail."""
    rows = copy.deepcopy(records["records"])
    r12 = next(r for r in rows if r["id"] == "R12")
    r12[field] = bad
    assert _non_finite_fields(rows), (field, bad)


def test_nan_package_area_breaks_the_recomputed_ratio(records):
    rows = copy.deepcopy(records["records"])
    next(r for r in rows if r["id"] == "R12")["package_area_mm2"] = float("nan")
    assert ("R12", PACKAGE_METRIC, 13.6) in _ratio_errors(rows)


def test_finite_check_accepts_numpy_scalars_and_rejects_their_nan():
    np = pytest.importorskip("numpy")
    assert _is_finite_number(np.int32(750))
    assert _is_finite_number(np.float64(5529.6))
    assert not _is_finite_number(np.float64("nan"))
    assert not _is_finite_number(np.bool_(True))
    rows = [{"id": "X", "power_w": np.int32(750), "package_area_mm2": np.float64("nan")}]
    assert _non_finite_fields(rows) == [("X", "package_area_mm2", rows[0]["package_area_mm2"])]


def test_fully_missing_package_columns_are_not_required(records):
    """A row without any package field is skipped, not crashed on."""
    rows = [
        {k: v for k, v in r.items() if k not in ("package_area_mm2", PACKAGE_METRIC)}
        for r in copy.deepcopy(records["records"])
    ]
    assert _non_finite_fields(rows) == []
    assert _ratio_errors(rows) == []


def test_cs4_power_is_per_backpack(records, sources, note):
    """Round 3 point 1: 46 kW is one backpack; a CS-4 system holds three."""
    cs4 = by_device(records, "WSE-3T")
    est = cs4["power_estimates_w"]
    assert est["wafer"] == 33000 and est["backpack"] == 46000
    assert est["backpacks_per_system"] == 3
    low, high = est["system"]
    assert (low, high) == (120000, 140000)
    # 3 x 46 kW = 138 kW lies inside the press range; the wafers alone give 99 kW.
    assert low <= est["backpacks_per_system"] * est["backpack"] <= high
    assert est["backpacks_per_system"] * est["wafer"] == 99000
    assert "per backpack" in cs4["power_basis"]
    assert "system estimate" not in cs4["power_basis"]
    assert cs4[METRIC] == round(100 * cs4["power_w"] / cs4["compute_die_area_mm2"], 1) == 71.4
    assert "46 kW per system" not in note
    assert "46 kW per backpack" in note and "120 to 140 kW" in note
    assert "A89" in cs4["sources"]
    assert sources["A89"]["status"] == "read"
    assert sources["A89"]["url"].rstrip("/").endswith("cerebras.ai/cs4")


def test_helios_rack_draw_is_credited_to_storagereview(records, sources, note):
    """Round 3 point 2: 225-245 kW is StorageReview's figure; 246 kW is a reference design."""
    helios = by_device(records, "MI455X")
    assert "partner-reported" not in helios["power_basis"]
    assert "StorageReview" in helios["power_basis"]
    assert "A90" in helios["sources"]
    assert "storagereview.com" in sources["A90"]["url"]
    assert sources["A90"]["status"] == "read"
    rack = helios["rack_power_kw"]
    assert rack == [225, 245] and helios["gpus_per_rack"] == 72
    per_slot = [round(kw / helios["gpus_per_rack"], 1) for kw in rack]
    assert per_slot == [3.1, 3.4]  # 225 / 72 = 3.125, 245 / 72 = 3.403
    assert "A partner reports 225 to 245 kW" not in note
    assert "StorageReview reports 225 to 245 kW" in note
    assert "up to 246 kW" in note


def test_ratio_basis_names_the_high_power_input(records):
    """Round 3 note: a range built from power_w_high must say so."""
    for row in records["records"]:
        if row.get("power_w_high") is None or row[METRIC] is None:
            continue
        assert "power_w_high" in row["ratio_basis"], row["id"]
    rubin = by_device(records, "Rubin (Vera")
    assert "2,300 / 16.00 = 143.75" in rubin["ratio_basis"]
    assert "1,800 / 17.16 = 104.9" in rubin["ratio_basis"]


def test_rounding_notes(records, note):
    """Round 3 notes: no rounded-up value after 'more than'; 2,160 GB is 2.16 TB."""
    assert "more than 450 / 7.00 = 64.29" not in note
    assert "450 / 7.00 = 64.2857" in note
    hgx = by_device(records, "HGX B300")
    assert 8 * hgx["hbm_capacity"]["usable"] == 2160
    assert "2.16" in hgx["hbm_capacity"]["note"] and "2.1 TB" in hgx["hbm_capacity"]["note"]


def test_note_source_counts_match_sources_file(sources, note):
    """Round 3 note: the counts in the note follow the sources file."""
    total = len(sources)
    read = sum(1 for s in sources.values() if s["status"] == "read")
    unread = sum(1 for s in sources.values() if s["status"] == "located_not_read")
    assert read + unread == total
    assert f"Of {total} sources, {read} were read" in note
    assert f"(A1 to A{total})" in note
    assert f"{read} sources carry `status: read`" in note
    words = {6: "six", 7: "seven", 8: "eight"}
    assert f"replace the {words[unread]} unread sources" in note
