"""Offline checks for the AIC-08 underwater data-centre records (#5855)."""

import math
import numbers
import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = ROOT / "docs/research/ai-compute-infrastructure"
STEM = "aic-08-underwater-subsea-data-centres"
RHO, G = 1025.0, 9.81  # seawater density and gravity used in the note


@pytest.fixture(scope="module")
def files():
    rec = yaml.safe_load((DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8"))
    src = yaml.safe_load((DOC_DIR / f"{STEM}.sources.yaml").read_text("utf-8"))
    note = (DOC_DIR / f"{STEM}.md").read_text("utf-8")
    projects = {p["id"]: p for p in rec["projects"]}
    costs = {c["id"]: c for c in rec["cost_claims"]}
    return projects, costs, src, note


SOURCE_ID = re.compile(r"\bU\d+\b")
NUM = r"\d+(?:\.\d+)?"


def _texts(value):
    """Yield every string held in a record value, however deeply nested."""
    if isinstance(value, str):
        yield value
    elif isinstance(value, dict):
        for item in value.values():
            yield from _texts(item)
    elif isinstance(value, (list, tuple)):
        for item in value:
            yield from _texts(item)


def _inline_ids(row):
    """Source ids named in a row's text fields (everything but its id and list)."""
    fields = {k: v for k, v in row.items() if k not in ("id", "sources")}
    return {m for text in _texts(fields) for m in SOURCE_ID.findall(text)}


def _range(value):
    """(low, high) of a whole record value: a number, 'a' or 'a-b'.

    The full field must match: trailing text, signs, exponents and thousands
    separators are rejected rather than cut off. Rejects None, booleans, NaN.
    """
    if value is None or isinstance(value, bool):
        raise ValueError(f"no figure: {value!r}")
    if isinstance(value, numbers.Real):
        v = float(value)
        if not math.isfinite(v) or v < 0:
            raise ValueError(f"not a finite non-negative figure: {value!r}")
        return v, v
    m = re.fullmatch(rf"\s*({NUM})(?:\s*-\s*({NUM}))?\s*", str(value))
    if not m:
        raise ValueError(f"not a whole figure or range: {value!r}")
    lo, hi = float(m[1]), float(m[2] or m[1])
    if lo > hi:
        raise ValueError(f"range reversed: {value!r}")
    return lo, hi


def _land_cost(value):
    """C02: '17.6 (range 8.9-23.3)', the average then its defined range, nothing else."""
    m = re.fullmatch(rf"({NUM}) \(range ({NUM})-({NUM})\)", str(value))
    if not m:
        raise ValueError(f"C02 must read 'avg (range lo-hi)': {value!r}")
    avg, lo, hi = (float(g) for g in m.groups())
    if not lo <= avg <= hi:
        raise ValueError(f"C02 average outside its range: {value!r}")
    return avg, (lo, hi)


def _share_of_c02(basis):
    """C01 share 'a-b % of C02', anchored to its '; ' field delimiter."""
    found = re.findall(rf"(?:^|; )({NUM})-({NUM}) % of C02(?=,|;|$)", str(basis))
    if len(found) != 1:
        raise ValueError(f"C01 basis needs one '; a-b % of C02' field: {basis!r}")
    return tuple(float(g) for g in found[0])


def test_every_cited_source_resolves(files):
    projects, costs, src, note = files
    ids = [s["id"] for s in src["sources"]]
    assert len(ids) == len(set(ids))
    cited = set(SOURCE_ID.findall(note))
    for row in list(projects.values()) + list(costs.values()):
        cited.update(row["sources"])
        cited.update(_inline_ids(row))
    assert cited <= set(ids)


def test_inline_citations_are_in_the_row_source_list(files):
    projects, costs, _, _ = files
    missing = {
        row["id"]: sorted(_inline_ids(row) - set(row["sources"]))
        for row in list(projects.values()) + list(costs.values())
    }
    assert {k: v for k, v in missing.items() if v} == {}


def test_it_loads_are_not_mixed_with_supply_or_cumulative_targets(files):
    projects, _, _, _ = files
    # P11: 20 kW is the solar array, not an IT load.
    assert projects["P11"]["it_power_kw"] is None
    assert projects["P11"]["solar_array_kw"] == 20
    # P02 and P10 keep their stated bases, not IT load.
    assert projects["P02"]["it_power_kw"] is None
    assert projects["P02"]["electrical_power_consumption_kw"] == 240
    assert projects["P10"]["it_power_kw"] is None
    assert projects["P10"]["capsule_capacity_kw"] == 500
    # P05 is the cumulative 24 MW target; P04 + P05 must not sum to 26.3 MW.
    p04, p05 = projects["P04"], projects["P05"]
    assert p05["it_power_kw"] is None
    assert p05["cumulative_target_kw"] == 24000
    assert p05["increment_kw"] == p05["cumulative_target_kw"] - p04["it_power_kw"]
    it_sum = sum(p.get("it_power_kw") or 0 for p in projects.values())
    assert it_sum == 2300


def test_lingang_immersion_uses_site_depth_not_cylinder_height(files):
    projects, _, _, note = files
    p04 = projects["P04"]
    assert p04["depth_m"] == 6
    immersion = p04["depth_m"] - p04["cylinder_base_above_seabed_m"]
    assert immersion == pytest.approx(p04["immersion_at_msl_m"])
    p = RHO * G * immersion
    hoop = p * 14000 / (2 * 20) / 1e6
    assert p / 1e3 == pytest.approx(37.20, abs=0.01)
    assert hoop == pytest.approx(13.02, abs=0.01)
    assert "13.02 MPa" in note
    assert "take the base at 17 m" not in note


# Published figures, each read on its primary page (fix round 3).
U47_LAND_USD_M_PER_MW = 17.6  # Cushman & Wakefield, US and Canada average, 2026
U46_BASELINE_USD_M_PER_MW = (10.0, 20.0)  # NetworkOcean launch post, land baseline
U36_LAND_RANGE_USD_M_PER_MW = (8.9, 23.3)  # range recorded with C02 (U36)
LINGANG_USD_M = (222.7, 240.0)  # CNY 1.6 bn as reported in USD (U11, U19)
LINGANG_PLANNED_MW = 24  # cumulative planned capacity (U11, U43)


def test_cost_records_match_published_figures(files):
    _, costs, _, note = files
    assert "baseline" in costs["C04"]["item"]
    assert "close to the USD 17.6" not in note

    c02, c02_range = _land_cost(costs["C02"].get("value_usd_m_per_mw"))
    assert c02 == pytest.approx(U47_LAND_USD_M_PER_MW)
    assert c02_range == pytest.approx(U36_LAND_RANGE_USD_M_PER_MW)
    c04 = _range(costs["C04"].get("value_usd_m_per_mw"))
    assert c04 == pytest.approx(U46_BASELINE_USD_M_PER_MW)

    lo, hi = (usd / LINGANG_PLANNED_MW for usd in LINGANG_USD_M)
    c01 = _range(costs["C01"].get("value_usd_m_per_mw"))
    assert c01 == pytest.approx((lo, hi), abs=0.05)

    share = _share_of_c02(costs["C01"]["basis"])
    assert share == pytest.approx((100 * lo / c02, 100 * hi / c02), abs=0.05)


@pytest.mark.parametrize(
    "bad",
    [None, True, float("nan"), float("inf"), -1, "", "n/a", "-10-20", "10-20,000",
     "17.6e-1", "10-20 extra", "20-10", "1,000"],
)
def test_range_rejects_partial_or_unsupported_figures(bad):
    with pytest.raises(ValueError):
        _range(bad)


@pytest.mark.parametrize(
    "bad",
    ["17.6e-1 (range 8.9-23.3)", "17.6", "17.6 (range 8.9-23.3) x",
     "-17.6 (range 8.9-23.3)", "30 (range 8.9-23.3)", None, float("nan")],
)
def test_land_cost_rejects_anything_but_average_and_range(bad):
    with pytest.raises(ValueError):
        _land_cost(bad)


@pytest.mark.parametrize(
    "bad",
    ["computed; -52.7-56.8 % of C02, scopes", "computed; 52.7-56.8e1 % of C02, x",
     "computed; 52.7-56.8 % of C02x", "computed, 52.7-56.8 % of C02, x", "no share",
     "a; 52.7-56.8 % of C02; 5.27-5.68 % of C02", None],
)
def test_share_rejects_signed_or_unanchored_values(bad):
    with pytest.raises(ValueError):
        _share_of_c02(bad)


def test_parsers_accept_the_recorded_forms_and_numpy_numbers():
    np = pytest.importorskip("numpy")
    assert _range(np.int32(20)) == (20.0, 20.0)
    assert _range(np.float64(17.6)) == (17.6, 17.6)
    assert _range(17) == (17.0, 17.0)
    assert _range("10-20") == (10.0, 20.0)
    assert _range(" 9.3 - 10.0") == (9.3, 10.0)
    assert _land_cost("17.6 (range 8.9-23.3)") == (17.6, (8.9, 23.3))
    assert _share_of_c02("x (9.279-10.000); 52.7-56.8 % of C02, scopes") == (52.7, 56.8)
    with pytest.raises(ValueError):
        _range(np.float32("nan"))
