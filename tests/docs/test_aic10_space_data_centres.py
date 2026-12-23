"""Offline arithmetic checks for the AIC-10 space data centre note (#5855)."""

import math
import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = ROOT / "docs/research/ai-compute-infrastructure"
STEM = "aic-10-space-data-centres"

MU_EARTH = 398600.436  # km3/s2, JPL astrodynamic parameters
R_EARTH = 6371.0  # km, mean radius
PACKING, TEMPERATURE, EOL = 0.85, 0.90, 0.95  # assumed array factors in the note
USABLE_DOD = 0.80  # assumed battery usable fraction
STRUCTURE = 0.15  # assumed structure fraction of the subtotal
LIFE_YR = 5


def _num(value):
    """Return (low, high) from a number or a 'low to high' string."""
    if isinstance(value, (int, float)):
        return float(value), float(value)
    parts = [float(p.replace(",", "")) for p in re.findall(r"[\d.,]+", str(value))]
    return parts[0], parts[-1]


@pytest.fixture(scope="module")
def rec():
    data = yaml.safe_load((DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8"))
    by_id = {r["id"]: r for r in data["inputs"] + data["computed"]}
    by_id.update({p["id"]: p for p in data["projects"]})
    return by_id


@pytest.fixture(scope="module")
def note():
    return (DOC_DIR / f"{STEM}.md").read_text("utf-8")


def _bus_mw(rec):
    eff = _num(rec["I2"]["value"])[0]
    house = _num(rec["I3"]["value"])[0]
    return _num(rec["I1"]["value"])[0] * (1 + house) / eff


def _sunlit_mw(rec):
    """Lossless recharge lower bound: P_sun = P_bus * T / (T - t_ecl)."""
    a = R_EARTH + _num(rec["I10"]["value"])[0]
    period = 2 * math.pi * math.sqrt(a**3 / MU_EARTH) / 60
    t_ecl = _num(rec["I16"]["value"])[0]
    return _bus_mw(rec) * period / (period - t_ecl), period


def test_orbit_period(rec):
    _, period = _sunlit_mw(rec)
    assert _num(rec["C21"]["value"])[0] == pytest.approx(period, abs=0.01)


def test_array_recharges_battery_in_sunlight(rec):
    sunlit, _ = _sunlit_mw(rec)
    s = _num(rec["I5"]["value"])[0]
    for cid, cell in (("C10", 0.30), ("C11", 0.22)):
        area = _num(rec[cid]["value"])[0]
        delivered = area * s * cell * PACKING * TEMPERATURE * EOL / 1e6
        # No shortfall allowed beyond floating-point noise, and the area is the
        # required area rounded up to a whole m2.
        assert delivered >= sunlit * (1 - 1e-12), f"{cid} cannot run the bus and recharge"
        assert area == math.ceil(sunlit * 1e6 / (s * cell * PACKING * TEMPERATURE * EOL))
    assert _num(rec["C22"]["value"])[0] == pytest.approx(sunlit, abs=0.001)


def _mass_t(rec):
    sunlit, _ = _sunlit_mw(rec)
    sp_lo, sp_hi = _num(rec["I13"]["value"])
    array = (sunlit / EOL * 1e3 / sp_hi, sunlit / EOL * 1e3 / sp_lo)
    battery_mwh = _bus_mw(rec) * _num(rec["I16"]["value"])[0] / 60 / USABLE_DOD
    battery = (battery_mwh * 1e3 / 250, battery_mwh * 1e3 / 150)
    it = _num(rec["I15"]["value"])
    area = _num(rec["C6"]["value"])[0]
    rad = tuple(area * m / 1e3 for m in _num(rec["I14"]["value"]))
    loop = tuple(0.3 * r for r in rad)
    return tuple(
        (1 + STRUCTURE) * (it[j] + rad[j] + loop[j] + array[j] + battery[j]) for j in (0, 1)
    ), array, battery_mwh


def test_mass_budget(rec):
    total, array, battery_mwh = _mass_t(rec)
    assert _num(rec["C12"]["value"]) == pytest.approx(array, abs=0.05)
    assert _num(rec["C13"]["value"])[0] == pytest.approx(battery_mwh, abs=0.005)
    assert _num(rec["C14"]["value"]) == pytest.approx(total, abs=0.05)


def test_launch_cost_per_kw_year(rec):
    lo, hi = _num(rec["C14"]["value"])  # t per MW == kg per kW
    for cid, price in (("C15", 200), ("C16", 2720)):
        got = _num(rec[cid]["value"])
        want = (price * lo / LIFE_YR, price * hi / LIFE_YR)
        assert got == pytest.approx(want, rel=0.005)


def test_launch_ceiling_is_a_scenario_not_200(rec, note):
    """Launch $/kg at which launch alone equals ground capital plus energy."""
    lo, hi = _num(rec["C14"]["value"])
    cap = _num(rec["C17"]["value"])
    energy = _num(rec["C18"]["value"])
    ground = (cap[0] + energy[0], cap[1] + energy[1])
    ceiling = _num(rec["C23"]["value"])
    assert ceiling[0] == pytest.approx(ground[0] * LIFE_YR / hi, rel=0.01)
    assert ceiling[1] == pytest.approx(ground[1] * LIFE_YR / lo, rel=0.01)
    assert "needs launch near or below $200/kg" not in note
    assert "at $200/kg matches the terrestrial" not in note


def test_iss_loop_comparison(note):
    assert "15 times the ISS loop" not in note
    assert "30 times one ISS loop" in note


def test_starcloud_radiator_not_black(note):
    assert "two-sided black radiator" not in note
    assert "0.92" in note and "0.09" in note


def test_project_records(rec):
    assert "up to 744 TOPS" in rec["P9"]["hardware"]
    assert "Thales Alenia Space France" in rec["P8"]["owner"]
    assert "company-reported" not in str(rec["P5"]["first_flight"])
    assert "not confirmed" not in rec["P7"]["first_flight"]


def test_undersized_array_is_rejected(rec):
    """An array 1 m2 below the sized value must fail the recharge check."""
    sunlit, _ = _sunlit_mw(rec)
    s = _num(rec["I5"]["value"])[0]
    for cid, cell in (("C10", 0.30), ("C11", 0.22)):
        area = _num(rec[cid]["value"])[0] - 1
        delivered = area * s * cell * PACKING * TEMPERATURE * EOL / 1e6
        assert delivered < sunlit


@pytest.fixture(scope="module")
def src():
    data = yaml.safe_load((DOC_DIR / f"{STEM}.sources.yaml").read_text("utf-8"))
    return {s["id"]: s for s in data["sources"]}


def test_source_entries_match_publications(src, rec, note):
    assert "$250 million" in src["S54"]["citation"]
    assert "$200 million" not in src["S54"]["citation"]
    assert "Conflicting" in src["S30"]["note"]
    assert "S30" not in rec["P9"]["sources"]
    assert "[S63, S30]" not in note
