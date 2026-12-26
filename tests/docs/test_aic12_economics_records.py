"""Structural and arithmetic checks for the AIC-12 economics records (PR #5867)."""

import math
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
NOTE = ROOT / "docs/research/ai-compute-infrastructure/aic-12-economics-analogy-matrix"
RECORDS = NOTE.with_suffix(".records.yaml")
SOURCES = NOTE.with_suffix(".sources.yaml")

# Epoch [S6] and fal [S4] inputs used by the computed rows.
TCO_PER_MW_YEAR = 8_500_000
GPUS_PER_MW = 1000 / 120 * 72
PUE = 1.14
PRICE = 0.0834
UTILISATION = 0.71
KW_PER_GPU = 120 / 72 * PUE


@pytest.fixture(scope="module")
def records():
    return yaml.safe_load(RECORDS.read_text(encoding="utf-8"))


def _rows(records):
    return records["economics_ladder"] + records["siting_options"] + records["analogy_matrix"]


def _value(records, item):
    matches = [r for r in records["economics_ladder"] if r["item"] == item]
    assert len(matches) == 1, item
    return matches[0]["value"]


def test_no_scalar_is_split_into_a_null_key(records):
    # Unquoted commas in flow mappings create extra keys with null values.
    nulls = [(k, r) for r in _rows(records) for k, v in r.items() if v is None]
    assert nulls == []


def test_numeric_values_are_finite_numbers(records):
    # YAML reads .nan / .inf as floats and yes/no as booleans; none belongs here.
    bad = []
    for row in _rows(records):
        value = row.get("value")
        if isinstance(value, bool) or (isinstance(value, float) and not math.isfinite(value)):
            bad.append(row)
    assert bad == []


def test_labels_are_distinct(records):
    options = [r["option"] for r in records["siting_options"]]
    assert len(options) == len(set(options))
    items = [r["item"] for r in records["economics_ladder"]]
    assert len(items) == len(set(items))
    assert "Land hall, air cooled" in options
    assert "Land hall, direct liquid cooling" in options


def test_every_cited_source_is_listed(records):
    listed = {s["id"] for s in yaml.safe_load(SOURCES.read_text(encoding="utf-8"))["sources"]}
    cited = set()
    for row in _rows(records):
        for key in ("source", "evidence"):
            refs = row.get(key, [])
            cited.update([refs] if isinstance(refs, str) else refs)
    assert {c for c in cited if c.startswith("S")} <= listed


def test_energy_share_uses_one_basis(records):
    available = TCO_PER_MW_YEAR / (GPUS_PER_MW * 8760)
    used = available / UTILISATION
    energy_used = KW_PER_GPU * PRICE
    assert _value(records, "LCOC per GPU-hour available") == round(available, 2)
    assert _value(records, "LCOC per GPU-hour used at 71 % utilisation") == round(used, 2)
    assert _value(records, "Energy per GPU-hour used") == round(energy_used, 3)
    assert _value(records, "Energy per GPU-hour available") == round(energy_used * UTILISATION, 3)
    share = _value(records, "Energy share of LCOC (same basis, used or available)")
    assert share == round(100 * energy_used / used, 2) == 6.96


def test_quarter_share_electricity_price(records):
    used = TCO_PER_MW_YEAR / (GPUS_PER_MW * 8760) / UTILISATION
    rest = used - KW_PER_GPU * PRICE
    at_030 = KW_PER_GPU * 0.30 / (rest + KW_PER_GPU * 0.30)
    assert _value(records, "Energy share of LCOC at 0.30 USD/kWh") == round(100 * at_030, 1) == 21.2
    price_25 = rest / (3 * KW_PER_GPU)
    assert _value(records, "Electricity price at which energy is 25 % of LCOC") == round(price_25, 3)
    assert round(price_25, 2) == 0.37


def test_orbital_launch_parity_states_utilisation(records):
    full = 8760 * PUE * PRICE * 5
    at_71 = full * UTILISATION
    assert _value(records, "Terrestrial energy per installed kW over 5 years, full load") == round(full)
    assert _value(records, "Terrestrial energy per installed kW over 5 years, 71 % utilisation") == round(at_71)
    assert _value(records, "Launch mass for energy parity at 200 USD/kg, full load") == round(full / 200, 2)
    assert _value(records, "Launch mass for energy parity at 200 USD/kg, 71 % utilisation") == round(at_71 / 200, 2)


def test_cushman_average_keeps_us_and_canada_scope(records):
    # The publisher's 3 Sep 2026 release [S28] puts the USD 17.6m/MW average
    # across the United States and Canada, excluding chips and GPUs.
    items = [r["item"] for r in records["economics_ladder"]]
    assert not [i for i in items if i.startswith("US greenfield")]
    row = [r for r in records["economics_ladder"] if r["value"] == 17.6]
    assert len(row) == 1
    assert "US and Canada" in row[0]["item"]
    assert "S28" in row[0]["source"]
    assert "MW basis not stated" in row[0]["note"]
    assert "excluding chips and GPUs" in row[0]["note"]
    note = NOTE.with_suffix(".md").read_text(encoding="utf-8")
    assert "United States average" not in note


def test_siting_saving_is_judged_on_total_cost(records):
    # Epoch [S6] annualized cost, USD million per year: 7,608 capital + 903 opex.
    total, energy, saved_share, added_it = 8511, 594, 0.10, 20
    after = total - saved_share * energy + added_it
    assert _value(records, "Siting example: annualized cost after 10 % energy saving and 20 USD million added IT cost") == round(after, 1) == 8471.6
    assert _value(records, "Siting example: net annual saving") == round(total - after, 1) == 39.4
    # Output loss that would cancel the saving per useful GPU-hour.
    assert _value(records, "Siting example: output loss that cancels the saving") == round(100 * (1 - after / total), 2)
    note = NOTE.with_suffix(".md").read_text(encoding="utf-8")
    assert "They pay only if they do not raise" not in note


def test_absorbed_heat_reduces_radiator_capacity(records):
    # NASA SST-SOA 7.1 Eq. (1) [S30]: absorbed heat sits with Q_gen, so the
    # steady-state capacity for internal heat is radiation minus absorbed heat.
    sigma = 5.670374419e-8  # NIST CODATA [S29]
    radiated = sigma * 1.0 * 1.0 * 1.0 * (300.0**4 - 3.0**4)
    assert round(radiated, 2) == 459.30
    assert round(radiated - 100.0, 2) == 359.30  # a 400 W load must fail
    orbital = [r for r in records["analogy_matrix"] if r["ai_item"] == "Orbital cluster"]
    assert len(orbital) == 1
    yaml_note = orbital[0]["note"]
    md_note = NOTE.with_suffix(".md").read_text(encoding="utf-8")
    for text in (yaml_note, md_note):
        assert "Q_internal,max" in text
        assert "plus absorbed" not in text
    assert "- Q_absorbed" in yaml_note
    assert "− Q_absorbed" in md_note
    assert "ThermalAnalysisGenerator.generate_radiation_bcs" in yaml_note
    assert "ThermalAnalysisGenerator.generate_radiation_bcs" in md_note
