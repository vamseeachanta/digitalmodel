"""campus_economics input table: load_inputs, base_case and run name a bad input (#7106, F29).

Before the fix a non-numeric value raised ``could not convert string to float``
and a list given for a single-valued input raised a TypeError from deep inside
the calculation; neither named the input.
"""

from __future__ import annotations

import pytest

from digitalmodel.power.datacenter import campus_economics as ce

# [H] synthetic table: the revision W block of the power module report plus comparison inputs.
ROWS = {
    "it_mw": "10", "facility_rate_mm_per_mw": "10", "it_rate_mm_per_mw": "5", "revenue_mm_per_mw_year": "4",
    "pue": "1.25", "utilisation": "0.8", "power_usd_per_mwh": "50", "other_opex_mm_per_mw_year": "0.5",
    "facility_phasing": "1", "block_shares": "1", "block_start_years": "2", "it_life_years": "2",
    "it_generations": "1", "tax_rate": "0.2", "expensed_fraction": "0.85", "amortisation_years": "5",
    "discount_rates": "0.08;0.1", "facility_rate_2026_mm_per_mw": "12", "it_rate_2026_mm_per_mw": "6",
    "revenue_2026_mm_per_mw_year": "5", "rent_usd_per_kw_month": "150", "lng_capex_mm": "100",
    "lng_fee_revenue_mm_per_year": "30", "lng_om_mm_per_year": "5", "lng_contract_years": "2",
}


def table(tmp_path, **changes):
    path = tmp_path / "inputs.csv"
    rows = {**ROWS, **changes}
    path.write_text("KEY,VALUE\n" + "".join(f"{k},{v}\n" for k, v in rows.items()), encoding="utf-8")
    return path


@pytest.mark.parametrize("value", ["abc", ""])
def test_non_numeric_value_names_the_input(tmp_path, value):
    with pytest.raises(ValueError, match="pue"):
        ce.load_inputs(table(tmp_path, pue=value))


@pytest.mark.parametrize("key", ["it_mw", "it_life_years", "tax_rate"])
def test_list_for_a_single_value_input_names_it_in_base_case(tmp_path, key):
    x = ce.load_inputs(table(tmp_path, **{key: "2;3"}))
    with pytest.raises(ValueError, match=f"{key} takes one value"):
        ce.base_case(x)


@pytest.mark.parametrize("key", ["lng_capex_mm", "rent_usd_per_kw_month", "revenue_2026_mm_per_mw_year",
                                 "lng_contract_years"])
def test_list_for_a_comparison_input_names_it_in_run(tmp_path, key):
    x = ce.load_inputs(table(tmp_path, **{key: "2;3"}))
    with pytest.raises(ValueError, match=f"{key} takes one value"):
        ce.run(x)


def test_valid_table_still_runs_and_lists_stay_lists(tmp_path):
    x = ce.load_inputs(table(tmp_path))
    assert x["facility_phasing"] == (1.0,) and x["discount_rates"] == (0.08, 0.1)
    base = ce.base_case(x)
    assert base.block_start_years == (2,) and isinstance(base.it_life_years, int)
    # Revision W of the power report: NPV at 10 % of -74.693 USD million, worked by hand there.
    assert ce.run(x)["base"]["npv_usd_bn"]["10%"] == pytest.approx(-0.074693, abs=5e-7)


def test_duplicate_key_is_still_refused(tmp_path):
    path = table(tmp_path)
    path.write_text(path.read_text(encoding="utf-8") + "pue,1.3\n", encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate input pue"):
        ce.load_inputs(path)
