"""Values from a non-publisher copy say so (follow-up to #8196, after-merge read).

``sources.yml`` records ``publisher_copy_checked: false`` for API Bulletin
2INT-MET: its values were taken from a non-publisher copy and were not
checked against an API copy. Each value :func:`extreme_values` returns for
the Gulf regions then carries ``source_copy`` with that statement, so a
``cited`` status is never read as a checked publisher value.
"""

import shutil

import numpy as np
import pytest

from digitalmodel.data_systems.regional_metocean import (
    DATA_DIR,
    NON_PUBLISHER_COPY,
    RegionalMetoceanError,
    expand_metocean_cases,
    extreme_values,
    load_regional_metocean,
)


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


def test_the_source_record_says_no_publisher_copy_was_checked(catalogue):
    assert catalogue.sources["api_2int_met_2007"]["publisher_copy_checked"] is False


@pytest.mark.parametrize("region", ["gom_west", "gom_west_central"])
@pytest.mark.parametrize("period", [10, np.int64(100), 10000])
def test_every_gulf_value_carries_the_copy_status(catalogue, region, period):
    values = extreme_values(catalogue, region, period)
    assert len(values) == 7
    for entry in values.values():
        assert entry["source_copy"] == NON_PUBLISHER_COPY


def test_gulf_cases_carry_the_copy_status_above_the_gate(catalogue):
    (case,) = expand_metocean_cases(["gom_west"], return_periods_years=[100],
                                    water_depths_m=[1500], catalogue=catalogue)
    assert case["environment"]["wave"]["hs_m"]["value"] == 13.1
    assert case["environment"]["wave"]["hs_m"]["source_copy"] == NON_PUBLISHER_COPY
    assert case["environment"]["current"]["surface_current_m_s"]["source_copy"] == (
        NON_PUBLISHER_COPY)


def test_a_source_without_the_flag_adds_no_copy_status(catalogue):
    values = extreme_values(catalogue, "north_sea_buchan_deep", 100)
    assert all("source_copy" not in entry for entry in values.values())


@pytest.mark.parametrize("bad", ["false", "no", 0, 1, None, 0.0, [], "  "])
def test_a_flag_that_is_not_true_or_false_is_refused(tmp_path, bad):
    target = tmp_path / "regional_metocean"
    shutil.copytree(DATA_DIR, target)
    path = target / "sources.yml"
    text = path.read_text(encoding="utf-8")
    old = "    publisher_copy_checked: false\n"
    assert text.count(old) == 1
    path.write_text(text.replace(old, f"    publisher_copy_checked: {bad!r}\n"),
                    encoding="utf-8")
    with pytest.raises(RegionalMetoceanError, match="publisher_copy_checked"):
        load_regional_metocean(target)


@pytest.mark.parametrize("bad", [True, np.True_, np.int64(100).astype("timedelta64[D]"),
                                 float("nan"), None, 100 + 0j, "100", np.ma.masked])
def test_return_period_domain_is_unchanged(catalogue, bad):
    with pytest.raises(RegionalMetoceanError):
        extreme_values(catalogue, "gom_west", bad)
