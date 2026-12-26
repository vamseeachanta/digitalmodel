"""Published availability cases from US Army TM 5-698-1 (issue #8044).

Source: Department of the Army, TM 5-698-1, *Reliability/Availability of
Electrical & Mechanical Systems for Command, Control, Communications, Computer,
Intelligence, Surveillance and Reconnaissance (C4ISR) Facilities*, 19 January
2007, approved for public release, distribution unlimited
(https://armypubs.army.mil/epubs/DR_pubs/DR_a/pdf/web/tm5_698_1.pdf, read
26 Dec 2026). Values only, with locators:

- para 2-3c(1), Eq. 2-9, page 2-9: series 0.99943 x 0.91254 = 0.91202;
- para 2-3c(2), Eq. 2-10, page 2-9: two parallel paths of 0.91202 give 0.99226;
- para 4-5a(3), Eq. 4-1, page 4-8: series 0.99 x 0.99999 x 0.9999 = 0.989891;
- para 4-5a(4), Eq. 4-2, page 4-8: m of n identical units,
  A = sum_{k=m}^{n} n! / (k! (n - k)!) A'^k (1 - A')^(n - k);
- para 4-5a(6), Eqs. 4-3 to 4-5, pages 4-9 and 4-10: breaker-UPS-breaker
  series 0.9999 x 0.999 x 0.9999 = 0.9988002, two such paths in parallel
  0.99999856, in series with a bus of 0.99999: 0.99998856.

The printed values are rounded; each test uses half a unit of the last printed
digit as its tolerance.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.thermal.cooling_redundancy import (
    REFERENCES,
    cooling_redundancy_screen,
    koon_availability,
    parallel_availability,
    series_availability,
)


def test_eq_2_9_series_two_components():
    assert series_availability([0.99943, 0.91254]) == pytest.approx(0.91202, abs=5e-6)


def test_eq_2_10_parallel_two_paths():
    assert parallel_availability([0.91202, 0.91202]) == pytest.approx(0.99226, abs=5e-6)


def test_eq_2_10_equals_one_out_of_two_binomial():
    # Eq. 4-2 with m = 1, n = 2 is the same structure as Eq. 2-10.
    assert koon_availability(2, 1, 0.91202) == pytest.approx(
        parallel_availability([0.91202, 0.91202]), rel=1e-15)


def test_eq_4_1_series_generator_breaker_bus():
    assert series_availability([0.99, 0.99999, 0.9999]) == pytest.approx(0.989891, abs=5e-7)


def test_eq_4_3_to_4_5_redundant_ups_paths_with_bus():
    path = series_availability([0.9999, 0.999, 0.9999])
    assert path == pytest.approx(0.9988002, abs=5e-8)               # Eq. 4-3
    either = parallel_availability([path, path])
    assert either == pytest.approx(0.99999856, abs=5e-9)            # Eq. 4-4
    assert series_availability([0.99999, either]) == pytest.approx(0.99998856, abs=5e-9)  # Eq. 4-5


def test_eq_4_2_m_of_n_matches_term_by_term():
    a = 0.95
    by_eq_4_2 = sum(math.factorial(3) / (math.factorial(k) * math.factorial(3 - k))
                    * a**k * (1 - a) ** (3 - k) for k in range(2, 4))
    assert koon_availability(3, 2, a) == pytest.approx(by_eq_4_2, rel=1e-15)


def test_screen_series_product_reproduces_eq_4_1():
    # A = MTBF / (MTBF + MTTR) set to the three printed component availabilities.
    subsystems = [
        {"name": "generator", "unit_capacity_kw": 1000.0, "configuration": "N",
         "mtbf_h": 99.0, "mttr_h": 1.0},
        {"name": "bus", "unit_capacity_kw": 1000.0, "configuration": "N",
         "mtbf_h": 99999.0, "mttr_h": 1.0},
        {"name": "breaker", "unit_capacity_kw": 1000.0, "configuration": "N",
         "mtbf_h": 9999.0, "mttr_h": 1.0},
    ]
    out = cooling_redundancy_screen(1000.0, subsystems, header="looped")
    assert out["availability"] == pytest.approx(0.989891, abs=5e-7)


def test_references_name_tm_5_698_1():
    assert any("TM 5-698-1" in r and "Eq. 4-2" in r for r in REFERENCES)


@pytest.mark.parametrize("bad", [[], [1.2], [-0.1], [float("nan")], [True], ["0.9"], None])
def test_block_helpers_refuse_bad_input(bad):
    with pytest.raises(ValueError):
        series_availability(bad)
    with pytest.raises(ValueError):
        parallel_availability(bad)
