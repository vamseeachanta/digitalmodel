"""The fatigue engine page prints numbers the code still produces (#913).

Each test reads a number from ``docs/api/structural/fatigue-engine.md``, runs the
example the page shows and compares at the printed precision.
"""
from __future__ import annotations

import re
from math import gamma, sqrt
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.structural.fatigue import (
    LinearDamageAccumulation,
    PowerLawSNCurve,
    get_dnv_curve,
    rainflow_count,
)
from digitalmodel.structural.fatigue.frequency_domain import NarrowBandMethod

REPO_ROOT = Path(__file__).resolve().parents[2]
PAGE = REPO_ROOT / "docs" / "api" / "structural" / "fatigue-engine.md"
PAGE_TEXT = PAGE.read_text(encoding="utf-8")
YEAR_S = 365.25 * 86400.0


def row_value(label: str) -> str:
    """Return the last cell of the table row whose first cell starts with ``label``."""
    for line in PAGE_TEXT.splitlines():
        cells = [c.strip() for c in line.strip().strip("|").split("|")]
        if line.startswith("|") and cells[0].startswith(label):
            return cells[-1]
    raise AssertionError(f"no table row for {label!r}")


def close_at_printed_precision(printed: str, value: float) -> bool:
    """True when ``value`` rounds to ``printed`` at its significant figures."""
    digits = len(re.sub(r"[^0-9]", "", printed.split("e")[0]).lstrip("0"))
    return f"{value:.{max(digits, 1)}g}" == f"{float(printed):.{max(digits, 1)}g}"


def test_page_is_in_mkdocs_nav() -> None:
    nav = yaml.safe_load((REPO_ROOT / "mkdocs.yml").read_text(encoding="utf-8"))["nav"]
    assert "structural/fatigue-engine.md" in str(nav)


def test_gallery_lists_the_page() -> None:
    gallery = (REPO_ROOT / "docs" / "api" / "gallery.md").read_text(encoding="utf-8")
    assert "](structural/fatigue-engine.md)" in gallery
    assert "fatigue engine" not in gallery.split("## Not in this gallery")[1].split("##")[0]


@pytest.mark.parametrize("stress, hand", [("100", 10**12.164 / 100**3), ("40", 10**15.606 / 40**5)])
def test_sn_allowable_cycles(stress: str, hand: float) -> None:
    printed = row_value(stress)
    code = get_dnv_curve("D").get_allowable_cycles(float(stress))
    assert code == pytest.approx(hand, rel=1e-12)
    assert close_at_printed_precision(printed, code), (printed, code)


def test_rainflow_table_and_miner_sum() -> None:
    history = np.array([-2, 1, -3, 5, -1, 3, -4, 4, -2]) * 10.0
    cycles = rainflow_count(history)
    table = {float(r): float(c) for r, c in re.findall(r"^\| (\d+) \| ([\d.]+) \|$", PAGE_TEXT, re.M)}
    assert table == dict(zip(cycles["range"], cycles["count"]))
    # ASTM E1049-85 rainflow example, in its own units, times 10.
    assert table == {30.0: 0.5, 40.0: 1.5, 60.0: 0.5, 80.0: 1.0, 90.0: 0.5}

    curve = get_dnv_curve("D")
    damage = LinearDamageAccumulation().calculate_damage(cycles, curve)["total_damage"]
    hand = sum(n / curve.get_allowable_cycles(s) for s, n in table.items())
    assert damage == pytest.approx(hand, rel=1e-12)
    printed = re.search(r"D = sum\(n / N\) = ([\d.e-]+)", PAGE_TEXT).group(1)
    assert close_at_printed_precision(printed, damage), (printed, damage)


def test_narrow_band_example() -> None:
    single = PowerLawSNCurve("single slope", A=10**12.164, m=3.0, cutoff_cycles=np.inf)
    frequency = np.linspace(0.10, 0.12, 101)
    psd = np.full_like(frequency, 20000.0)
    result = NarrowBandMethod().calculate_damage_rate(frequency, psd, single)

    rate_hand = sqrt((0.12**3 - 0.10**3) / (3 * 0.02))
    damage_hand = rate_hand * (2 * sqrt(2 * 400.0)) ** 3 * gamma(2.5) / 10**12.164
    assert result.spectral_moments.m0 == pytest.approx(400.0, rel=1e-12)
    assert result.expected_cycles_per_second == pytest.approx(rate_hand, rel=1e-5)
    assert result.damage_rate == pytest.approx(damage_hand, rel=1e-5)

    for label, value in (
        ("Variance m0", result.spectral_moments.m0),
        ("Zero up-crossing rate", result.expected_cycles_per_second),
        ("Damage rate", result.damage_rate),
        ("Fatigue life", result.fatigue_life / YEAR_S),
    ):
        printed = row_value(label).replace(",", "")
        assert close_at_printed_precision(printed, value), (label, printed, value)


def test_precision_helper_rejects_a_wrong_number() -> None:
    assert close_at_printed_precision("1.459e6", 1458814.26)
    assert not close_at_printed_precision("1.460e6", 1458814.26)
    assert close_at_printed_precision("400", 399.9999999999998)
