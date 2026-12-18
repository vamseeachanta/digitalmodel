"""Offline checks of the NDBC extreme-value example against independent values."""
import importlib.util
import json
from pathlib import Path

import pytest

EXAMPLE = Path(__file__).resolve().parents[3] / "examples/workflows/ndbc-extreme-value"


@pytest.fixture(scope="module")
def example():
    spec = importlib.util.spec_from_file_location("ndbc_extreme_value_run", EXAMPLE / "run.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def summary(example):
    return example.summarise()


def test_gumbel_levels_hand_values(summary):
    """Method of moments on the 11 maxima, worked separately to 30 digits.

    mean 5.341818181818182, s 1.142915729017833, scale = s sqrt(6)/pi,
    loc = mean - gamma scale, level = loc - scale ln(-ln(1 - 1/T)).
    """
    assert summary["gumbel"]["loc_m"] == pytest.approx(4.82744529201928, rel=1e-12)
    assert summary["gumbel"]["scale_m"] == pytest.approx(0.891127737994859, rel=1e-12)
    assert [row["gumbel_m"] for row in summary["return_levels"]] == pytest.approx(
        [6.832810038064756, 8.304571062060336, 8.926765866915494], rel=1e-12)


def test_encounter_probability_hand_values(summary):
    """1 - (1 - 1/T)**25 for T = 10, 50 and 100 years."""
    assert [row["encounter_probability"] for row in summary["return_levels"]] == pytest.approx(
        [0.9282102012308147, 0.3965352702211031, 0.2221786406008532], rel=1e-12)


def test_gev_fit_matches_independent_mle(summary):
    """Reference: separate Nelder-Mead minimisation from three starting points."""
    gev = summary["gev"]
    assert [gev["loc_m"], gev["scale_m"], gev["xi"]] == pytest.approx(
        [4.735769, 0.814582, 0.171501], abs=1e-3)
    assert [row["gev_m"] for row in summary["return_levels"]] == pytest.approx(
        [6.972872, 9.260581, 10.440377], abs=5e-3)
    assert summary["n"] == 11
    assert 0.0 < gev["ks_statistic"] < 1.0


def test_run_writes_labelled_results_outside_the_example(example, tmp_path, capsys):
    before = {path.name for path in EXAMPLE.iterdir()}
    assert example.main(["--output-dir", str(tmp_path / "out")]) == 0
    assert {path.name for path in EXAMPLE.iterdir()} == before
    written = json.loads(
        (tmp_path / "out/ndbc_extreme_value_summary.json").read_text(encoding="utf-8"))
    assert written["qualification"] == "screening_only"
    assert written["n"] < 15 and "not established" in written["tail_statement"]
    assert (tmp_path / "out/return_levels.png").read_bytes()[:8] == b"\x89PNG\r\n\x1a\n"
    printed = capsys.readouterr().out
    assert "screening_only" in printed and "not established" in printed
    for period, gumbel, gev, probability in (
            (10, 6.8, 7.0, 92.8), (50, 8.3, 9.3, 39.7), (100, 8.9, 10.4, 22.2)):
        assert (f"{period} years: Gumbel {gumbel} m, GEV {gev} m, "
                f"encounter probability {probability} % in 25 years") in printed


def test_readme_table_matches_the_calculation(summary):
    text = (EXAMPLE / "README.md").read_text(encoding="utf-8")
    for row in summary["return_levels"]:
        assert (f"| {row['return_period_years']} | {row['gumbel_m']:.1f} | {row['gev_m']:.1f} "
                f"| {100 * row['encounter_probability']:.1f} % |") in text
