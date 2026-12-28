# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7104)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("field_development_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-11):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-9)


# Arps (1945) in rate form, written independently of the engine's log form:
# q(t) = qi / (1 + b D t)^(1/b); Np to rate q is qi^b / ((1 - b) D) * (qi^(1-b) - q^(1-b)),
# with the exponential (b = 0) and harmonic (b = 1) limits.
def hand_rate(qi, d, b, t):
    if t <= 0:
        return qi
    return qi * math.exp(-d * t) if b == 0 else qi / (1 + b * d * t) ** (1 / b)


def hand_tail_to_rate(qi, d, b, q):
    if b == 0:
        return (qi - q) / d
    if b == 1:
        return qi / d * math.log(qi / q)
    return qi**b / ((1 - b) * d) * (qi ** (1 - b) - q ** (1 - b))


def hand_tail_to_time(qi, d, b, t):
    return hand_tail_to_rate(qi, d, b, hand_rate(qi, d, b, t))


def hand_time_to_rate(qi, d, b, q):
    if b == 0:
        return math.log(qi / q) / d
    return ((qi / q) ** b - 1) / (b * d)


def hand_well_cumulative(t, w):
    """Ramp triangle, plateau rectangle, Arps tail cut at the economic limit."""
    r, p, q, d, b, lim = (w[k] for k in ("ramp_days", "plateau_days", "plateau_rate",
                                         "decline_per_day", "b", "limit"))
    if t <= 0:
        return 0.0
    if t < r:
        return q * t * t / (2 * r)
    tail = min(max(t - r - p, 0.0), hand_time_to_rate(q, d, b, lim))
    return q * r / 2 + q * min(t - r, p) + hand_tail_to_time(q, d, b, tail)


def hand_water(n0, n1, f0, slope):
    """Integral of f/(1-f) dN with f = f0 + slope N: [-ln(1-f) - f] / slope."""
    def g(n):
        f = f0 + slope * n
        return -math.log(1 - f) - f
    return (g(n1) - g(n0)) / slope


def assert_oracle(data):
    i = data["inputs"]
    w = i["well"]
    assert (w["ramp_days"], w["plateau_days"], w["plateau_rate"]) == (90.0, 365.0, 20000.0)
    assert (w["decline_per_day"], w["b"], w["limit"]) == (0.0012, 0.5, 1500.0)
    assert i["second_well_start_day"] == 180.0

    worked = data["worked"]
    # Numbers written out for the single well, b = 0.5:
    # ramp 20000 * 90 / 2 = 900 000 bbl; plateau 20000 * 365 = 7 300 000 bbl;
    # tail sqrt(20000) / (0.5 * 0.0012) * (sqrt(20000) - sqrt(1500)) = 24 204 624.04 bbl.
    close(worked["ramp_bbl"], 900000.0)
    close(worked["plateau_bbl"], 7300000.0)
    assert worked["tail_bbl"] == pytest.approx(24204624.04, abs=0.01)
    close(worked["eur_bbl"], 900000.0 + 7300000.0 + hand_tail_to_rate(20000, 0.0012, 0.5, 1500))
    # Time to the limit after decline starts: (sqrt(20000/1500) - 1) / 0.0006 = 4419.14 d.
    assert worked["days_to_limit_after_plateau"] == pytest.approx(4419.14, abs=0.01)
    close(worked["days_to_limit_after_plateau"], hand_time_to_rate(20000, 0.0012, 0.5, 1500))
    # Rate at day 1000: 20000 / (1 + 0.0006 * 545)^2 = 11 357.64 bbl/d.
    assert worked["rate_day_1000"] == pytest.approx(11357.64, abs=0.01)
    close(worked["rate_day_1000"], hand_rate(20000, 0.0012, 0.5, 545))
    assert worked["rate_after_limit"] == 0.0

    # Field of two identical wells, the second starting at day 180.
    knots = i["watercut_knots"]
    (n0, f0), (n1, f1) = knots
    slope = (f1 - f0) / (n1 - n0)
    previous = previous_cap = 0.0
    cap = i["gas_cap"]
    for row in data["field_periods"]:
        end = row["end_day"]
        cum = hand_well_cumulative(end, w) + hand_well_cumulative(end - 180.0, w)
        close(row["cumulative_oil_bbl"], cum)
        close(row["oil_bbl"], cum - previous)
        close(row["water_bbl"], hand_water(previous, cum, f0, slope), rel=1e-9)
        close(row["associated_gas_scf"], (cum - previous) * i["associated_gor"])
        close(row["solution_gas_scf"], (cum - previous) * i["solution_gor"])
        elapsed = max(end - cap["start_day"], 0.0)
        cap_cum = cap["rate"] / cap["decline_per_day"] * (1 - math.exp(-cap["decline_per_day"] * elapsed))
        close(row["gas_cap_scf"], cap_cum - previous_cap, rel=1e-9)
        previous, previous_cap = cum, cap_cum

    for row in data["b_sweep"]:
        b = row["b"]
        close(row["eur_bbl"], 900000.0 + 7300000.0 + hand_tail_to_rate(20000, 0.0012, b, 1500))
        close(row["days_to_limit_after_plateau"], hand_time_to_rate(20000, 0.0012, b, 1500))
    eurs = sorted(r["eur_bbl"] for r in data["b_sweep"])
    produced = data["reserves"]["produced_bbl"]
    close(produced, hand_well_cumulative(data["field_periods"][-1]["end_day"], w))
    left = [e - produced for e in eurs]
    # numpy linear quantiles on five samples: positions 0.4, 2 and 3.6.
    close(data["reserves"]["one_p_bbl"], left[0] + 0.4 * (left[1] - left[0]))
    close(data["reserves"]["two_p_bbl"], left[2])
    close(data["reserves"]["three_p_bbl"], left[3] + 0.6 * (left[4] - left[3]))
    # Type curve: shapes (0.25, 0.5, 1) and (1, 0.5, 0.2); mean (0.625, 0.5, 0.6) / 0.625 * 100.
    assert data["type_curve"]["rates"] == pytest.approx([100.0, 80.0, 96.0], rel=1e-12)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["field_periods"][2]["water_bbl"] *= 1.0001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


def test_interpolated_estimate_has_four_of_five_exceedances():
    data = builder().calculate()
    res = data["reserves"]
    assert sum(r["eur_bbl"] - res["produced_bbl"] >= res["one_p_bbl"]
               for r in data["b_sweep"]) == 4
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "4 of 5 scenarios (80%)" in page and "as the PRMS exceedance" not in page
    assert "giving 0.378 MMbbl" in page


def test_omitted_fluid_defaults():
    from digitalmodel.field_development.production_profile import generate_production_profile
    from digitalmodel.field_development.production_schedule import WellSchedule

    well = WellSchedule(0, 90, 365, 20000, 0, 0.5, 1500)
    period, = generate_production_profile([well], period_ends_days=[365])
    assert period.water_bbl == period.associated_gas_scf == 0
    gas, = generate_production_profile([well], period_ends_days=[365], solution_gor_scf_per_bbl=500)
    assert gas.associated_gas_scf == gas.solution_gas_scf == 6_400_000 * 500
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "dry oil" in page and "associated GOR defaults to solution GOR" in page


def test_constant_production_requires_end_day():
    from digitalmodel.field_development.production_schedule import WellSchedule, estimated_ultimate_recovery

    well = WellSchedule(0, 90, 365, 20000, 0, 0.5, 1500)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    with pytest.raises(ValueError, match="Unbounded"):
        estimated_ultimate_recovery([well])
    assert estimated_ultimate_recovery([well], end_day=1825) == pytest.approx(35_600_000)
    assert "positive constant production requires a finite end day" in page
