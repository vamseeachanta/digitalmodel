"""Check the plotted C203 curves and the basis for illustrative seawater factors."""
import math
import re
from pathlib import Path

import pytest
import yaml

from digitalmodel.fatigue.sn_library import get_library_curve


EXAMPLES = Path(__file__).resolve().parents[2] / "examples" / "reporting"


def read_report(name):
    return yaml.safe_load((EXAMPLES / f"{name}.yaml").read_text(encoding="utf-8"))


@pytest.mark.parametrize(("name", "detail_class"), [
    ("fatigue-pipeline-girth-weld", "D"),
    ("fatigue-scr-touchdown", "E"),
])
def test_plotted_endurance_matches_cp_curve(name, detail_class):
    report = read_report(name)
    chart = next(chart for chart in report["charts"] if chart["id"] == "sn_curve")
    points = next(series["data"] for series in chart["datasets"]
                  if series["label"] == f"DNV {detail_class} Curve")
    curve = get_library_curve(f"DNV-RP-C203:{detail_class}:seawater_cp")
    for stress, cycles in points:
        assert float(cycles) == pytest.approx(curve.cycles(stress), abs=0.5)
    # The log-log line between samples must break at the change of slope.
    assert any(stress == pytest.approx(curve.switch_stress) and cycles == curve.n_transition
               for stress, cycles in points)


def test_spectral_seawater_factors_are_example_assumptions():
    report = read_report("spectral-fatigue-dnv-rp-c203")
    detail = next(step["detail"] for step in report["calculations"] if step["step"] == 4)
    assumptions = " ".join(report["assumptions"])
    for text in (detail, assumptions):
        assert "illustrative" in text.lower()
        assert "Table 2-2" not in text
    for section, field in (("outputs", "notes"), ("results", "acceptance")):
        factors = {row["name"]: row for row in report[section]}
        for name in ("SW+CP reduction factor", "SW free-corrosion factor"):
            assert "illustrative" in factors[name][field].lower()
            assert "DNV" not in factors[name][field]


def test_pipeline_damage_and_life_match_published_histogram():
    report = read_report("fatigue-pipeline-girth-weld")
    inputs = {row["symbol"]: row["value"] for row in report["inputs"]}
    outputs = {row["symbol"]: row for row in report["outputs"]}
    histogram = next(chart for chart in report["charts"] if chart["id"] == "stress_histogram")
    counts = {stress: float(count) for stress, count in histogram["datasets"][0]["data"]}
    curve = get_library_curve("DNV-RP-C203:D:seawater_cp")
    endurance = {stress: curve.cycles(stress * inputs["SCF"]) for stress in counts}
    damage = sum(count / endurance[stress] for stress, count in counts.items())
    assert outputs["D"]["value"] == pytest.approx(damage, abs=0.0005)

    factored = outputs["D_{factored}"]
    assert factored["value"] == pytest.approx(damage * inputs["DFF"], abs=0.005)
    assert factored["value"] > factored["limit"]
    assert factored["pass_fail"] == "fail"
    life = outputs["T_{calc}"]
    assert life["value"] == pytest.approx(inputs["T_d"] / damage, abs=0.005)
    assert life["value"] < outputs["T_{req}"]["value"] == inputs["T_d"] * inputs["DFF"]
    assert life["pass_fail"] == "fail"

    table = next(table for table in report["data_tables"] if table["id"] == "damage_contributors")
    rows = table["rows"]
    assert sorted(row[0] for row in rows) == sorted(counts)
    cumulative = 0.0
    for stress, count, allowable, fraction, running_total in rows:
        assert float(count) == counts[stress]
        assert float(allowable) == pytest.approx(endurance[stress], abs=0.5)
        increment = counts[stress] / endurance[stress]
        cumulative += increment
        assert fraction == pytest.approx(increment, abs=0.0000005)
        assert running_total == pytest.approx(cumulative, abs=0.0000005)


def test_spectral_log_intercept_matches_calculation_input():
    inputs = {row["symbol"]: row for row in read_report("spectral-fatigue-dnv-rp-c203")["inputs"]}
    match = re.search(r"log(?:10)?\(A\) = ([\d.]+)", inputs["C"]["notes"])
    assert match is not None
    assert float(match[1]) == pytest.approx(math.log10(float(inputs["A"]["value"])), abs=0.000005)


def test_pipeline_cycles_and_plotted_ranges_match_the_histogram():
    report = read_report("fatigue-pipeline-girth-weld")
    inputs = {row["symbol"]: row["value"] for row in report["inputs"]}
    charts = {chart["id"]: chart["datasets"] for chart in report["charts"]}
    bins = [(stress, float(count)) for stress, count in charts["stress_histogram"][0]["data"]]
    assert sum(count for _, count in bins) == float(inputs["N_{total}"])
    applied = next(row["data"] for row in charts["sn_curve"] if row["label"].startswith("Applied"))
    assert [(stress, float(count)) for stress, count in applied] == [
        (stress * inputs["SCF"], count) for stress, count in bins]


def test_spectral_narrow_band_rate_matches_the_stated_equation():
    report = read_report("spectral-fatigue-dnv-rp-c203")
    # D_dot = nu_0 / A * (2 sqrt(2) sigma)^m * Gamma(1 + m/2); sigma 40 MPa, 0.1 Hz, m = 3.
    rate = 0.1 / 5.73e11 * (2 * math.sqrt(2) * 40) ** 3 * math.gamma(2.5)
    stated = [float(row["value"]) for section in ("outputs", "results")
              for row in report[section] if row["name"].startswith("Narrow-band damage rate")]
    assert stated == pytest.approx([rate, rate], rel=0.002)
    days = 1 / rate / 86400
    assert days < 25 * 365.25 * 3
    assert "fails" in report["conclusions"]["adequacy"]
    assert f"{days:.1f} days" in report["conclusions"]["adequacy"]
