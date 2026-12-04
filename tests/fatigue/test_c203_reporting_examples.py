"""Check the plotted C203 curves and the basis for illustrative seawater factors."""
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
