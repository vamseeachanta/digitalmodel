"""Independent checks of the pressure-only nozzle fatigue screen."""

import pytest

from examples.calculix.nozzle_fatigue import screen
from examples.calculix.nozzle_figures import DOCS


def test_saved_junction_range_and_hand_calculation():
    study = (DOCS / "calculix-nozzle-vessel.md").read_text(encoding="utf-8")
    report = (DOCS / "calculix-nozzle-report.html").read_text(encoding="utf-8")
    cases = screen(study)
    # D in air, DNV-RP-C203 (2011) Table 2-1. All ranges exceed the knee.
    # The saved 0.3125 mm row gives the full range from zero, in MPa.
    base_cycles = 10**12.164 / 193.403**3
    assert [case.factor for case in cases] == [0.9, 1, 1.1]
    for case, cube in zip(cases, (0.729, 1, 1.331), strict=True):
        assert case.range_mpa == pytest.approx(193.403 * case.factor)
        assert case.cycles == pytest.approx(base_cycles / cube)
        assert case.damage_per_cycle == pytest.approx(cube / base_cycles, abs=1e-12)
        # Both report tables must stay in step with the checked calculation.
        cells = [
            f"{case.factor:.2f}",
            f"{case.range_mpa:.4f}",
            f"{case.cycles:,.0f}",
            f"{case.damage_per_cycle * 1e6:.4f} × 10⁻⁶",
        ]
        assert "| " + " | ".join(cells) + " |" in study
        assert "<td>" + "</td><td>".join(cells) + "</td>" in report


SAMPLE = """| h (mm) | Edge maximum | M | M+B |
|---:|---:|---:|---:|
| 2.5000 | 210 | 65 | 90 |
| 1.2500 | 230 | 65 | 95 |
| 0.6250 | 250 | 65 | 98 |
| 0.3125 | 300 | 65 | {stress} |
"""


def test_screen_follows_the_saved_face_value():
    # At 100 MPa, subtract 3 log10(100) = 6 from the log intercept.
    case = screen(SAMPLE.format(stress=100))[1]
    assert case.range_mpa == 100
    assert case.cycles == pytest.approx(10**6.164)


@pytest.mark.parametrize("stress", [0, -1, "nan", "inf"])
def test_invalid_stress_cannot_give_unlimited_life(stress):
    with pytest.raises(ValueError, match="positive"):
        screen(SAMPLE.format(stress=stress))


def test_missing_fine_mesh_cannot_silently_use_coarser_result():
    with pytest.raises(ValueError, match="four-mesh"):
        screen(SAMPLE.split("| 0.3125")[0])
