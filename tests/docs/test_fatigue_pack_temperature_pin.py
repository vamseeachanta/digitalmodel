"""The fatigue pack must not credit #5787 to main 205ab782a (review r3, PR #5837).

At main 205ab782a only free corrosion used DNV-RP-C203 Eq. (1.2.1); the
other environments used 1 - 0.0007 (T - 100). #5787 (branch commit
95a9be287) applies Eq. (1.2.1) to every environment.
"""

import re
import subprocess
from pathlib import Path

import pytest

from digitalmodel.fatigue.environmental_correction import temperature_derating_factor

ROOT = Path(__file__).resolve().parents[2]
PACK = ROOT / "src/digitalmodel/fatigue/docs/agent-pack.md"
MAIN_LABEL = "(main 205ab782a)"
BRANCH_LABEL = "(#5787 at 95a9be287)"


def _row() -> str:
    rows = [
        line
        for line in PACK.read_text(encoding="utf-8").splitlines()
        if line.startswith("| `zone_factor`, `temperature_derating_factor`")
    ]
    assert len(rows) == 1
    return rows[0]


def _clauses(row: str, label: str) -> list[str]:
    # Each labelled claim is the text between the previous ';' and its label.
    return [m.group(1) for m in re.finditer(r"([^;]*)" + re.escape(label), row)]


def test_main_pin_claim_is_free_corrosion_only():
    main = _clauses(_row(), MAIN_LABEL)
    assert len(main) == 1
    assert "every environment" not in main[0]
    assert "only free corrosion" in main[0]
    assert "1 - 0.0007 (T - 100)" in main[0]


def test_5787_cited_separately_with_its_own_label():
    branch = _clauses(_row(), BRANCH_LABEL)
    assert len(branch) == 1
    assert "every environment" in branch[0]


def test_cited_200c_values():
    row = _row()
    legacy = 1.0 - 0.0007 * (200.0 - 100.0)
    assert f"{legacy:.2f} at 200 °C" in row
    new = temperature_derating_factor(200.0, standard="DNV")
    assert new == pytest.approx(1.0376 - 0.0478 - 0.05488)
    assert f"{new:.5f} at 200 °C" in row


def _show(rev: str) -> list[str] | None:
    try:
        out = subprocess.run(
            ["git", "show", f"{rev}:src/digitalmodel/fatigue/environmental_correction.py"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout
    except (OSError, subprocess.CalledProcessError):
        return None
    return out.splitlines()


@pytest.mark.parametrize(
    ("rev", "start", "end", "needle"),
    [
        ("205ab782a", 150, 158, "1.0 - 0.0007 * (temperature - 100.0)"),
        ("205ab782a", 173, 183, 'inp.environment.lower() != "free_corrosion"'),
        ("95a9be287", 194, 203, "1.0376 - 0.239e-3 * t - 1.372e-6 * t * t"),
        ("95a9be287", 231, 233, 'return temperature_derating_factor(inp.temperature, standard="DNV")'),
    ],
)
def test_cited_ranges_hold_the_described_code(rev, start, end, needle):
    lines = _show(rev)
    if lines is None:
        pytest.skip(f"git object {rev} not available (shallow clone)")
    assert f"environmental_correction.py:L{start}-L{end}]" in _row()
    assert any(needle in line for line in lines[start - 1 : end])
