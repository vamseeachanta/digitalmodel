"""The pipeline pack must not credit #5791 to code pin 5721ea1b4 (review r4, PR #5837).

At the pin `dnv_system_pressure_test` cites DNV-ST-F101 Eq. (5.16) and
returns 1.25 p_d (25.00 MPa at 20 MPa). #5791 (branch commit d38418f1fc)
cites DNV-OS-F101 (October 2013) B200 / Table 5-9 and, at zero static head,
returns alpha_spt x gamma_inc x p_d (1.05 x 1.10 x 20 = 23.10 MPa).
"""

import subprocess
from pathlib import Path

import pytest

from digitalmodel.subsea.pipeline.pipeline_pressure import dnv_system_pressure_test

ROOT = Path(__file__).resolve().parents[2]
PACK = ROOT / "src/digitalmodel/subsea/pipeline/docs/agent-pack.md"
SRC = "src/digitalmodel/subsea/pipeline/pipeline_pressure.py"
PIN_CITE = "[src/digitalmodel/subsea/pipeline/pipeline_pressure.py:L296-L306]"
BRANCH_LABEL = "(#5791 at d38418f1fc)"


def _bullet() -> str:
    rows = [
        line
        for line in PACK.read_text(encoding="utf-8").splitlines()
        if line.startswith("- DNV-ST-F101 (2021), pressure containment:")
    ]
    assert len(rows) == 1
    return rows[0]


def _pin_part(bullet: str) -> str:
    # Everything before the #5791 sentence is attributed to the code pin.
    return bullet.split("#5791 replaces", 1)[0]


def test_pin_claim_is_eq_5_16_not_5791():
    pin = _pin_part(_bullet())
    assert "#5791" not in pin
    assert "B200" not in pin
    assert "Table 5-9" not in pin
    assert "`dnv_system_pressure_test` cites Eq. (5.16)" in pin
    assert PIN_CITE in pin


def test_5791_cited_separately_at_its_revision():
    bullet = _bullet()
    assert bullet.count("#5791") == 2  # "#5791 replaces" and its label
    branch = bullet.split("#5791 replaces", 1)[1]
    assert branch.endswith(BRANCH_LABEL)
    assert "B200" in branch and "Table 5-9" in branch
    assert "zero static head" in branch
    assert "pipeline_pressure.py:L430-L482]" in branch


def test_cited_values():
    bullet = _bullet()
    assert f"{1.25 * 20:.2f} MPa at p_d = 20 MPa" in _pin_part(bullet)
    new = dnv_system_pressure_test(20.0)
    assert new == pytest.approx(1.05 * 1.10 * 20)
    assert f"{new:.2f} MPa at p_d = 20 MPa" in bullet.split("#5791 replaces", 1)[1]


def _show(rev: str) -> list[str] | None:
    try:
        out = subprocess.run(
            ["git", "show", f"{rev}:{SRC}"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout
    except (OSError, subprocess.CalledProcessError):
        return None
    return out.splitlines()


@pytest.mark.parametrize(
    ("rev", "start", "end", "needles"),
    [
        ("5721ea1b4", 296, 306, ["def dnv_system_pressure_test", "Eq. (5.16)", "factor: float = 1.25"]),
        ("d38418f1fc", 430, 482, ["Sec. 5 B200", "Table 5-9", "p_li = GAMMA_INC * p_d + static_head"]),
    ],
)
def test_cited_ranges_hold_the_described_code(rev, start, end, needles):
    lines = _show(rev)
    if lines is None:
        pytest.skip(f"git object {rev} not available (shallow clone)")
    span = "\n".join(lines[start - 1 : end])
    for needle in needles:
        assert needle in span
