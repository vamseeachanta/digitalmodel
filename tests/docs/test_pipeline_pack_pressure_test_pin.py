"""The pipeline pack must not credit #5791 to code pin 5721ea1b4 (review r4, PR #5837).

At the pin `dnv_system_pressure_test` cites DNV-ST-F101 Eq. (5.16) and
returns 1.25 p_d (25.00 MPa at 20 MPa). #5791 (branch commit d38418f1fc)
cites DNV-OS-F101 (October 2013) B200 / Table 5-9 and, at zero static head,
returns alpha_spt x gamma_inc x p_d (1.05 x 1.10 x 20 = 23.10 MPa).

Review r5: at the pin `dnv_pressure_containment_check` cites DNV-ST-F101
Section 5.4.2.1 and divides p_b by gamma_inc = 1.10. The DNV-OS-F101
(October 2013) D201, Eq. 5.6 wording and the gamma_m x gamma_SC divisor came
with #5151 and are cited at d38418f1fc.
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
CONTAIN_LABEL = "(#5151 at d38418f1fc)"
CONTAIN_SPLIT = "; #5151 replaces"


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
    branch = bullet.split("#5791 replaces", 1)[1].split(CONTAIN_SPLIT, 1)[0]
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


def test_pin_containment_clause_is_st_f101_5421_not_d201():
    pin = _pin_part(_bullet())
    assert "D201" not in pin
    assert "Eq. 5.6" not in pin
    assert "Section 5.4.2.1" in pin
    assert "p_li <= p_b / gamma_inc, gamma_inc = 1.10" in pin
    for rng in ("L256-L260", "L280-L281"):
        assert f"pipeline_pressure.py:{rng}]" in pin


def test_d201_cited_at_its_own_revision():
    bullet = _bullet()
    assert bullet.count("D201") == 1
    contain = bullet.split(CONTAIN_SPLIT, 1)[1]
    assert contain.endswith(CONTAIN_LABEL)
    assert "Sec. 5 D201, Eq. 5.6" in contain
    assert f"1.15 x 1.138 = {1.15 * 1.138:.4f}" in contain
    for rng in ("L370-L374", "L412-L413", "L352-L354"):
        assert f"pipeline_pressure.py:{rng}]" in contain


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
        ("5721ea1b4", 256, 260, ["DNV-ST-F101 Section 5.4.2.1", "p_li <= p_b(t1) / gamma_inc"]),
        ("5721ea1b4", 280, 281, ["p_b_allowable = p_b / GAMMA_INC"]),
        ("d38418f1fc", 370, 374, ["DNV-OS-F101, October 2013, Sec. 5 D201, Eq. 5.6"]),
        ("d38418f1fc", 412, 413, ["GAMMA_M * dnv_containment_resistance_factor"]),
        ("d38418f1fc", 352, 354, ["2.0 * t1 / (D - t1) * f_cb * 2.0 / math.sqrt(3.0)"]),
    ],
)
def test_cited_ranges_hold_the_described_code(rev, start, end, needles):
    lines = _show(rev)
    if lines is None:
        pytest.skip(f"git object {rev} not available (shallow clone)")
    span = "\n".join(lines[start - 1 : end])
    for needle in needles:
        assert needle in span


def test_containment_verdict_differs_between_bases():
    # Review r5 case: the pin's basis passes, the D201 basis fails.
    from digitalmodel.subsea.pipeline.pipeline_pressure import (
        PipeMaterial,
        dnv_pressure_containment_check,
    )

    pin_u = 16.1 / (2 * 0.02 / 1.0 * 450 / 1.10)
    assert pin_u == pytest.approx(0.983889, abs=1e-6)
    res = dnv_pressure_containment_check(16.1, 1.0, 0.02, PipeMaterial("synthetic", 450, 550))
    p_b = (0.04 / 0.98) * (2 / 3**0.5) * 432
    assert res["p_b"] == pytest.approx(p_b, rel=1e-12)
    assert res["p_b_allowable"] == pytest.approx(p_b / (1.15 * 1.138), rel=1e-12)
    assert res["utilization"] == pytest.approx(1.034854, abs=1e-6)
    assert res["pass"] is False
