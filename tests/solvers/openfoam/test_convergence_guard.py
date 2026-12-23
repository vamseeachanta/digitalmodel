"""Convergence guard for OpenFOAM triplets (#5769), without pyGCS installed.

Hand values: NASA NPARC "Examining Spatial (Grid) Convergence" example,
h = 1, 2, 4 and f = 0.97050, 0.96854, 0.96178: p = 1.786170,
f_ext = 0.97130, GCI fine 0.103083 %.
"""

from __future__ import annotations

import dataclasses

import pytest

from digitalmodel.solvers.openfoam.convergence_guard import Triplet, guard, repository_gci

NPARC = Triplet("NPARC", (1.0, 2.0, 4.0), (0.97050, 0.96854, 0.96178), cells=(4, 2, 1))


def test_nparc_example_repository_values():
    out = repository_gci(NPARC)
    assert out["p"] == pytest.approx(1.786170, abs=5e-7)
    assert out["f_ext"] == pytest.approx(0.97130, abs=5e-6)
    assert out["gci_fine_pct"] == pytest.approx(0.103083, abs=5e-7)


def test_nparc_passes_without_pygcs_and_governs_with_repository_gci():
    result = guard(NPARC, use_pygcs=False)
    # p 1.786 is 10.7 % below the formal order 2: reported, not a failure.
    assert result["verdict"] == "PASS"
    assert result["governing_gci_fine_pct"] == pytest.approx(0.103083, abs=5e-7)
    assert any("asymptotic range" in f for f in result["findings"])


def test_order_above_formal_is_capped_with_fs_1_25():
    # f = 1 + 0.1 h^3 on h = 1, 2, 4: p = 3 > 2. Capped GCI on the fine pair:
    # 1.25 * |1.8 - 1.1| / 1.1 / (2^2 - 1) = 26.515 %.
    t = Triplet("cubic", (1.0, 2.0, 4.0), (1.1, 1.8, 7.4))
    result = guard(t, use_pygcs=False)
    assert result["ours"]["p"] == pytest.approx(3.0)
    assert result["governing_gci_fine_pct"] == pytest.approx(125 * 0.7 / 1.1 / 3)
    assert guard(t, target_gci_pct=20, use_pygcs=False)["verdict"] == "FAIL"


def test_time_step_and_courant_checks_fail_the_triplet():
    t = dataclasses.replace(NPARC, dt=(0.01, 0.02, 0.03))  # r_dt 2.0, 1.5 against r_h 2, 2
    result = guard(t, use_pygcs=False)
    assert result["verdict"] == "FAIL"
    assert result["dt_ratio_mismatch"] == pytest.approx(0.25)
    t = dataclasses.replace(NPARC, max_courant=(0.9, 1.1, 0.8), courant_limit=1.0)
    assert guard(t, use_pygcs=False)["verdict"] == "FAIL"


def test_oscillatory_and_degenerate_triplets_are_not_established():
    osc = Triplet("osc", (1.0, 2.0, 4.0), (1.00, 1.05, 0.98))
    assert guard(osc, use_pygcs=False)["verdict"] == "NOT_ESTABLISHED"
    flat = Triplet("flat", (1.0, 2.0, 4.0), (1.0, 1.0, 1.1))
    result = guard(flat, use_pygcs=False)
    assert result["verdict"] == "NOT_ESTABLISHED"
    assert "identical" in result["findings"][-1]


def test_triplet_rejects_bad_inputs():
    with pytest.raises(ValueError):
        Triplet("x", (1, 2, 4), (1, 2, 3), formal_order=0)
    with pytest.raises(ValueError):
        Triplet("x", (1, 2, 4), (1, 2, 3), dt=(0.1, float("nan"), 0.3))
    with pytest.raises(ValueError):
        Triplet("x", (1, 2, 4), (1, 2, 3), max_courant=(0.5, 0.5, 0.5))


def test_gci_extra_pins_the_pygcs_version_the_guard_uses():
    import tomllib
    from pathlib import Path

    from packaging.requirements import Requirement

    from digitalmodel.solvers.openfoam.convergence_guard import PYGCS_VERSION

    meta = tomllib.loads((Path(__file__).parents[3] / "pyproject.toml").read_text())["project"]
    pins = {r.name.lower(): r for r in map(Requirement, meta["optional-dependencies"]["gci"])}
    assert str(pins["pygcs"].specifier) == f"=={PYGCS_VERSION}"
    assert "pygcs" not in {Requirement(d).name.lower() for d in meta["dependencies"]}


def test_nparc_with_pygcs_agrees_and_governs_with_order_capped_gci():
    from digitalmodel.solvers.openfoam.convergence_guard import pygcs_available

    if not pygcs_available():
        pytest.skip("pyGCS 1.1.1 not installed (extra 'gci')")
    result = guard(NPARC)
    assert result["verdict"] == "PASS"
    assert max(result["relative_difference"].values()) < 1e-6
    assert result["governing_basis"].startswith("pyGCS order-capped")
    # Oberkampf and Roy: |p - 2| / 2 = 0.107 > 0.10, so Fs 3 with p 1.786170:
    # 3 * |0.96854 - 0.97050| / 0.97050 / (2^1.786170 - 1) = 0.24740 %.
    assert result["governing_gci_fine_pct"] == pytest.approx(0.24740, abs=5e-5)
