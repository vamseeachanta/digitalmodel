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


# Zero fine-grid value (#5967): the relative error ea = |(f1 - f2)/f1| divides by
# f1 and is undefined for f1 = 0, so GCI_fine = 1.25 ea / (r21^p - 1) of Celik et al.
# (2008), Eqs. 5 and 7, is too, and no target can be met.
ZERO_FINE = Triplet("zero fine", (1.0, 2.0, 4.0), (0.0, 0.01, 0.04))  # p = log2(3) = 1.585


@pytest.mark.parametrize("formal_order", [2.0, 1.0])  # 1.0 takes the order-capped path
def test_zero_fine_value_is_not_established_without_pygcs(formal_order):
    t = dataclasses.replace(ZERO_FINE, formal_order=formal_order)
    result = guard(t, target_gci_pct=1.0, use_pygcs=False)
    assert result["verdict"] == "NOT_ESTABLISHED"
    assert any("fine-grid GCI is not finite" in f for f in result["findings"])


def test_zero_fine_value_is_not_established_with_pygcs(monkeypatch):
    import digitalmodel.solvers.openfoam.convergence_guard as cg

    def divide_by_zero(*args, **kwargs):  # what pyGCS 1.1.1 does for f1 = 0
        raise ZeroDivisionError("float division by zero")

    monkeypatch.setattr(cg, "pygcs_gci", divide_by_zero)
    assert guard(ZERO_FINE, target_gci_pct=1.0, use_pygcs=True)["verdict"] == "NOT_ESTABLISHED"


def test_zero_fine_value_with_numpy_int32_inputs_is_not_established():
    np = pytest.importorskip("numpy")
    t = Triplet("int32", (1.0, 2.0, 4.0), tuple(np.int32(v) for v in (0, 1, 4)))
    assert guard(t, target_gci_pct=1.0, use_pygcs=False)["verdict"] == "NOT_ESTABLISHED"


def test_zero_fine_value_keeps_an_earlier_fail():
    t = dataclasses.replace(ZERO_FINE, max_courant=(0.9, 1.1, 0.8), courant_limit=1.0)
    assert guard(t, target_gci_pct=1.0, use_pygcs=False)["verdict"] == "FAIL"


def test_nan_fine_value_is_never_a_pass():
    t = Triplet("nan", (1.0, 2.0, 4.0), (float("nan"), 0.01, 0.04))
    assert guard(t, target_gci_pct=1.0, use_pygcs=False)["verdict"] != "PASS"


# After-merge read of #6084. NASA NPARC: p = log2(0.00676 / 0.00196) = 1.786169592,
# ea = 0.00196 / 0.97050. Without Fs: 100 ea / (2^p - 1) = 0.0824661 %; with
# Fs 1.25 (Celik et al. 2008, Eq. 7): 0.103083 %, NASA's published value.
def test_celik_fine_gci_carries_the_1_25_safety_factor():
    import math

    p = math.log2(0.00676 / 0.00196)
    ea = 0.00196 / 0.97050
    assert p == pytest.approx(1.786169592, abs=1e-9)
    assert 100 * ea / (2**p - 1) == pytest.approx(0.0824661, abs=5e-8)
    assert repository_gci(NPARC)["gci_fine_pct"] == pytest.approx(125 * ea / (2**p - 1), rel=1e-12)
    assert repository_gci(NPARC)["gci_fine_pct"] == pytest.approx(0.103083, abs=5e-7)


def test_comments_state_the_celik_gci_with_its_safety_factor():
    import re
    from pathlib import Path

    import digitalmodel.solvers.openfoam.convergence_guard as cg

    # The comments once gave the GCI without Fs 1.25, 20 % below the Celik GCI.
    unscaled = re.compile(r"\|\(f1 - f2\)/f1\|\s*/\s*\(r21\^p - 1\)")
    for path in (Path(cg.__file__), Path(__file__)):
        assert not unscaled.search(path.read_text(encoding="utf-8")), path.name
    assert "1.25 ea / (r21^p - 1)" in Path(cg.__file__).read_text(encoding="utf-8")


def test_finite_gci_then_nonfinite_governing_gci_is_not_established(monkeypatch):
    # The case the zero fixtures do not reach: the repository GCI is finite, the
    # order-capped pyGCS GCI is not. The second finite check must stop a PASS.
    import digitalmodel.solvers.openfoam.convergence_guard as cg

    def fake_pygcs(t, *, oberkampf=False):
        out = dict(repository_gci(t))
        if oberkampf:
            out["gci_fine_pct"] = float("nan")
        return out

    monkeypatch.setattr(cg, "pygcs_gci", fake_pygcs)
    result = guard(NPARC, target_gci_pct=1.0, use_pygcs=True)
    assert result["verdict"] == "NOT_ESTABLISHED"
    assert any("governing fine-grid GCI is not finite" in f for f in result["findings"])


@pytest.mark.parametrize("f, h", [
    ((float("nan"),) * 3, (1.0, 2.0, 4.0)),  # a fully missing column of values
    ((0.97050, float("nan"), 0.96178), (1.0, 2.0, 4.0)),  # missing medium value
    ((0.97050, 0.96854, 0.96178), (1.0, float("nan"), 4.0)),  # missing grid size
])
def test_missing_values_are_not_established(f, h):
    assert guard(Triplet("missing", h, f), target_gci_pct=1.0, use_pygcs=False)["verdict"] == \
        "NOT_ESTABLISHED"


def test_numpy_int64_inputs_take_the_order_capped_path():
    # f = 100, 101, 104 on h = 1, 2, 4: p = log2(3 / 1) = 1.584962501 > formal 1, so the
    # cap applies: 100 * 1.25 * |101 - 100| / 100 / (2^1 - 1) = 1.25 % > 1 %.
    np = pytest.importorskip("numpy")
    t = Triplet("int64", tuple(np.int64(v) for v in (1, 2, 4)),
                tuple(np.int64(v) for v in (100, 101, 104)), formal_order=np.int64(1))
    result = guard(t, target_gci_pct=1.0, use_pygcs=False)
    assert result["ours"]["p"] == pytest.approx(1.584962501, abs=1e-9)
    assert result["governing_gci_fine_pct"] == pytest.approx(1.25)
    assert result["verdict"] == "FAIL"


def test_dt_ratio_uses_shared_relative_error_with_mesh_ratio_reference():
    """#8982: |r_dt - r_h| / |r_h| through analysis_criteria, exact on the decimals."""
    from fractions import Fraction

    from digitalmodel.solvers.openfoam.convergence_guard import (
        DT_RATIO_CRITERION, DT_RATIO_TOL, dt_ratio_check,
    )

    assert Fraction(DT_RATIO_CRITERION.limit.value) == Fraction(str(DT_RATIO_TOL))
    # r_h = 2, 2; r_dt = 2, 1.5: worst pair |1.5 - 2| / 2 = 1/4 exactly.
    check = dt_ratio_check((1.0, 2.0, 4.0), (0.01, 0.02, 0.03))
    assert check.status == "FAIL"
    assert check.metric == Fraction(1, 4)
    record = check.to_record()
    assert record["criterion"]["operator"] == "relative_error"
    assert record["criterion"]["comparator"] == "<="
    assert record["value"] == {"value": "1.5", "unit": "1"}
    assert record["reference"] == {"value": "2.0", "unit": "1"}


def test_dt_ratio_limit_is_inclusive_and_reference_is_the_mesh_ratio():
    """At exactly 2 % the pair passes; above the mesh ratio the old max() denominator hid a FAIL."""
    from fractions import Fraction

    from digitalmodel.solvers.openfoam.convergence_guard import dt_ratio_check

    # r_dt = 2.04 against r_h = 2: |2.04 - 2| / 2 = 0.02 exactly, inclusive pass.
    edge = dt_ratio_check((1.0, 2.0, 4.0), (1.0, 2.04, 4.1616))
    assert edge.metric == Fraction(1, 50) and edge.status == "PASS"
    # r_dt = 2.0404 against r_h = 2: 0.0404 / 2 = 0.0202 > 0.02, FAIL. The pre-#8982
    # metric 0.0404 / 2.0404 = 0.0198 passed this pair.
    above = dt_ratio_check((1.0, 2.0, 4.0), (1.0, 2.0404, 4.0))
    assert above.metric == Fraction("0.0202") and above.status == "FAIL"
    assert 0.0404 / 2.0404 < 0.02
    t = dataclasses.replace(NPARC, dt=(1.0, 2.0404, 4.0))
    result = guard(t, use_pygcs=False)
    assert result["verdict"] == "FAIL"
    assert result["dt_ratio_mismatch"] == pytest.approx(0.0202)
    assert result["dt_ratio_criterion"]["status"] == "FAIL"


def test_matched_time_step_ratio_passes_with_a_record():
    t = dataclasses.replace(NPARC, dt=(0.005, 0.01, 0.02))
    result = guard(t, use_pygcs=False)
    assert result["dt_ratio_mismatch"] == 0.0
    assert result["dt_ratio_criterion"]["status"] == "PASS"
    assert result["verdict"] == "PASS"


def test_dt_ratio_criterion_states_its_limit_is_not_from_a_standard():
    """The 2 % limit is a repository choice (#5769); the record must say so (#8982)."""
    from digitalmodel.solvers.openfoam.convergence_guard import DT_RATIO_CRITERION

    record = DT_RATIO_CRITERION.to_record()
    assert record["limit"] == {"value": "0.02", "unit": "1"}
    assert record["reference_floor"] is None
    assert "#5769" in record["source"] and "not from a standard" in record["source"]
