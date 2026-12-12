"""Validator targets for the L=1000 m reference case (issue 4278 item 52).

The validation script compared the solver with spreadsheet answers
(H=785000 N, V=196200 N, T=809000 N) that the reconciled fixture marks as
superseded: V=196200 N is w times the 100 m rise, while vertical equilibrium
of the 1000 m suspended line gives V_f = V_a + wL = 1100067.363 N.
"""

from pathlib import Path

import pytest
import yaml

from digitalmodel.marine_ops.marine_analysis.validation import validate_catenary

REFERENCE_PATH = (
    Path(__file__).resolve().parents[3]
    / "fixtures/test_vectors/mooring_risers/mooring_catenary_solver.yaml"
)


@pytest.fixture
def reference_outputs():
    with REFERENCE_PATH.open(encoding="utf-8") as stream:
        data = yaml.safe_load(stream)
    (example,) = [e for e in data["worked_examples"] if e["use_as_test"]]
    return example["outputs"]


def test_validator_targets_are_the_reconciled_fixture(reference_outputs, capsys):
    passed = validate_catenary.validate_excel_reference_case()
    out = capsys.readouterr().out

    # Printed targets are the fixture values rounded to whole newtons.
    for key in (
        "horizontal_tension",
        "vertical_tension_fairlead",
        "total_tension_fairlead",
    ):
        assert f"{reference_outputs[key]:>12,.0f}" in out, key
    for superseded in ("785,000", "196,200", "809,000"):
        assert superseded not in out
    # Tensions agree with the independent elastic answer within the
    # validator's 1% band (H differs by 0.007% before item 1 is fixed).
    assert bool(passed) is True


def test_tension_check_admits_interior_low_point(capsys):
    """T(u) = H cosh(u/a) falls to H at an interior low point, then rises.

    The validator's L=900 m, X=750 m, rise 95 m case has its low point
    between the endpoints (signed anchor vertical tension is negative), so a
    check that tension only increases from anchor to fairlead rejects a
    correct catenary.
    """
    from digitalmodel.marine_ops.marine_analysis.catenary import (
        CatenaryInput,
        CatenarySolver,
    )

    results = CatenarySolver().solve(
        CatenaryInput(
            length=900,
            horizontal_span=750,
            vertical_span=95,
            weight_per_length=1800,
            ea_stiffness=70e9,
        )
    )
    tension = results.tension_distribution
    assert 0 < int(tension.argmin()) < len(tension) - 1  # interior low point

    validate_catenary.test_physical_properties()
    (line,) = [
        ln for ln in capsys.readouterr().out.splitlines() if ln.startswith("5. ")
    ]
    assert "PASS" in line


def test_length_check_uses_general_arc_length(capsys):
    """Check 4 must use the arc between the endpoints, not a*sinh(X/a).

    For L=900 m, X=750 m, rise 95 m the low point is interior; a*sinh(X/a)
    = 1432.9 m (low point at the anchor), while
    sqrt(Y^2 + (2a sinh(X/2a))^2) + HL/EA = 900.000 m. With checks 4 and 5
    both correct the physical-property suite passes.
    """
    assert validate_catenary.test_physical_properties() is True
    (line,) = [
        ln for ln in capsys.readouterr().out.splitlines() if ln.startswith("4. ")
    ]
    assert "PASS" in line


def test_tension_check_rejects_reversed_profile(monkeypatch, capsys):
    """Samples read fairlead to anchor stay convex but swap the end loads.

    With the shape still running anchor to fairlead, the first sample must be
    the anchor tension and the last the fairlead tension; reversal puts the
    larger end load at the anchor, so check 5 must fail.
    """
    import dataclasses

    from digitalmodel.marine_ops.marine_analysis.catenary import CatenarySolver

    real_solve = CatenarySolver.solve

    def reversed_solve(self, params):
        results = real_solve(self, params)
        return dataclasses.replace(
            results, tension_distribution=results.tension_distribution[::-1].copy()
        )

    monkeypatch.setattr(validate_catenary.CatenarySolver, "solve", reversed_solve)
    validate_catenary.test_physical_properties()
    (line,) = [
        ln for ln in capsys.readouterr().out.splitlines() if ln.startswith("5. ")
    ]
    assert "FAIL" in line
