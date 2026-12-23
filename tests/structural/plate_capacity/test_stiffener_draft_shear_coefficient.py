"""Edge-shear buckling coefficient in the 2018 stiffener draft scripts.

DNV-RP-C201 gives the shear buckling coefficient of a plate field as
5.34 + 4 (a/b)^2 when the ratio of the shorter to the longer side is a/b <= 1,
and 5.34 (b/a)^2 + 4 in the other orientation. Both branches square the side
ratio. The draft scripts wrote the second branch as 5.34 (ratio) + 4, without
the square, for both the stiffener (x7) and the girder (x5) checks, and tested
the girder branch with ``L_G > L_G``, which is never true.

The scripts run their whole calculation at import, so these tests read the
formula lines with ``ast`` and evaluate them on chosen side lengths.
"""
import ast
from pathlib import Path

import pytest

PKG = (
    Path(__file__).resolve().parents[3]
    / "src" / "digitalmodel" / "structural" / "plate_capacity" / "StiffnerBuckling_Cal"
)
DRAFTS = ["StiffnerBuckling_Cal(Draft1).py", "StiffnerBuckling_Cal(Draft2).py"]


def _tree(name):
    return ast.parse((PKG / name).read_text(encoding="utf-8"))


def _assignment(tree, target):
    for node in ast.walk(tree):
        if (
            isinstance(node, ast.Assign)
            and len(node.targets) == 1
            and isinstance(node.targets[0], ast.Name)
            and node.targets[0].id == target
        ):
            return ast.unparse(node.value)
    raise AssertionError(f"no assignment to {target}")


def _evaluate(expression, **sides):
    return eval(compile(expression, "<formula>", "eval"), {"__builtins__": {}}, dict(sides))


@pytest.mark.parametrize("name", DRAFTS)
@pytest.mark.parametrize("ratio", [1.0, 1.5, 2.0, 3.0])
def test_both_shear_branches_square_the_side_ratio(name, ratio):
    tree = _tree(name)
    # Stiffener: plate spacing s longer than stiffener span L (x7 branch).
    x7 = _evaluate(_assignment(tree, "x7"), s_G=ratio * 600.0, L_G=600.0)
    assert x7 == pytest.approx(5.34 * ratio**2 + 4, rel=1e-12)
    # Girder: stiffener span L longer than girder span LG (x5 branch).
    x5 = _evaluate(_assignment(tree, "x5"), L_G=ratio * 2400.0, LG_G=2400.0)
    assert x5 == pytest.approx(5.34 * ratio**2 + 4, rel=1e-12)
    # The other branches were already squared; they must stay so.
    x6 = _evaluate(_assignment(tree, "x6"), L_G=2400.0, LG_G=ratio * 2400.0)
    x8 = _evaluate(_assignment(tree, "x8"), s_G=600.0, L_G=ratio * 600.0)
    assert x6 == pytest.approx(5.34 + 4 / ratio**2, rel=1e-12)
    assert x8 == pytest.approx(5.34 + 4 / ratio**2, rel=1e-12)


@pytest.mark.parametrize("name", DRAFTS)
def test_branches_meet_for_a_square_field(name):
    tree = _tree(name)
    sides = dict(s_G=800.0, L_G=800.0, LG_G=800.0)
    values = {t: _evaluate(_assignment(tree, t), **sides) for t in ("x5", "x6", "x7", "x8")}
    assert all(v == pytest.approx(9.34, rel=1e-12) for v in values.values())


@pytest.mark.parametrize("name", DRAFTS)
def test_girder_branch_test_compares_the_two_spans(name):
    """The x5/x6 choice must compare L_G with LG_G, not L_G with itself."""
    tree = _tree(name)
    tests = [
        ast.unparse(node.test)
        for node in ast.walk(tree)
        if isinstance(node, ast.If)
        and any(
            isinstance(c, ast.Expr) and "x5" in ast.unparse(c) for c in node.body
        )
    ]
    assert tests == ["L_G > LG_G"]
