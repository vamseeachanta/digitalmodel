"""Edge-shear buckling coefficient in the 2018 stiffener draft scripts.

For a simply supported plate field in pure shear, with side ratio q <= 1
taken as shorter side over longer side, the shear buckling coefficient is
5.34 + 4 q^2, and written with q = longer over shorter (q > 1) it is
4 + 5.34 q^2 (FHWA reference manual, equations 6.5.7.2-2 and -3; the same
two branches as DNV-RP-C201). In the drafts:

* girder field: q = L_G / LG_G, x5 = 5.34 q^2 + 4 when L_G > LG_G,
  otherwise x6 = 5.34 + 4 q^2;
* stiffener field: q = s_G / L_G, x7 = 5.34 q^2 + 4 when L_G < s_G,
  otherwise x8 = 5.34 + 4 q^2.

The drafts had lost the square in x5 and x7, tested the girder branch with
``L_G > L_G`` (never true), and Draft2's shear resistance used x8 whatever
branch was printed. Each draft now selects the coefficient once (kg_G for
the girder, kl_G for the stiffener), prints it, and Draft2 feeds kl_G into
Tcdl_G.

The scripts run their whole calculation at import, so most tests read the
formula and selection statements with ``ast`` and execute only those on
chosen side lengths. One test runs Draft2 in full with patched spans.
"""
import ast
import contextlib
import importlib
import io
import math
import runpy
import sys
from pathlib import Path

import numpy as np
import pytest

PKG = (
    Path(__file__).resolve().parents[3]
    / "src" / "digitalmodel" / "structural" / "plate_capacity" / "StiffnerBuckling_Cal"
)
DRAFTS = ["StiffnerBuckling_Cal(Draft1).py", "StiffnerBuckling_Cal(Draft2).py"]
COEFFS = ("x5", "x6", "x7", "x8")
SELECTED = ("kg_G", "kl_G")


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


def _names(node):
    return {n.id for n in ast.walk(node) if isinstance(n, ast.Name)}


def _selection_block(tree):
    """Top-level statements that assign x5..x8 or select from them."""
    wanted = set(COEFFS + SELECTED)
    keep = []
    for node in tree.body:
        if isinstance(node, ast.Assign):
            if _names(node.targets[0]) & wanted:
                keep.append(node)
        elif isinstance(node, (ast.If, ast.Expr)) and _names(node) & wanted:
            keep.append(node)
    return ast.Module(body=keep, type_ignores=[])


def _run_selection(name, **sides):
    """Run the coefficient and selection statements; return values and stdout."""
    module = _selection_block(_tree(name))
    out = io.StringIO()
    namespace = dict(sides)
    with contextlib.redirect_stdout(out):
        exec(compile(module, name, "exec"), {"__builtins__": {"print": print}}, namespace)
    printed = [float(line) for line in out.getvalue().split()]
    return namespace, printed


def _coefficient(q):
    """Independent reference: q = L_G/LG_G (girder) or s_G/L_G (stiffener)."""
    return 4 + 5.34 * q**2 if q > 1 else 5.34 + 4 * q**2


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
    values = {t: _evaluate(_assignment(tree, t), **sides) for t in COEFFS}
    assert all(v == pytest.approx(9.34, rel=1e-12) for v in values.values())


@pytest.mark.parametrize("name", DRAFTS)
def test_girder_branch_test_compares_the_two_spans(name):
    """The x5/x6 choice must compare L_G with LG_G, not L_G with itself."""
    tree = _tree(name)
    tests = [
        ast.unparse(node.test)
        for node in ast.walk(tree)
        if isinstance(node, ast.If)
        and any("x5" in ast.unparse(c) for c in node.body)
    ]
    assert tests == ["L_G > LG_G"]


# Girder spans (L_G, LG_G) mm and stiffener spans (s_G, L_G) mm on both sides
# of equality and at it. Expected values, q = longer/shorter or shorter/longer:
#   L 4800, LG 2400: q = 2,    x5 = 5.34*4 + 4        = 25.36
#   L 2400, LG 4800: q = 0.5,  x6 = 5.34 + 4*0.25     = 6.34
#   L 2400, LG 2400: q = 1,    x6 = 9.34
#   L 2640, LG 2400: q = 1.1,  x5 = 5.34*1.21 + 4     = 10.4614
#   s 660,  L 600:   q = 1.1,  x7 = 5.34*1.21 + 4     = 10.4614
#   s 600,  L 660:   q = 1/1.1, x8 = 5.34 + 4/1.21    = 8.645785...
#   s 600,  L 600:   q = 1,    x8 = 9.34
#   s 1200, L 600:   q = 2,    x7 = 25.36
GIRDER_CASES = [
    (4800.0, 2400.0, 25.36),
    (2400.0, 4800.0, 6.34),
    (2400.0, 2400.0, 9.34),
    (2640.0, 2400.0, 10.4614),
]
STIFFENER_CASES = [
    (660.0, 600.0, 10.4614),
    (600.0, 660.0, 5.34 + 4 / 1.21),
    (600.0, 600.0, 9.34),
    (1200.0, 600.0, 25.36),
]


@pytest.mark.parametrize("name", DRAFTS)
@pytest.mark.parametrize("L, LG, expected", GIRDER_CASES)
def test_girder_selection_prints_and_keeps_the_right_branch(name, L, LG, expected):
    ns, printed = _run_selection(name, s_G=600.0, L_G=L, LG_G=LG)
    assert expected == pytest.approx(_coefficient(L / LG), rel=1e-12)
    assert ns["kg_G"] == pytest.approx(expected, rel=1e-12)
    assert printed[0] == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("name", DRAFTS)
@pytest.mark.parametrize("s, L, expected", STIFFENER_CASES)
def test_stiffener_selection_prints_and_keeps_the_right_branch(name, s, L, expected):
    ns, printed = _run_selection(name, s_G=s, L_G=L, LG_G=2400.0)
    assert expected == pytest.approx(_coefficient(s / L), rel=1e-12)
    assert ns["kl_G"] == pytest.approx(expected, rel=1e-12)
    assert printed[1] == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("name", DRAFTS)
@pytest.mark.parametrize("dtype", [np.int32, np.int64, np.float32])
def test_selection_with_numpy_scalar_spans(name, dtype):
    """NumPy scalars use true division, so int32 spans give the same branch."""
    ns, printed = _run_selection(name, s_G=dtype(660), L_G=dtype(600), LG_G=dtype(300))
    assert ns["kg_G"] == pytest.approx(25.36, rel=1e-6)  # L/LG = 2
    assert ns["kl_G"] == pytest.approx(10.4614, rel=1e-6)  # s/L = 1.1
    assert printed == pytest.approx([25.36, 10.4614], rel=1e-6)


@pytest.mark.parametrize("name", DRAFTS)
def test_selection_with_nan_span_gives_nan_not_a_number(name):
    """A NaN span fails both comparisons; the coefficient must stay NaN."""
    ns, printed = _run_selection(name, s_G=600.0, L_G=math.nan, LG_G=2400.0)
    assert math.isnan(ns["kg_G"]) and math.isnan(ns["kl_G"])
    assert all(math.isnan(v) for v in printed)


def test_draft2_shear_resistance_uses_the_selected_coefficient():
    tree = _tree(DRAFTS[1])
    assert _names(ast.parse(_assignment(tree, "Tcdl_G"), mode="eval")) & set(
        COEFFS + SELECTED
    ) == {"kl_G"}


@pytest.fixture
def draft2_run(monkeypatch):
    """Run Draft2 in full with patched spans; return its namespace and stdout."""

    def run(s, L, LG):
        monkeypatch.syspath_prepend(str(PKG))
        for mod in [m for m in sys.modules if m.split(".")[0] == "DataProvision"]:
            monkeypatch.delitem(sys.modules, mod)
        params = importlib.import_module("DataProvision.parameters_stiffnerbuckling")
        monkeypatch.setattr(params, "s_G", s)
        monkeypatch.setattr(params, "L_G", L)
        monkeypatch.setattr(params, "LG_G", LG)
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            ns = runpy.run_path(str(PKG / DRAFTS[1]), run_name="draft2")
        return ns, out.getvalue().split()

    return run


# Full runs, other inputs at their defaults (E_G*Ksi_G = 30450*6.9 MPa, t_G 12 mm).
# (660, 600, 2400) is the reviewer's case: x7 = 10.4614 printed, x8 = 10.18 used.
@pytest.mark.parametrize(
    "s, L, LG, kl, kg",
    [
        (660.0, 600.0, 2400.0, 10.4614, 5.34 + 4 * 0.25**2),  # 5.59
        (700.0, 2230.0, 3500.0, 5.34 + 4 * (700 / 2230) ** 2, 5.34 + 4 * (2230 / 3500) ** 2),
        (700.0, 2400.0, 1200.0, 5.34 + 4 * (700 / 2400) ** 2, 25.36),
    ],
)
def test_draft2_full_run_consumes_the_printed_coefficient(draft2_run, s, L, LG, kl, kg):
    ns, _ = draft2_run(s, L, LG)
    assert ns["kg_G"] == pytest.approx(kg, rel=1e-12)
    assert ns["kl_G"] == pytest.approx(kl, rel=1e-12)
    used = ns["Tcdl_G"] / (904 * ns["E_G"] * ns["Ksi_G"] * (ns["t_G"] / ns["s_G"]) ** 2)
    assert used == pytest.approx(kl, rel=1e-12)
