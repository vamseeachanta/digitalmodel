"""Pass or fail verdicts use ``common.limits.within_limit``, not a plain comparison.

A demand equal to its capacity can give a utilisation of 1.0000000000000002, which a
plain ``<=`` fails. Every module that already imports ``digitalmodel.common.limits`` is
read. A comparison counts as a verdict when its result is named as one (``passes=``,
``"status":``, ``is_safe =``), when it picks a word such as PASS or FAIL, or when a
function named as a verdict returns it. Other comparisons are not looked at.
"""

from __future__ import annotations

import ast
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = ROOT / "src" / "digitalmodel"
IMPORT = "from digitalmodel.common.limits import"

NAME = re.compile(
    r"(^|_)(pass|passes|passed|passing|ok|safe|adequate|acceptable|status|verdict|compliant|meets"
    r"|stable|feasible|operable|protected|satisfied|sufficient|exceeds|exceeded|failed|fails)(_|$)"
)
WORD = re.compile(
    r"^\W*(not[ _-]?ok|ok|pass|passed|fail|failed|no[-_ ]?go|go|accept|reject|renew|exceeds|exceeded"
    r"|violation|adequate|inadequate|unacceptable|acceptable|safe|unsafe)\b", re.IGNORECASE,
)
ORDER = (ast.Lt, ast.LtE, ast.Gt, ast.GtE)

# Plain on purpose: (file, comparison) and the reason.
ALLOWED = {
    ("geotechnical/scour.py", "current >= critical"): "sediment motion threshold, not a pass or fail",
    ("hull_wastage_screen/screen.py", "age > 10"): "rule wording: over 10 years of age",
    ("infrastructure/base_solvers/structural/utils/post_processing.py", "sf < 0.5"):
        "severity word of an element that already failed",
    ("code_checks/plan_appraisal.py", "exact <= 1"):
        "exact Fraction ratio of exact pressures (#5963); propagation uses within_limit",
    ("naval_architecture/hull_girder_screening.py", "abs(frac_sf) <= closure_tolerance"):
        "numerical closure of the load curve",
    ("naval_architecture/hull_girder_screening.py", "abs(frac_bm) <= closure_tolerance"):
        "numerical closure of the load curve",
    ("riser_configuration_screen/workflow.py", "float(configuration['buoyancy_factor']) <= 1.0"):
        "supplied input; net buoyancy needs a factor above 1",
    ("riser_configuration_screen/workflow.py",
     "float(configuration['hog_fraction']) <= float(configuration['sag_fraction'])"):
        "supplied inputs; the order along the riser is strict",
    ("structural/fatigue/analysis.py", "total_damage < 0.1"): "band of the summary text",
    ("tug/stability_girting.py", "towline_force_t < crit"):
        "strict: no equilibrium heel is left at the critical towline force",
    ("power/datacenter/abs_emergency_bilge.py", "big_enough >= BILGE_PUMP_MIN_COUNT"):
        "count of pumps, an integer",
    ("power/datacenter/abs_notation_survey.py", "persons <= BARGE_MAX_PERSONS"):
        "whole number of persons, checked by _whole",
    ("power/datacenter/abs_notation_survey.py", "capacity >= LIFERAFT_CAPACITY_SHARE * persons"):
        "whole numbers of persons and a share of 1.00, exact",
}


def _names(target: ast.expr) -> list[str]:
    if isinstance(target, ast.Tuple):
        return [name for item in target.elts for name in _names(item)]
    if isinstance(target, ast.Name):
        return [target.id]
    if isinstance(target, ast.Attribute):
        return [target.attr]
    if isinstance(target, ast.Subscript) and isinstance(target.slice, ast.Constant):
        return [str(target.slice.value)]
    return []


def _is_verdict_name(names) -> bool:
    return any(isinstance(name, str) and NAME.search(
        re.sub(r"(?<=[a-z])(?=[A-Z])", "_", name).lower()) for name in names)


def _sets_verdict(step: ast.AST) -> bool:
    """``x.ok = True`` or ``status = "PASS"`` in the body of an ``if``."""
    if not isinstance(step, (ast.Return, ast.Assign)):
        return False
    return _says_verdict(step.value) or (
        isinstance(step, ast.Assign) and isinstance(step.value, ast.Constant)
        and isinstance(step.value.value, bool)
        and _is_verdict_name(name for target in step.targets for name in _names(target)))


def _says_verdict(node: ast.AST) -> bool:
    return isinstance(node, ast.Constant) and isinstance(node.value, str) and bool(
        WORD.match(node.value))


def _against_zero_or_count(node: ast.Compare) -> bool:
    """A sign check, or a number of items; neither carries a rounded limit."""
    sides = [node.left, *node.comparators]
    return any(
        isinstance(side, ast.Constant) and side.value == 0
        or isinstance(side, ast.Call) and isinstance(side.func, ast.Name) and side.func.id == "len"
        for side in sides
    )


def _deciding(node: ast.AST):
    """Comparisons whose own truth value reaches the result of ``node``."""
    if isinstance(node, ast.Compare):
        if any(isinstance(op, ORDER) for op in node.ops) and not _against_zero_or_count(node):
            yield node
    elif isinstance(node, ast.BoolOp):
        for value in node.values:
            yield from _deciding(value)
    elif isinstance(node, ast.UnaryOp):
        yield from _deciding(node.operand)
    elif isinstance(node, ast.IfExp):
        for value in (node.test, node.body, node.orelse):
            yield from _deciding(value)
    elif isinstance(node, (ast.GeneratorExp, ast.ListComp)):
        yield from _deciding(node.elt)
    elif isinstance(node, ast.DictComp):
        yield from _deciding(node.value)
    elif isinstance(node, ast.Call) and isinstance(node.func, ast.Name) and node.func.id in {
            "bool", "all", "any"}:
        for value in node.args:
            yield from _deciding(value)


def plain_verdicts(source: str) -> list[tuple[int, str]]:
    """Line and text of each verdict decided by a plain comparison."""
    found: dict[tuple[int, int], tuple[int, str]] = {}

    def add(node: ast.AST) -> None:
        for item in _deciding(node):
            found[item.lineno, item.col_offset] = (item.lineno, ast.unparse(item))

    for node in ast.walk(ast.parse(source)):
        if isinstance(node, (ast.Assign, ast.AnnAssign)) and node.value is not None:
            targets = node.targets if isinstance(node, ast.Assign) else [node.target]
            if _is_verdict_name(name for target in targets for name in _names(target)):
                add(node.value)
        elif isinstance(node, ast.keyword) and node.arg and _is_verdict_name([node.arg]):
            add(node.value)
        elif isinstance(node, ast.Dict):
            for key, value in zip(node.keys, node.values):
                if isinstance(key, ast.Constant) and _is_verdict_name([key.value]):
                    add(value)
        elif isinstance(node, ast.IfExp) and (_says_verdict(node.body) or _says_verdict(node.orelse)):
            add(node.test)
        elif isinstance(node, ast.If) and any(
                _sets_verdict(step) for step in node.body):
            add(node.test)
        elif isinstance(node, ast.FunctionDef) and _is_verdict_name([node.name]):
            for step in ast.walk(node):
                if isinstance(step, ast.Return) and step.value is not None:
                    add(step.value)
    return sorted(found.values())


def test_converted_modules_hold_no_plain_comparison_verdict():
    found, lines = set(), []
    for path in sorted(PACKAGE.rglob("*.py")):
        source = path.read_text(encoding="utf-8")
        if IMPORT not in source:
            continue
        name = path.relative_to(PACKAGE).as_posix()
        for line, text in plain_verdicts(source):
            found.add((name, text))
            if (name, text) not in ALLOWED:
                lines.append(f"src/digitalmodel/{name}:{line}: {text}")
    assert not lines, (
        "Use within_limit(value, limit), or within_limit(required, provided) for a minimum; "
        "a comparison that must stay plain needs an ALLOWED entry with its reason:\n"
        + "\n".join(lines))
    assert found >= ALLOWED.keys(), f"ALLOWED entries without a match: {ALLOWED.keys() - found}"


def test_detector_finds_each_verdict_form():
    for source in (
        "passes = util <= 1.0",
        "r = Result(is_safe=util <= 1.0 and not missing)",
        "r = {'pass': bool(sf >= required)}",
        "status = 'PASS' if min(sf) >= 1.5 else 'FAIL'",
        "label = 'ok' if util < limit else 'too high'",
        "checks_ok = all(u <= 1.0 for u in utils)",
        "def passed(self):\n    return self.demand <= self.capacity",
        "if load <= limit:\n    self.burstCheckPass = True\nelse:\n    self.burstCheckPass = False",
        "def grade(u):\n    if u > 1.0:\n        return 'FAIL'\n    return 'other'",
    ):
        assert len(plain_verdicts(source)) == 1, source


def test_detector_ignores_ordinary_comparisons():
    for source in (
        "passes = within_limit(util, 1.0)",
        "ok = n > 0 and len(rows) >= 3",
        "if thickness < 0.02:\n    factor = 1.1",
        "governing = a if a > b else b",
        "while error > tolerance:\n    step()",
        "if not 0 < ratio < 0.5:\n    raise ValueError('ratio')",
        "passes = check([x for x in values if x > 2.0])",
        "bypass_open = flow > 3.0",
        "worst = max(u for u in utils if u <= cap)",
    ):
        assert plain_verdicts(source) == [], source
