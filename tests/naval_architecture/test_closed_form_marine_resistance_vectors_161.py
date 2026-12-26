"""Run the ship-resistance engines against closed-form marine vectors (#161).

The vectors in ``tests/fixtures/test_vectors/marine/closed_form_resistance.yaml`` are the
ITTC-1957 correlation line, Reynolds and Froude numbers, Froude scaling, the 1978 ITTC
simplified resistance transfer, the Holtrop-Mennen friction term and the Prohaska form-factor
regression, evaluated at chosen inputs with Python ``math`` outside digitalmodel. Each
assertion compares an engine with an outside formula (comparator class: closed-form).

The ITTC-1957 line is written out in four places in the package: ``resistance.ittc_1957_cf``,
``ship_resistance.ittc57_friction_coefficient``, ``jbc_reference.ittc57_cf`` and inline in
``hull_turbulence.wall_normal_first_cell_height``. ``friction_scaling.ittc57_cf`` is a validating
wrapper over the first. Each is checked against the same vectors (the y+ height through
``y_plus nu / (U sqrt(C_F/2))``), and ``test_every_written_out_ittc57_line_is_covered`` counts each
0.075 literal in ``src/`` by file and enclosing function, whatever the denominator looks like. It
fails on a literal that is on neither list below, and on an ITTC-57 copy that no vector test calls.
A coefficient computed rather than written (``3 / 40``, read from a file) is outside its reach.
"""

from __future__ import annotations

import ast
import copy
import functools
import inspect
import math
import re
from collections import Counter
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.naval_architecture import friction_scaling as fs
from digitalmodel.naval_architecture import resistance
from digitalmodel.naval_architecture.holtrop_mennen import frictional_resistance
from digitalmodel.naval_architecture.holtrop_coefficients import NU_SW, RHO_SW
from digitalmodel.solvers.openfoam import hull_turbulence, jbc_reference
from digitalmodel.solvers.openfoam.validation import ship_resistance

FIXTURE = (Path(__file__).resolve().parents[1]
           / "fixtures/test_vectors/marine/closed_form_resistance.yaml")
DATA = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
VECTORS = {v["id"]: v for v in DATA["worked_examples"]}

SRC = Path(__file__).resolve().parents[2] / "src/digitalmodel"

ITTC57_IMPLEMENTATIONS = {
    "resistance.ittc_1957_cf": resistance.ittc_1957_cf,
    "friction_scaling.ittc57_cf": fs.ittc57_cf,
    "ship_resistance.ittc57_friction_coefficient": ship_resistance.ittc57_friction_coefficient,
    "jbc_reference.ittc57_cf": jbc_reference.ittc57_cf,
}

# Each place in src/ that writes the 0.075 / (log10 Re - 2)^2 line out, keyed by (POSIX path under
# src/digitalmodel, enclosing function), with how many times it appears there. Each enclosing
# function must be one the vector tests below call.
ITTC57_WRITTEN_OUT = Counter({
    ("naval_architecture/resistance.py", "ittc_1957_cf"): 1,
    ("solvers/openfoam/validation/ship_resistance.py", "ittc57_friction_coefficient"): 1,
    ("solvers/openfoam/jbc_reference.py", "ittc57_cf"): 1,
    ("solvers/openfoam/hull_turbulence.py", "wall_normal_first_cell_height"): 1,
})

# The other 0.075 literals in src/, none of them a friction line (checked by hand, 23 Dec 2026).
UNRELATED_0075 = Counter({
    # F103 2019 mean current density, A/m^2 (non-buried, fluid above 50 to 80 C)
    ("cathodic_protection/f103_tables.py", "<module>"): 1,
    ("cathodic_protection/fuel_system_cp.py", "design_ground_bed"): 1,  # anode diameter, m
    ("cathodic_protection/iccp_design.py", "anode_bed_design"): 1,  # anode diameter, m
    # standard deviation of relative depth; the fixture's depth is d/t = 0.80
    ("lookup/f101.py", "review_cases"): 1,
    # UFC 4-159-03 Table 4-5 wind yaw moment variable a1 for a liner (25 Dec 2026)
    ("tug/ufc_beam_coefficients.py", "<module>"): 1,
    # standard air density, lb/ft^3 (STANDARD_AIR_DENSITY_LB_FT3, #8072, 25 Dec 2026)
    ("thermal/rack_thermal_budget.py", "<module>"): 1,
    # long-fiber reinforced plastic minimum wall, inches (Protolabs WALL_RANGE_IN, #8120)
    ("specialized/manufacturing/dfm_check.py", "<module>"): 1,
})


def _is_0075_literal(node: ast.AST) -> bool:
    """A numeric literal equal to 0.075 (``0.075``, ``75e-3``), whatever expression it sits in."""
    return (isinstance(node, ast.Constant) and type(node.value) in (int, float)
            and node.value == 0.075)


def _ittc57_occurrences(source: str, rel_path: str) -> Counter:
    """Count the 0.075 literals in one module by (rel_path, enclosing function qualname).

    Every literal counts, not only ``0.075 / <square>``: a square split over lines
    (``d = log10(Re) - 2``; ``0.075 / (d * d)``), a stored square, ``0.075 / d / d``,
    ``0.075 * d ** -2``, ``np.float64(0.075) / ...`` and ``A = 0.075`` all hold the literal.
    The literals that are not the ITTC-57 line are listed in ``UNRELATED_0075``.
    """
    found: Counter = Counter()

    def visit(node: ast.AST, scope: tuple) -> None:
        for child in ast.iter_child_nodes(node):
            inner = scope
            if isinstance(child, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
                inner = scope + (child.name,)
            if _is_0075_literal(child):
                found[(rel_path, ".".join(scope) or "<module>")] += 1
            visit(child, inner)

    visit(ast.parse(source), ())
    return found


@functools.lru_cache(maxsize=None)
def _disk_ittc57_occurrences() -> dict:
    """{POSIX path under src/digitalmodel: Counter} for every module on disk, parsed once."""
    return {path.relative_to(SRC).as_posix(): _ittc57_occurrences(path.read_text(encoding="utf-8"),
                                                                    path.relative_to(SRC).as_posix())
            for path in sorted(SRC.rglob("*.py"))}


def _src_ittc57_occurrences(overrides: dict | None = None) -> Counter:
    """All occurrences in src/digitalmodel; ``overrides`` maps a POSIX path to replacement text."""
    per_file = dict(_disk_ittc57_occurrences())
    for rel, text in (overrides or {}).items():  # replaces a module, or adds one not on disk
        per_file[rel] = _ittc57_occurrences(text, rel)
    return sum(per_file.values(), Counter())


def _exercised_functions() -> set:
    """(POSIX path, qualname) of every ITTC-57 entry point the vector tests call."""
    out = set()
    for fn in [*ITTC57_IMPLEMENTATIONS.values(), hull_turbulence.wall_normal_first_cell_height]:
        rel = Path(inspect.getsourcefile(fn)).resolve().relative_to(SRC.resolve()).as_posix()
        out.add((rel, fn.__qualname__))
    return out


def _ittc57_coverage_problems(found: Counter) -> list:
    problems = []
    expected = ITTC57_WRITTEN_OUT + UNRELATED_0075
    if found != expected:
        problems.append(f"0.075 literals {dict(found - expected)} added and {dict(expected - found)} "
                        "missing against the two lists")
    unexercised = sorted(set(found - UNRELATED_0075) - _exercised_functions())
    if unexercised:
        problems.append(f"written out in {unexercised}, which no vector test calls")
    return problems


def _close(actual: float, vector: dict, key: str) -> None:
    expected = vector["outputs"][key]
    assert vector["tolerance_kind"] == "relative"
    ok = math.isclose(actual, expected, rel_tol=vector["tolerance"], abs_tol=0.0)
    assert ok, f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}"


def test_fixture_holds_ten_traceable_records():
    assert DATA["source_type"] == "literature"
    assert DATA["category"] == "marine"
    assert len(DATA["worked_examples"]) == 10
    assert len(VECTORS) == 10
    for v in VECTORS.values():
        assert v["use_as_test"] is True
        for field in ("source", "source_version", "source_section", "formula", "inputs",
                      "input_units", "outputs", "output_units", "tolerance", "tolerance_basis"):
            assert v.get(field), f"{v['id']} lacks {field}"
        assert set(v["outputs"]) == set(v["output_units"]), v["id"]
        assert set(v["inputs"]) == set(v["input_units"]), v["id"]


@pytest.mark.parametrize("name", sorted(ITTC57_IMPLEMENTATIONS))
@pytest.mark.parametrize("vector_id", ["ittc57_cf_decade_1", "ittc57_cf_model_1", "ittc57_cf_ship_1"])
def test_ittc57_line_every_implementation(vector_id, name):
    v = VECTORS[vector_id]
    _close(ITTC57_IMPLEMENTATIONS[name](v["inputs"]["Re"]), v, "Cf")


def test_every_written_out_ittc57_line_is_covered():
    assert _ittc57_coverage_problems(_src_ittc57_occurrences()) == []
    assert set(ITTC57_WRITTEN_OUT) <= _exercised_functions()
    assert not set(UNRELATED_0075) & set(ITTC57_WRITTEN_OUT)


_EXTRA_CF = """

def extra_cf(reynolds):
    return 0.075 / (math.log10(reynolds) - 2.0) ** 2
"""

_CF0_MODULE = """import math


def new_cf(reynolds):
    cf0 = 0.075 / (math.log10(reynolds) - 2.0) ** 2
    return cf0
"""

_SAME_FUNCTION_TWICE = """

def ittc57_cf(reynolds):
    a = 0.075 / (math.log10(reynolds) - 2.0) ** 2
    return 0.075 / (math.log10(reynolds) - 2.0) ** 2
"""


# Shapes the earlier detector (0.075 / <power or log10 call>) missed (the second reader, round 3).
_SPLIT_SQUARE = """import math
def extra_cf(reynolds):
    d = math.log10(reynolds) - 2.0
    return 0.075 / (d * d)
"""

_STORED_SQUARE = """import math
def extra_cf(reynolds):
    squared = (math.log10(reynolds) - 2.0) ** 2
    return 0.075 / squared
"""

_CHAINED_DIVISION = """import math
def extra_cf(reynolds):
    d = math.log10(reynolds) - 2.0
    return 0.075 / d / d
"""

_NAMED_CONSTANT = """import math
A = 0.075
def extra_cf(reynolds):
    return A * (math.log10(reynolds) - 2.0) ** -2
"""

_NUMPY_CONSTANT = """import numpy as np
def extra_cf(reynolds):
    d = np.log10(reynolds) - 2.0
    return np.float64(75e-3) / (d * d)
"""


def _mutated(rel: str, extra: str) -> dict:
    return {rel: (SRC / rel).read_text(encoding="utf-8") + extra}


@pytest.mark.parametrize("overrides", [
    # A fifth copy in a module already on the list (the earlier filename set missed it).
    _mutated("solvers/openfoam/jbc_reference.py", _EXTRA_CF),
    # A new module that assigns to cf0 and returns cf0 (the earlier regex missed it).
    {"naval_architecture/new_cf_module.py": _CF0_MODULE},
    # A second copy inside a listed function (the count changes).
    {"naval_architecture/resistance.py": "import math\n" + _SAME_FUNCTION_TWICE.replace(
        "ittc57_cf", "ittc_1957_cf")},
    *({"naval_architecture/new_cf_module.py": src} for src in (
        _SPLIT_SQUARE, _STORED_SQUARE, _CHAINED_DIVISION, _NAMED_CONSTANT, _NUMPY_CONSTANT)),
    # A further 0.075 literal inside a function already on the unrelated list.
    {"cathodic_protection/iccp_design.py": (SRC / "cathodic_protection/iccp_design.py").read_text(
        encoding="utf-8").replace("anode_diameter_m: float = 0.075,",
                                  "anode_diameter_m: float = 0.075,\n    friction_cf: float = 0.075 / (2.0 * 2.0),", 1)},
], ids=["extra_cf_in_jbc_reference", "cf0_in_new_module", "two_copies_in_one_function",
        "split_square", "stored_square", "chained_division", "named_constant", "numpy_75e_3",
        "second_literal_in_unrelated_function"])
def test_ittc57_coverage_check_catches_mutations(overrides):
    assert _ittc57_coverage_problems(_src_ittc57_occurrences(overrides))


def test_ittc57_occurrence_keys_are_posix_paths():
    keys = _src_ittc57_occurrences()
    assert all("\\" not in rel for rel, _ in keys)


@pytest.mark.parametrize("y_plus", [1.0, 50.0])
@pytest.mark.parametrize("vector_id", ["ittc57_cf_decade_1", "ittc57_cf_model_1", "ittc57_cf_ship_1"])
def test_ittc57_line_in_first_cell_height(vector_id, y_plus):
    # U = 1 m/s and nu = 1 m2/s make Re = L exactly, so the vector's Re reaches the inline line
    # unrounded. Outside formula: y = y+ nu / (U sqrt(C_F/2)) with the vector's C_F.
    v = VECTORS[vector_id]
    height = hull_turbulence.wall_normal_first_cell_height(1.0, v["inputs"]["Re"], 1.0, y_plus)
    expected = y_plus * 1.0 / (1.0 * math.sqrt(v["outputs"]["Cf"] / 2.0))
    assert math.isclose(height, expected, rel_tol=v["tolerance"], abs_tol=0.0), (
        f"{vector_id} y+ {y_plus}: engine {height!r}, formula {expected!r}")


def test_first_cell_height_reviewer_case():
    # Re = 1e6 at U 1 m/s, L 1 m, nu 1e-6 m2/s: C_F = 0.075/16, u_tau = sqrt(0.075/32) m/s,
    # y = 50e-6 / sqrt(0.075/32) = 0.0010327955589886444 m. A 0.076 numerator gives 0.0010259784 m.
    height = hull_turbulence.wall_normal_first_cell_height(1.0, 1.0, 1e-6, 50.0)
    assert math.isclose(height, 50e-6 / math.sqrt(0.075 / 32.0), rel_tol=1e-12, abs_tol=0.0)
    assert math.isclose(height, 0.0010327955589886444, rel_tol=1e-12, abs_tol=0.0)


@pytest.mark.parametrize("name", sorted(ITTC57_IMPLEMENTATIONS))
@pytest.mark.parametrize("re", [np.int64(1_000_000), np.int32(1_000_000), np.float64(1.0e6)])
def test_ittc57_line_accepts_numpy_scalars(name, re):
    assert ITTC57_IMPLEMENTATIONS[name](re) == 0.075 / 16


_ITTC57_ALL = {**ITTC57_IMPLEMENTATIONS,
               "hull_turbulence": lambda re: hull_turbulence.wall_normal_first_cell_height(
                   1.0, re, 1.0, 50.0)}


@pytest.mark.parametrize("name", sorted(_ITTC57_ALL))
@pytest.mark.parametrize("re", [float("nan"), float("inf"), np.float64("nan"), np.float64("inf"),
                                100.0, 50.0, 1.0, np.int32(100), np.int64(50),
                                math.nextafter(100.0, math.inf)])
def test_ittc57_line_refuses_non_finite_and_low_reynolds(name, re):
    # The line is singular at Re = 100 and turns upward below it (Re 50 gives 0.83), and NaN or
    # inf would pass through as NaN or 0. Just above 100, at 100.00000000000001, log10 rounds to
    # exactly 2, so the guard on Re alone lets a ZeroDivisionError through. Every copy refuses
    # these inputs with ValueError.
    with pytest.raises(ValueError):
        _ITTC57_ALL[name](re)


@pytest.mark.parametrize("bad", [float("nan"), float("inf")])
@pytest.mark.parametrize("arg", ["velocity", "lpp", "nu", "y_plus"])
def test_first_cell_height_refuses_non_finite_inputs(arg, bad):
    kwargs = {"velocity": 1.0, "lpp": 1.0, "nu": 1e-6, "y_plus": 50.0, arg: bad}
    with pytest.raises(ValueError):
        hull_turbulence.wall_normal_first_cell_height(**kwargs)


def test_first_cell_height_refuses_overflowing_reynolds():
    # Finite inputs whose product overflows: Re = 1e200 x 1e200 / 1e-100 = inf.
    with pytest.raises(ValueError):
        hull_turbulence.wall_normal_first_cell_height(1e200, 1e200, 1e-100, 50.0)


def test_ittc57_decade_value_is_exact():
    # log10(1e6) - 2 = 4, so C_F = 0.075/16 exactly in binary floating point.
    assert VECTORS["ittc57_cf_decade_1"]["outputs"]["Cf"] == 0.075 / 16
    assert resistance.ittc_1957_cf(1.0e6) == 0.075 / 16


def test_reynolds_and_froude_si():
    v = VECTORS["reynolds_froude_si_1"]
    i = v["inputs"]
    fluid = fs.Fluid("test fluid", 1000.0, i["nu"])
    _close(fs.reynolds_number_si(i["U"], i["L"], fluid), v, "Re")
    _close(fs.froude_number(i["U"], i["L"], g=i["g"]), v, "Fn")
    _close(ship_resistance.froude_number(i["U"], i["L"], gravity=i["g"]), v, "Fn")


def test_reynolds_customary_units():
    v = VECTORS["reynolds_imperial_1"]
    i = v["inputs"]
    _close(resistance.reynolds_number(i["L"], i["V"], i["nu"]), v, "Re")


def test_froude_scaling_both_directions():
    v = VECTORS["froude_scaling_1"]
    i = v["inputs"]
    _close(resistance.froude_speed_scaling(i["model_speed"], i["ship_length"], i["model_length"]),
           v, "ship_speed_kn")
    _close(resistance.model_tow_speed_fps(i["ship_speed"], i["ship_length"], i["model_length"]),
           v, "model_speed_fps")


def test_viscosity_for_reynolds_and_resistance_coefficient():
    v = VECTORS["viscosity_and_coefficient_1"]
    i = v["inputs"]
    _close(ship_resistance.kinematic_viscosity_for_reynolds(i["U"], i["L"], i["Re"]), v, "nu")
    _close(ship_resistance.resistance_coefficient(i["R"], i["rho"], i["S"], i["U"]), v, "C")


def _transfer():
    i = VECTORS["ittc78_transfer_1"]["inputs"]
    return fs.transfer_model_to_ship(
        ct_model=i["ct_model"], re_model=i["re_model"], re_ship=i["re_ship"],
        form_factor_k=i["k"], fn_model=i["fn"], fn_ship=i["fn"], ca_model=i["ca_model"],
        ca_ship=i["ca_ship"], delta_cf=i["delta_cf"], cite=False)


def test_ittc78_simplified_transfer():
    v = VECTORS["ittc78_transfer_1"]
    result = _transfer()
    _close(result.cf_model, v, "Cf_model")
    _close(result.cf_ship, v, "Cf_ship")
    _close(result.cr, v, "C_R")
    _close(result.ct_ship, v, "C_T_ship")


def test_ittc78_transfer_round_trip_returns_model_coefficient():
    # Round-trip identity: ship-to-model with the same k, Re and allowances conserves C_R.
    v = VECTORS["ittc78_transfer_1"]
    i = v["inputs"]
    # Feed the forward engine's own output back, so a forward error that the 1e-11 tolerance
    # admits on C_T,s still has to conserve C_R through the inverse.
    back = fs.transfer_ship_to_model(
        ct_ship=_transfer().ct_ship, re_model=i["re_model"], re_ship=i["re_ship"],
        form_factor_k=i["k"], fn_model=i["fn"], fn_ship=i["fn"], ca_model=i["ca_model"],
        ca_ship=i["ca_ship"], delta_cf=i["delta_cf"], cite=False)
    assert math.isclose(back.ct_model, i["ct_model"], rel_tol=v["tolerance"], abs_tol=0.0), (
        f"round trip C_T,m {back.ct_model!r}, input {i['ct_model']!r}")
    assert math.isclose(back.cr, v["outputs"]["C_R"], rel_tol=v["tolerance"], abs_tol=0.0), (
        f"round trip C_R {back.cr!r}, formula {v['outputs']['C_R']!r}")


def test_holtrop_frictional_resistance():
    v = VECTORS["holtrop_friction_1"]
    i = v["inputs"]
    # The vector records the engine's sea-water constants as inputs; a change to them shows here.
    assert (RHO_SW, NU_SW) == (i["rho"], i["nu"])
    _close(frictional_resistance(i["lwl"], i["U"], i["S"]), v, "R_F")
    _close(resistance.ittc_1957_cf(i["U"] * i["lwl"] / i["nu"]), v, "Cf")


def _check_prohaska_series(i: dict) -> None:
    # Every series holds all six points; strict zip refuses a short or empty column.
    for key in ("Fn", "Re", "Cf", "C_T"):
        assert len(i[key]) == 6, f"prohaska_exact_1 {key} holds {len(i[key])} of 6 points"
    for fn, re, cf in zip(i["Fn"], i["Re"], i["Cf"], strict=True):
        re_formula = fn * math.sqrt(i["g"] * i["L"]) * i["L"] / i["nu"]
        assert math.isclose(re, re_formula, rel_tol=1e-12, abs_tol=0.0)
        assert math.isclose(fs.ittc57_cf(re), cf, rel_tol=1e-12, abs_tol=0.0)


def test_prohaska_fit_recovers_the_building_coefficients():
    v = VECTORS["prohaska_exact_1"]
    i = v["inputs"]
    _check_prohaska_series(i)
    fit = fs.prohaska_form_factor(i["Fn"], i["C_T"], i["Cf"])
    _close(fit.k, v, "k")
    _close(fit.c, v, "c")
    assert fit.n_points == 6
    assert fit.residual_rms < 1e-12


def _drop_last(i):
    i["Re"] = i["Re"][:-1]


def _empty(i):
    i["Re"] = []


def _missing(i):
    del i["Re"]


def _nan(i):
    i["Re"][2] = float("nan")


@pytest.mark.parametrize("damage", [_drop_last, _empty, _missing, _nan])
def test_prohaska_series_check_refuses_damaged_reynolds_column(damage):
    i = copy.deepcopy(VECTORS["prohaska_exact_1"]["inputs"])
    damage(i)
    with pytest.raises((AssertionError, KeyError, ValueError)):
        _check_prohaska_series(i)


def test_prohaska_series_check_accepts_numpy_arrays():
    i = {k: np.asarray(val) if isinstance(val, list) else np.float64(val)
         for k, val in VECTORS["prohaska_exact_1"]["inputs"].items()}
    _check_prohaska_series(i)


def test_prohaska_vector_cites_the_resistance_test_procedure():
    # ITTC 7.5-02-03-01.4 rev. 05 section 2.4.1 refers the form factor to 7.5-02-02-01; that
    # procedure's section 3.6.2 describes the Prohaska plot with an illustrative 0.1 < Fr < 0.2
    # and sets no minimum point count. The inclusive window and six points are prohaska.py choices.
    v = VECTORS["prohaska_exact_1"]
    assert "7.5-02-02-01" in v["source"]
    assert "3.6.2" in v["source_section"]
    assert "7.5-02-03-01.4" not in v["source"]
    assert "prohaska.py choices" in v["source_section"]


@pytest.mark.parametrize("vector_id", ["ittc57_cf_decade_1", "ittc57_cf_model_1", "ittc57_cf_ship_1"])
def test_ittc57_vectors_cite_the_procedure_that_prints_the_line(vector_id):
    # 7.5-02-03-01.4 names the ITTC-1957 line but does not print it; 7.5-02-02-01 rev. 05
    # section 3.6.1 (p. 10) does.
    assert "7.5-02-02-01, rev. 05 (2021), section 3.6.1" in VECTORS[vector_id]["source_section"]


def test_transfer_vector_records_the_procedure_revision():
    v = VECTORS["ittc78_transfer_1"]
    assert "rev. 05 (2021)" in v["source_version"]
    assert "2.4.1" in v["source_section"]


KNOT_FPS_EXACT = 1852 / (3600 * 0.3048)  # 11575/6858 ft/s


@pytest.mark.parametrize("vector_id", ["reynolds_imperial_1", "froude_scaling_1"])
def test_stated_knot_factor_band_matches_the_tolerance(vector_id):
    """The six-decimal factors the tolerance text admits pass both ways; one step past fails."""
    v = VECTORS[vector_id]
    m = re.search(r"from (\d\.\d{6}) to (\d\.\d{6}) either way", " ".join(v["tolerance_basis"].split()))
    assert m, v["tolerance_basis"]
    low, high = float(m.group(1)), float(m.group(2))

    def admitted(k: float) -> bool:  # directly (Re, model speed) and inversely (ship speed)
        return all(math.isclose(a, b, rel_tol=v["tolerance"], abs_tol=0.0)
                   for a, b in ((k, KNOT_FPS_EXACT), (1 / k, 1 / KNOT_FPS_EXACT)))

    assert admitted(low) and admitted(high) and admitted(1.6878)
    assert not admitted(round(low - 1e-6, 6)) and not admitted(round(high + 1e-6, 6))
