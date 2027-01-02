"""The capytaine manifest and docs state what the code does (#6741).

Three statements had drifted from the code: the manifest RAO equation used the
exp(+j w t) damping sign, the SolverConfig comments listed solver options that
CapytaineSolver refuses, and compute_rao_manual gave N.s/m for every term of
damping_extra. Capytaine itself is not needed.
"""

import inspect
import re
from pathlib import Path

import pytest
import yaml

import digitalmodel.hydrodynamics.capytaine as capy_pkg
from digitalmodel.hydrodynamics.capytaine import models
from digitalmodel.hydrodynamics.capytaine.models import SolverConfig
from digitalmodel.hydrodynamics.capytaine.rao import compute_rao_manual

MANIFEST = Path(capy_pkg.__file__).parent / "manifest.yaml"


def _equation(name):
    data = yaml.safe_load(MANIFEST.read_text(encoding="utf-8"))
    return next(f["equation"] for f in data["functions"] if f["name"] == name)


def test_manifest_rao_uses_minus_j_omega_damping():
    equation = _equation("compute_rao").replace(" ", "")
    assert "-j*omega*(B+B_ext)" in equation or "-j*omega*B" in equation
    assert "+j*omega*B" not in equation


def _commented_options(field):
    """Quoted values in the inline comment of a SolverConfig field."""
    source = inspect.getsource(models.SolverConfig)
    line = next(l for l in source.splitlines() if re.match(rf"\s*{field}\s*:", l))
    comment = line.split("#", 1)[1] if "#" in line else ""
    return re.findall(r'"([^"]+)"', comment)


@pytest.mark.parametrize("field", ["green_function", "method"])
def test_solver_config_comments_list_only_accepted_values(field):
    from digitalmodel.hydrodynamics.capytaine.solver import CapytaineSolver

    options = _commented_options(field)
    assert options, f"{field} comment lists no options"
    for value in options:
        solver = CapytaineSolver.__new__(CapytaineSolver)
        solver.solver_config = SolverConfig(**{field: value})
        assert solver._unsupported_settings() == [], (field, value)


def test_damping_extra_units_are_mixed_like_the_other_matrices():
    doc = inspect.getdoc(compute_rao_manual)
    block = doc.split("damping_extra:", 1)[1].split("Returns:", 1)[0]
    assert "N.s/m" in block and "N.m.s/rad" in block
