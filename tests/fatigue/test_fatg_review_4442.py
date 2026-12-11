"""PR 4442 review: partial-year warning from notebook-like callers, numpy occurrences."""

import importlib.machinery
import types
import warnings

import numpy as np
import pytest

from digitalmodel.fatigue import fatg
from tests.fatigue.test_fatg_workflow import OMEGA, RAO

CELL = """
from digitalmodel.fatigue.fatg import FatgSeaState, fatg_annual_damage
result = fatg_annual_damage(OMEGA, RAO, [FatgSeaState(3.0, 5.0, 0.5)], sn_curve="F")
"""


@pytest.mark.parametrize(
    "loader",
    [None, importlib.machinery.BuiltinImporter],
    ids=["notebook-namespace", "python-c-namespace"],
)
def test_partial_year_warning_from_main_namespace_without_spec(loader):
    # IPython runs cells in ModuleType("__main__") (__loader__ and __spec__ None);
    # ``python -c`` has __loader__ BuiltinImporter and __spec__ None.
    namespace = types.ModuleType("__main__").__dict__
    namespace.update(__loader__=loader, __spec__=None, OMEGA=OMEGA, RAO=RAO)
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        exec(compile(CELL, "<ipython-input-1>", "exec"), namespace)
    assert namespace["result"].annual_damage > 0
    partial = [w for w in caught if issubclass(w.category, fatg.PartialYearWarning)]
    assert len(partial) == 1
    assert partial[0].filename == "<ipython-input-1>"


@pytest.mark.parametrize("occ", [np.float32(0.5), np.float64(0.5), np.int64(1)])
def test_numpy_scalar_occurrence_accepted(occ):
    expected = fatg.fatg_heading_cycles(5.0, float(occ))
    assert fatg.fatg_heading_cycles(5.0, occ) == pytest.approx(expected, rel=1e-6)


def test_numpy_float32_table_matches_float_table():
    occs = np.array([0.6, 0.4], dtype=np.float32)
    as_np = fatg.fatg_annual_damage(
        OMEGA, RAO, [fatg.FatgSeaState(3.0, 5.0, o) for o in occs], sn_curve="F"
    )
    as_float = fatg.fatg_annual_damage(
        OMEGA, RAO, [fatg.FatgSeaState(3.0, 5.0, float(o)) for o in occs], sn_curve="F"
    )
    assert as_np.annual_damage == pytest.approx(as_float.annual_damage, rel=1e-12)


@pytest.mark.parametrize("bad", [True, np.bool_(True), "0.5", None])
def test_non_numeric_occurrence_still_rejected(bad):
    with pytest.raises((ValueError, TypeError)):
        fatg.fatg_heading_cycles(5.0, bad)
