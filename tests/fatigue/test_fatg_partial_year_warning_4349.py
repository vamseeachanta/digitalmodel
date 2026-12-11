"""FATG partial-year warning: epsilon, caller location, once per run (#4349, after #4434)."""

import ast
import inspect
import math
import warnings

from digitalmodel.fatigue import fatg
from tests.fatigue.test_fatg_occurrence_fractions_4349 import kernel
from tests.fatigue.test_fatg_workflow import OMEGA, RAO


def _recorded(fn, times=2):
    with warnings.catch_warnings(record=True) as caught:
        warnings.resetwarnings()
        warnings.simplefilter("default")  # Python's default: once per location
        for _ in range(times):
            fn()
    return [w for w in caught if issubclass(w.category, UserWarning)]


def test_decimal_0999_table_does_not_warn():
    # 0.3 + 0.699 is 0.999 in decimal but 0.9989999999999999 in binary.
    assert math.fsum([0.3, 0.699]) < 0.999
    with warnings.catch_warnings():
        warnings.simplefilter("error", UserWarning)
        assert kernel([0.3, 0.699]).annual_damage > 0


STATES = [fatg.FatgSeaState(3.0, 5.0, 0.55), fatg.FatgSeaState(8.0, 7.0, 0.35)]


def _kernel_call():
    return fatg.fatg_annual_damage(OMEGA, RAO, STATES, sn_curve="F")  # KERNEL_LINE


def test_kernel_warns_every_run_at_the_caller():
    caught = _recorded(_kernel_call)
    assert len(caught) == 2
    line = _line_of("KERNEL_LINE")
    assert [(w.filename, w.lineno) for w in caught] == [(__file__, line)] * 2
    assert all(issubclass(w.category, fatg.PartialYearWarning) for w in caught)


def _router_call(tmp_path):
    from digitalmodel.fatg_spectral_fatigue.workflow import router

    cfg = {
        "basename": "fatg_spectral_fatigue", "_config_dir_path": str(tmp_path),
        "fatg_spectral_fatigue": {
            "design_life_years": 20.0, "dff": 1.0, "sn_curve": "F",
            "rao": {"omega_rad_per_s": OMEGA, "stress_per_wave_height": RAO},
            "sea_states": [{"hs": 3.0, "tz": 5.0, "occurrence_fraction": 0.55},
                           {"hs": 8.0, "tz": 7.0, "occurrence_fraction": 0.35}],
            "output_dir": str(tmp_path / "results"),
        },
    }
    return router(cfg)  # ROUTER_LINE


def test_router_warns_once_per_run_with_the_config_label(tmp_path):
    caught = _recorded(lambda: _router_call(tmp_path))
    assert len(caught) == 2
    assert all("occurrence_fraction total 0.9 " in str(w.message) for w in caught)
    line = _line_of("ROUTER_LINE")
    assert [(w.filename, w.lineno) for w in caught] == [(__file__, line)] * 2


def _line_of(marker):
    with open(__file__) as source:
        return next(i for i, text in enumerate(source, 1) if f"# {marker}" in text and "_line_of" not in text)


def test_tolerance_docstring_sits_under_its_name():
    tree = ast.parse(inspect.getsource(fatg))
    body = tree.body
    for i, node in enumerate(body):
        if isinstance(node, ast.Assign) and any(
            getattr(t, "id", None) == "OCCURRENCE_TOTAL_TOLERANCE" for t in node.targets
        ):
            doc = body[i + 1]
            assert isinstance(doc, ast.Expr) and isinstance(doc.value, ast.Constant)
            assert "excess of the occurrence total" in doc.value.value
            return
    raise AssertionError("OCCURRENCE_TOTAL_TOLERANCE not found")
