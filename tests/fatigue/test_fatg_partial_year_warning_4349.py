"""FATG partial-year warning: epsilon, caller location, once per run (#4349, after #4434)."""

import ast
import inspect
import math
import shutil
import subprocess
import sys
import warnings
from concurrent.futures import ThreadPoolExecutor

import pytest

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


@pytest.mark.parametrize("loader_globals", [{"__loader__": None}, {}], ids=["none", "absent"])
def test_partial_year_kernel_returns_result_from_exec(loader_globals):
    namespace = {
        "__name__": "__main__", "__spec__": None, **loader_globals,
        "fatg": fatg, "omega": OMEGA, "rao": RAO, "states": STATES,
    }
    with pytest.warns(fatg.PartialYearWarning) as caught:
        exec("result = fatg.fatg_annual_damage(omega, rao, states, sn_curve='F')", namespace)
    assert len(caught) == 1
    assert namespace["result"].annual_damage > 0


def test_partial_year_excessive_stacklevel_warns_at_outermost_frame():
    def check_location():
        frame = sys._getframe()
        while frame.f_back is not None:
            frame = frame.f_back
        expected = (frame.f_code.co_filename, frame.f_lineno)
        with pytest.warns(fatg.PartialYearWarning) as caught:
            fatg.warn_partial_year(0.9, "occurrence", stacklevel=10_000)
        assert [(w.filename, w.lineno) for w in caught] == [expected]

    # A worker thread has a file-backed outermost frame even under python -m pytest.
    with ThreadPoolExecutor(max_workers=1) as pool:
        pool.submit(check_location).result()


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


# --- a plain "python script.py" caller under -W error (#4446 P3) ---

_SCRIPT = '''\
import importlib.util
import sys

# fatg.py needs only the standard library; loading it by path keeps the
# package's optional dependencies out of this interpreter.
spec = importlib.util.spec_from_file_location("fatg_under_test", sys.argv[1])
fatg = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = fatg
spec.loader.exec_module(fatg)
fatg.warn_partial_year(0.9, "occurrence")
'''


def _interpreters():
    found = {sys.executable: "current"}
    for name in ("python3.12", "python3.13"):
        path = shutil.which(name)
        if path and path not in found:
            found[path] = name
    return list(found.items())


@pytest.mark.parametrize("interpreter", [path for path, _ in _interpreters()],
                         ids=[label for _, label in _interpreters()])
def test_script_main_caller_under_w_error_raises_partial_year(tmp_path, interpreter):
    # A script run as __main__ has __spec__ None and __loader__ set. Passing
    # those globals to warn_explicit makes Python 3.12+ issue its own
    # DeprecationWarning first, which -W error raises instead.
    script = tmp_path / "caller.py"
    script.write_text(_SCRIPT)
    done = subprocess.run(
        [interpreter, "-I", "-W", "error", str(script), inspect.getfile(fatg)],
        capture_output=True, text=True, timeout=60, cwd=tmp_path,
    )
    assert done.returncode == 1, done.stderr
    raised = done.stderr.strip().splitlines()[-1]
    assert raised.startswith("fatg_under_test.PartialYearWarning: occurrence total 0.9"), done.stderr


# --- globals whose __loader__ differs from __spec__.loader (#4454 review) ---

_MISMATCH_SCRIPT = _SCRIPT.replace('fatg.warn_partial_year(0.9, "occurrence")\n', """\
# A caller module whose __spec__.loader is set and whose __loader__ is an
# unequal loader (another module name). CPython compares the two with !=, and
# SourceFileLoader equality compares name and path.
caller = dict(vars(fatg))
caller["__loader__"] = importlib.machinery.SourceFileLoader("other_module", sys.argv[1])
assert caller["__loader__"] != caller["__spec__"].loader
exec("fatg.warn_partial_year(0.9, 'occurrence')", {**caller, "fatg": fatg})
""").replace("import importlib.util\n", "import importlib.machinery\nimport importlib.util\n")


@pytest.mark.parametrize("interpreter", [path for path, _ in _interpreters()],
                         ids=[label for _, label in _interpreters()])
def test_loader_mismatch_under_w_error_raises_partial_year(tmp_path, interpreter):
    # Python 3.12+ issues "Module globals; __loader__ != __spec__.loader" as a
    # DeprecationWarning when given such globals; -W error would raise it instead.
    script = tmp_path / "caller.py"
    script.write_text(_MISMATCH_SCRIPT)
    done = subprocess.run(
        [interpreter, "-I", "-W", "error", str(script), inspect.getfile(fatg)],
        capture_output=True, text=True, timeout=60, cwd=tmp_path,
    )
    assert done.returncode == 1, done.stderr
    raised = done.stderr.strip().splitlines()[-1]
    assert raised.startswith("fatg_under_test.PartialYearWarning: occurrence total 0.9"), done.stderr


_ZIP_CALLER = "import fatg_under_test\n\ndef run():\n    fatg_under_test.warn_partial_year(0.9, 'occurrence', stacklevel=1)  # ZIP_SOURCE\n"


@pytest.mark.parametrize("interpreter", [path for path, _ in _interpreters()],
                         ids=[label for _, label in _interpreters()])
def test_zip_imported_caller_keeps_its_source_line(tmp_path, interpreter):
    # A zip-imported module has no file on disk; the warning shows its source
    # line only through module_globals (loader.get_source). Its __loader__ is
    # its __spec__.loader, so the globals are still passed.
    import zipfile

    archive = tmp_path / "callers.zip"
    with zipfile.ZipFile(archive, "w") as bundle:
        bundle.writestr("zip_caller.py", _ZIP_CALLER)
    script = tmp_path / "caller.py"
    script.write_text(_SCRIPT.replace(
        'fatg.warn_partial_year(0.9, "occurrence")\n',
        f"sys.path.insert(0, {str(archive)!r})\nimport zip_caller\n"
        "assert zip_caller.__loader__ is zip_caller.__spec__.loader\n"
        # Spy on warn_explicit, which fatg reaches as warnings.warn_explicit, to
        # see the module_globals it passes on every version (#4460 review).
        "import warnings\nseen = []\noriginal = warnings.warn_explicit\n"
        "def spy(*args, **kwargs):\n"
        "    seen.append(kwargs.get('module_globals'))\n"
        "    return original(*args, **kwargs)\n"
        "warnings.warn_explicit = spy\nzip_caller.run()\nwarnings.warn_explicit = original\n"
        "print(len(seen) == 1 and seen[0] is vars(zip_caller))\n"
        "print(sys.version_info >= (3, 13))\n",
    ))
    done = subprocess.run(
        [interpreter, "-I", "-W", "default", str(script), inspect.getfile(fatg)],
        capture_output=True, text=True, timeout=60, cwd=tmp_path,
    )
    assert done.returncode == 0, done.stderr
    assert "PartialYearWarning: occurrence total 0.9" in done.stderr, done.stderr
    # CPython 3.11 and 3.12 do not print a zip module's source line for any
    # warning, warnings.warn included; 3.13 does, through module_globals.
    passed_zip_globals, prints_source = done.stdout.split()
    # Every version: warn_explicit received the zip module's own globals.
    assert passed_zip_globals == "True", done.stdout
    if prints_source == "True":
        assert "# ZIP_SOURCE" in done.stderr, done.stderr
