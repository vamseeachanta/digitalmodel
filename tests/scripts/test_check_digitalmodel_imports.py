"""The static digitalmodel import checker and its shrink-only baseline (PRO-32)."""

from __future__ import annotations

from functools import cache
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import sys

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/ci/check_digitalmodel_imports.py"
BASELINE = ROOT / "scripts/ci/digitalmodel_import_baseline.txt"
# Known dead imports left after PRO-32. The baseline may only shrink: lower this
# number when an entry is repaired, never raise it.
KNOWN_DEAD_IMPORTS = 20


@cache
def checker():
    spec = importlib.util.spec_from_file_location("digitalmodel_import_checker", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def git(repo, *args):
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    env["GIT_CONFIG_GLOBAL"] = os.devnull
    env["GIT_CONFIG_NOSYSTEM"] = "1"
    subprocess.run(["git", *args], cwd=repo, env=env, check=True, capture_output=True)


def write(repo: Path, name: str, text: str) -> None:
    path = repo / name
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")


@pytest.fixture
def repo(tmp_path):
    """A small package with a compat redirect, a lazy alias and a __getattr__ module."""
    write(tmp_path, "src/digitalmodel/__init__.py",
          '_LAZY_COMPAT_ATTRS = {"OrcaFlex": ("digitalmodel.solvers.orcaflex.core", "OrcaFlex")}\n'
          "def __getattr__(name):\n    raise AttributeError(name)\n")
    write(tmp_path, "src/digitalmodel/_compat.py",
          '_FLAT_TO_GROUP = {"orcaflex": "solvers"}\n'
          '_FLAT_TO_FULL_PATH = {"post": "digitalmodel.solvers.orcaflex.post_process"}\n')
    write(tmp_path, "src/digitalmodel/solvers/__init__.py", "")
    write(tmp_path, "src/digitalmodel/solvers/orcaflex/__init__.py",
          "from .core import *\nfrom .core import OrcaFlex as Alias\n")
    write(tmp_path, "src/digitalmodel/solvers/orcaflex/core.py",
          "__all__ = ['OrcaFlex']\nclass OrcaFlex:\n    pass\n"
          "try:\n    import numpy as np\nexcept ImportError:\n    FALLBACK = 1\n")
    write(tmp_path, "src/digitalmodel/solvers/orcaflex/post_process.py", "def run():\n    pass\n")
    write(tmp_path, "src/digitalmodel/solvers/orcaflex/dynamic.py",
          "def __getattr__(name):\n    return name\n")
    write(tmp_path, "src/digitalmodel/data/readme.txt", "namespace folder\n")
    git(tmp_path, "init", "-q")
    return tmp_path


def findings(repo, source: str, folder: str = "scripts"):
    write(repo, f"{folder}/sample.py", source)
    git(repo, "add", "-A")
    dead, unparsable, redirects = checker().scan(repo, (folder,))
    return [(module, name) for _path, _line, module, name in dead], unparsable, redirects


@pytest.mark.parametrize(
    "source",
    [
        "import digitalmodel.solvers.orcaflex.core\n",
        "from digitalmodel.solvers.orcaflex import OrcaFlex, Alias, core\n",
        "from digitalmodel.solvers.orcaflex.core import np\n",
        "from digitalmodel import OrcaFlex\n",            # lazy alias
        "from digitalmodel import orcaflex\n",            # package __getattr__ redirect
        "from digitalmodel.orcaflex.core import OrcaFlex\n",  # _FLAT_TO_GROUP
        "from digitalmodel.post import run\n",           # _FLAT_TO_FULL_PATH
        "from digitalmodel.solvers.orcaflex.dynamic import anything\n",
        "import digitalmodel.data\n",
        "try:\n    import digitalmodel.missing\nexcept ImportError:\n    pass\n",
        "try:\n    from digitalmodel.missing import x\nexcept (ValueError, ModuleNotFoundError):\n    pass\n",
        "from typing import TYPE_CHECKING\nif TYPE_CHECKING:\n    from digitalmodel.missing import x\n",
        "import contextlib\nwith contextlib.suppress(ImportError):\n    import digitalmodel.missing\n",
        "def f():\n    try:\n        import digitalmodel.missing\n    except Exception:\n        return None\n",
        "from .relative import nothing\n",
        "import numpy.digitalmodel\n",
    ],
)
def test_resolvable_or_guarded_imports_are_not_reported(repo, source):
    dead, unparsable, _ = findings(repo, source)
    assert dead == [] and unparsable == []


@pytest.mark.parametrize(
    ("source", "expected"),
    [
        ("import digitalmodel.missing\n", [("digitalmodel.missing", "")]),
        ("from digitalmodel.solvers.orcaflex.core import Nope\n",
         [("digitalmodel.solvers.orcaflex.core", "Nope")]),
        ("from digitalmodel import Nope\n", [("digitalmodel", "Nope")]),
        # a * import takes __all__ only, so FALLBACK is not re-exported
        ("from digitalmodel.solvers.orcaflex import FALLBACK\n",
         [("digitalmodel.solvers.orcaflex", "FALLBACK")]),
        ("from digitalmodel.modules.orcaflex import core\n", [("digitalmodel.modules.orcaflex", "")]),
        ("from digitalmodel.data import Catalog\n", [("digitalmodel.data", "Catalog")]),
        ("try:\n    pass\nexcept ImportError:\n    import digitalmodel.missing\n",
         [("digitalmodel.missing", "")]),
        ("if not TYPE_CHECKING:\n    import digitalmodel.missing\n", [("digitalmodel.missing", "")]),
        ("try:\n    import digitalmodel.missing\nexcept KeyError:\n    pass\n",
         [("digitalmodel.missing", "")]),
    ],
)
def test_dead_imports_are_reported(repo, source, expected):
    dead, _, _ = findings(repo, source)
    assert dead == expected


def test_deprecated_redirects_are_listed_but_not_counted(repo):
    dead, _, redirects = findings(repo, "from digitalmodel.orcaflex.core import OrcaFlex\n")
    assert dead == []
    assert [(r[2], r[3]) for r in redirects] == [
        ("digitalmodel.orcaflex.core", "digitalmodel.solvers.orcaflex.core")
    ]


def test_unparsable_file_is_listed(repo):
    dead, unparsable, _ = findings(repo, "print 'python 2'\n")
    assert dead == [] and unparsable == [("scripts/sample.py", "SyntaxError")]


def test_untracked_files_are_not_scanned(repo):
    findings(repo, "x = 1\n")
    write(repo, "scripts/untracked.py", "import digitalmodel.missing\n")
    dead, _, _ = checker().scan(repo, ("scripts",))
    assert dead == []


def test_new_dead_import_and_stale_baseline_both_fail(repo, capsys):
    module = checker()
    baseline = repo / "baseline.txt"
    findings(repo, "import digitalmodel.missing\n")
    assert module.main(["--root", str(repo), "--baseline", str(baseline), "scripts"]) == 1
    assert "new dead import" in capsys.readouterr().out

    assert module.main(["--root", str(repo), "--baseline", str(baseline),
                        "--write-baseline", "scripts"]) == 0
    assert module.main(["--root", str(repo), "--baseline", str(baseline), "scripts"]) == 0

    findings(repo, "x = 1\n")  # repaired: the baseline row is now stale
    capsys.readouterr()
    assert module.main(["--root", str(repo), "--baseline", str(baseline), "scripts"]) == 1
    assert "stale baseline entry" in capsys.readouterr().out


def test_scoped_run_does_not_judge_rows_outside_its_folders(repo, capsys):
    module = checker()
    baseline = repo / "baseline.txt"
    findings(repo, "import digitalmodel.missing\n")
    module.main(["--root", str(repo), "--baseline", str(baseline), "--write-baseline", "scripts"])
    write(repo, "examples/clean.py", "x = 1\n")
    git(repo, "add", "-A")
    capsys.readouterr()
    assert module.main(["--root", str(repo), "--baseline", str(baseline), "examples"]) == 0
    assert "stale baseline entry" not in capsys.readouterr().out


def test_duplicate_baseline_row_is_rejected(tmp_path):
    path = tmp_path / "b.txt"
    row = json.dumps(["a.py", "digitalmodel.x", ""])
    path.write_text(f"{row}\n{row}\n", encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate"):
        checker().read_baseline(path)


def test_repository_has_no_dead_import_outside_the_shrinking_baseline():
    module = checker()
    dead, _unparsable, _redirects = module.scan(ROOT)
    current = {module.entry(f) for f in dead}
    known = module.read_baseline(BASELINE)
    new = sorted(current - known)
    stale = sorted(known - current)
    assert not new, "new dead digitalmodel imports:\n" + "\n".join(map(str, new))
    assert not stale, "repaired; remove from the baseline:\n" + "\n".join(map(str, stale))
    assert len(known) <= KNOWN_DEAD_IMPORTS, "the dead-import baseline may only shrink"


def test_the_three_validation_scripts_use_no_deprecated_redirect():
    _dead, _unparsable, redirects = checker().scan(ROOT, ("scripts",))
    flagged = {r[0] for r in redirects}
    for name in ("run_validation.py", "validate_calm_buoy_files.py",
                 "generate_calm_buoy_project.py"):
        assert f"scripts/{name}" not in flagged
