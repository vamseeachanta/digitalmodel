"""#4964: the fully commented post_process sketch is gone and nothing needs it.

`post_process/orcaflex_post_process.py` held 168 lines, all comments, and no
source, test, script, example or config imported it. The engine basename
`orcaflex_post_process` maps to the package (`_compat.py`), not the module.
"""

import importlib
import importlib.util
from pathlib import Path
import re

import digitalmodel

PACKAGE = "digitalmodel.solvers.orcaflex.post_process"
PACKAGE_DIR = Path(digitalmodel.__file__).parent / "solvers/orcaflex/post_process"
REPO_ROOT = Path(__file__).resolve().parents[3]


def test_commented_sketch_module_is_removed():
    assert importlib.util.find_spec(f"{PACKAGE}.orcaflex_post_process") is None
    assert sorted(p.name for p in PACKAGE_DIR.glob("*.py")) == [
        "__init__.py", "postProcessPlotting.py",
    ]


def test_package_and_plotting_helper_still_import():
    package = importlib.import_module(PACKAGE)
    plotting = importlib.import_module(f"{PACKAGE}.postProcessPlotting")
    assert package.__doc__ == "OrcaFlex post-processing module."
    assert callable(plotting.postProcessPlotting)


def test_flat_basename_still_routes_to_the_package():
    from digitalmodel._compat import _FLAT_TO_FULL_PATH

    assert _FLAT_TO_FULL_PATH["orcaflex_post_process"] == PACKAGE


def test_agent_pack_cites_only_existing_package_files():
    pack = (PACKAGE_DIR / "docs/agent-pack.md").read_text(encoding="utf-8")
    cited = set(re.findall(r"\[(src/digitalmodel/[^\]:]+):L\d+", pack))
    missing = sorted(path for path in cited if not (REPO_ROOT / path).is_file())
    assert not missing
