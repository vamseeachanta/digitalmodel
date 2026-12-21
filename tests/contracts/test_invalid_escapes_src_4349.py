"""Nine src modules compile with invalid-escape warnings as errors (#4349).

Python 3.12 reports an invalid escape such as '\\d' in a plain string as SyntaxWarning
(3.11: DeprecationWarning); a strict import (-W error) fails on it. data.py is
covered by #4489 and is not listed here.
"""

import warnings
from pathlib import Path

import pytest


REPO_ROOT = Path(__file__).resolve().parents[2]
FILES = [
    "src/digitalmodel/data_systems/data_procurement/rig_name_matcher_openwells.py",
    "src/digitalmodel/infrastructure/core/database_legacy.py",
    "src/digitalmodel/infrastructure/persistence/database_legacy.py",
    "src/digitalmodel/infrastructure/utils/database.py",
    "src/digitalmodel/infrastructure/utils/documentation_components.py",
    "src/digitalmodel/infrastructure/utils/log_file_analysis_components.py",
    "src/digitalmodel/infrastructure/utils/ong_fd_components.py",
    "src/digitalmodel/infrastructure/utils/visualization/data_extraction.py",
    "src/digitalmodel/solvers/fea_model/shape_components.py",
]


@pytest.mark.parametrize("relpath", FILES, ids=[Path(f).name + ":" + Path(f).parent.name for f in FILES])
def test_compiles_with_invalid_escape_warnings_as_errors(relpath):
    source = (REPO_ROOT / relpath).read_text(encoding="utf-8")
    with warnings.catch_warnings():
        warnings.simplefilter("error", SyntaxWarning)
        warnings.simplefilter("error", DeprecationWarning)
        compile(source, relpath, "exec")
