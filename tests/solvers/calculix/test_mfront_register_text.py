"""The public CAE register's MFront row states where TFEL/mfront can be installed from (#7358 follow-up)."""

from pathlib import Path

REGISTER = Path(__file__).resolve().parents[3] / "docs/integrations/open-source-cae-register.md"


def _mfront_row():
    rows = [line for line in REGISTER.read_text(encoding="utf-8").splitlines() if line.startswith("| MFront |")]
    assert len(rows) == 1
    return rows[0]


def test_register_does_not_say_mfront_needs_a_source_build():
    # conda-forge ships prebuilt mfront (TFEL) 3.2.1 to 5.2.0, 4.2.1 included.
    assert "mfront must be built from source" not in _mfront_row()


def test_register_names_the_conda_forge_mfront_builds():
    row = _mfront_row()
    assert "[conda-forge has mfront (TFEL) builds](https://anaconda.org/conda-forge/mfront)" in row
    assert "install TFEL (conda-forge) or build it" in row
    # The ccx rebuild with Makefile_MFront still stands.
    assert "it must be rebuilt with `Makefile_MFront`" in row
