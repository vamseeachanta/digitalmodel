"""Contract for the converter suite's checked-in data fixtures (issue #2008).

The real-model tests in this package depend on model-library files under the
OrcaFlex documentation tree. A stale root previously made every such fixture
``pytest.skip``, so the suite reported green while exercising no real model.
These tests pin two properties: every declared root and required target
resolves, and an absent required target fails rather than skips.
"""

from pathlib import Path

import pytest

from tests.solvers.orcaflex.format_converter import conftest

DECLARED_PATHS = sorted(
    (name, value)
    for name, value in vars(conftest).items()
    if name.isupper() and isinstance(value, Path)
)

REQUIRED_FIXTURES = {
    'a01_single_file': 'A01_SINGLE_FILE',
    'a01_modular_dir': 'A01_MODULAR_DIR',
    'a01_master_file': 'A01_MASTER_FILE',
    'spec_file': 'SPEC_FILE',
}


def assert_fails_not_skips(action, *args, **kwargs):
    """Run ``action`` and require a test failure; a skip is reported as a failure.

    ``pytest.raises(pytest.fail.Exception)`` alone would let a skip escape and
    turn this check itself into a silent skip.
    """
    with pytest.raises((pytest.fail.Exception, pytest.skip.Exception)) as info:
        action(*args, **kwargs)
    assert info.type is pytest.fail.Exception, f"skipped instead of failing: {info.value}"
    assert 'not found' in str(info.value)


def test_declared_paths_are_discovered():
    """The module-level path scan sees the roots and required targets."""
    names = {name for name, _ in DECLARED_PATHS}
    assert {'EXAMPLES_DIR', 'PIPELINE_DIR', *REQUIRED_FIXTURES.values()} <= names


@pytest.mark.parametrize(
    'name,path', DECLARED_PATHS, ids=[name for name, _ in DECLARED_PATHS],
)
def test_declared_path_resolves(name: str, path: Path):
    """Every declared data root and required target exists in the checkout."""
    assert path.exists(), f"{name} does not resolve: {path}"


@pytest.mark.parametrize('path', conftest.REQUIRED_FILES, ids=lambda p: p.name)
def test_required_file_is_tracked_file(path: Path):
    assert path.is_file()
    assert path.is_relative_to(conftest.ORCAFLEX_DOCS_DIR)


@pytest.mark.parametrize('path', conftest.REQUIRED_DIRS, ids=lambda p: p.name)
def test_required_dir_is_directory(path: Path):
    assert path.is_dir()
    assert path.is_relative_to(conftest.ORCAFLEX_DOCS_DIR)


def test_require_path_fails_for_missing_file(tmp_path: Path):
    assert_fails_not_skips(conftest.require_path, tmp_path / 'absent.yml')


def test_require_path_fails_for_missing_dir(tmp_path: Path):
    assert_fails_not_skips(conftest.require_path, tmp_path / 'absent', is_dir=True)


def test_require_path_rejects_wrong_kind(tmp_path: Path):
    """A file where a directory is required (or the reverse) is not accepted."""
    f = tmp_path / 'f.yml'
    f.write_text('x: 1\n', encoding='utf-8')
    assert_fails_not_skips(conftest.require_path, f, is_dir=True)
    assert_fails_not_skips(conftest.require_path, tmp_path)
    assert conftest.require_path(f) == f
    assert conftest.require_path(tmp_path, is_dir=True) == tmp_path


@pytest.mark.parametrize('fixture,constant', sorted(REQUIRED_FIXTURES.items()))
def test_required_fixture_fails_not_skips_when_absent(
    request: pytest.FixtureRequest,
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
    fixture: str,
    constant: str,
):
    """Each real-model fixture fails, never skips, when its target is absent."""
    monkeypatch.setattr(conftest, constant, tmp_path / 'absent')
    assert_fails_not_skips(request.getfixturevalue, fixture)
