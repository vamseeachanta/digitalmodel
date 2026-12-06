"""Contract for the converter suite's checked-in data fixtures (issue #2008).

The real-model tests in this package depend on model-library files under the
OrcaFlex documentation tree. A stale root previously made every such fixture
``pytest.skip``, so the suite reported green while exercising no real model.
These tests pin two properties: every declared root and required target
resolves, and an absent required target fails rather than skips.
"""

import os
import subprocess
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


@pytest.fixture
def checkout_docs(pytestconfig: pytest.Config) -> Path:
    return pytestconfig.rootpath / 'docs' / 'domains' / 'orcaflex'


@pytest.mark.parametrize(('fixture', 'relative'), [
    ('a01_single_file', 'examples/raw/A01/A01 Catenary riser.yml'),
    ('a01_modular_dir', 'examples/modular/A01/A01 Catenary riser'),
    ('a01_master_file', 'examples/modular/A01/A01 Catenary riser/master.yml'),
    ('spec_file', 'pipeline/installation/floating/30in_pipeline/spec.yml'),
])
def test_default_fixture_uses_checkout_data(request, checkout_docs, fixture, relative):
    expected = checkout_docs / relative
    assert getattr(conftest, REQUIRED_FIXTURES[fixture]).resolve() == expected
    assert request.getfixturevalue(fixture).resolve() == expected


@pytest.mark.parametrize('path', conftest.REQUIRED_FILES, ids=lambda p: p.name)
def test_required_file_is_tracked_file(
    path: Path, checkout_docs: Path, pytestconfig: pytest.Config,
):
    assert path.is_file()
    assert path.resolve().is_relative_to(checkout_docs)
    relative = path.resolve().relative_to(pytestconfig.rootpath)
    git_env = os.environ.copy()
    for name in ('GIT_DIR', 'GIT_WORK_TREE', 'GIT_COMMON_DIR', 'GIT_INDEX_FILE'):
        git_env.pop(name, None)
    subprocess.run(
        ['git', '--literal-pathspecs', 'ls-files', '--error-unmatch', '--', relative.as_posix()],
        cwd=pytestconfig.rootpath, env=git_env, check=True,
    )


@pytest.mark.parametrize('path', conftest.REQUIRED_DIRS, ids=lambda p: p.name)
def test_required_dir_is_directory(path: Path, checkout_docs: Path):
    assert path.is_dir()
    assert path.resolve().is_relative_to(checkout_docs)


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


class TestAlternateParents:
    @pytest.fixture
    def raw_single_dir(self, tmp_path: Path) -> Path:
        return tmp_path / 'raw'

    @pytest.fixture
    def modular_dir(self, tmp_path: Path) -> Path:
        return tmp_path / 'modular'

    def test_children_use_parent_fixtures(self, request, raw_single_dir, modular_dir):
        single = raw_single_dir / 'A01' / 'A01 Catenary riser.yml'
        master = modular_dir / 'A01' / 'A01 Catenary riser' / 'master.yml'
        single.parent.mkdir(parents=True)
        master.parent.mkdir(parents=True)
        single.write_text("General: {}\n", encoding="utf-8")
        master.write_text("[]\n", encoding="utf-8")

        assert request.getfixturevalue('a01_single_file') == single
        assert request.getfixturevalue('a01_modular_dir') == master.parent
        assert request.getfixturevalue('a01_master_file') == master

    @pytest.mark.parametrize('fixture', sorted(REQUIRED_FIXTURES))
    def test_required_fixture_fails_not_skips_when_absent(
        self, request, monkeypatch, tmp_path, raw_single_dir, modular_dir, fixture,
    ):
        raw_single_dir.mkdir()
        modular_dir.mkdir()
        if fixture == 'a01_master_file':
            (modular_dir / 'A01' / 'A01 Catenary riser').mkdir(parents=True)
        monkeypatch.setattr(conftest, 'SPEC_FILE', tmp_path / 'absent.yml')
        assert_fails_not_skips(request.getfixturevalue, fixture)
