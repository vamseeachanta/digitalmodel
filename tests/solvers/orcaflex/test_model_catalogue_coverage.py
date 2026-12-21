# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Solver-free checks that every catalogue owner has a card or an omission."""

import importlib.util
from html import escape
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[3]
SOURCE = ROOT / "src/digitalmodel/solvers/orcaflex/model_catalogue.py"
DOMAIN = "docs/domains/orcaflex"
PAGE = ROOT / DOMAIN / "library/model_catalogue.html"


def load_module():
    """Load the generator by path without entering the solver initializer."""
    spec = importlib.util.spec_from_file_location("catalogue_coverage", SOURCE)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def write(root, relative, text="General: {}\n"):
    target = root / relative
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(text, encoding="utf-8")


def make_roots(root):
    for folder in ("library/model_library", "templates", "library/templates"):
        (root / DOMAIN / folder).mkdir(parents=True, exist_ok=True)


def omissions_for(tmp_path):
    module = load_module()
    groups = module.source_groups(tmp_path / DOMAIN)
    omissions = []
    entries = list(module.catalogue_entries(tmp_path, groups, omissions))
    return entries, omissions


def test_absent_roots_are_listed_with_reason(tmp_path):
    """A missing catalogue root is reported instead of raising."""
    write(tmp_path, f"{DOMAIN}/library/templates/synthetic/spec.yml")
    entries, omissions = omissions_for(tmp_path)
    assert [path for path, _, _ in entries] == [
        f"{DOMAIN}/library/templates/synthetic/spec.yml"
    ]
    assert f"{DOMAIN}/library/model_library: source root absent" in omissions
    assert f"{DOMAIN}/templates: source root absent" in omissions


def test_empty_template_under_populated_category(tmp_path):
    """A populated category cannot conceal an empty sibling template."""
    make_roots(tmp_path)
    write(tmp_path, f"{DOMAIN}/templates/risers/synthetic_scr/base/model.yml")
    (tmp_path / DOMAIN / "templates/risers/synthetic_empty").mkdir(parents=True)
    (tmp_path / DOMAIN / "templates/risers/includes").mkdir()
    entries, omissions = omissions_for(tmp_path)
    assert len(entries) == 1
    category = f"{DOMAIN}/templates/risers"
    assert f"{category}/synthetic_empty: no YAML files" in omissions
    assert not any(item.startswith(f"{category}/synthetic_scr") for item in omissions)
    assert not any(item.startswith(f"{category}:") for item in omissions)
    # Structural folders belong to their owner and are not templates.
    assert not any(item.startswith(f"{category}/includes") for item in omissions)


def test_empty_category_lists_each_template(tmp_path):
    """Each empty template of an empty category receives its own reason."""
    make_roots(tmp_path)
    write(tmp_path, f"{DOMAIN}/templates/components/lines/risers.csv", "a,b\n")
    (tmp_path / DOMAIN / "templates/components/vessels").mkdir()
    (tmp_path / DOMAIN / "templates/include_structure").mkdir()
    _, omissions = omissions_for(tmp_path)
    category = f"{DOMAIN}/templates/components"
    assert f"{category}/lines: no YAML files" in omissions
    assert f"{category}/vessels: no YAML files" in omissions
    assert f"{category}: no YAML files" not in omissions
    assert f"{DOMAIN}/templates/include_structure: no YAML files" in omissions


def assert_page_coverage(root, page):
    """Check owner coverage independently of the generator's directory walk."""
    module = load_module()
    owners = []
    missing = []
    for folder in ("library/model_library", "templates", "library/templates"):
        source = root / DOMAIN / folder
        if not source.exists():
            missing.append(source)
            continue
        for child in sorted(p for p in source.iterdir() if p.is_dir()):
            if folder == "templates" and child.name != "include_structure":
                templates = [
                    p
                    for p in sorted(child.iterdir())
                    if p.is_dir() and p.name not in module.STRUCTURAL_FOLDERS
                ]
                owners.extend(templates or [child])
            else:
                owners.append(child)
    assert owners or missing
    for source in missing:
        name = escape(source.relative_to(root).as_posix())
        assert f"<li>{name}: source root absent</li>" in page, name
    for owner in owners:
        name = escape(owner.relative_to(root).as_posix())
        carded = f"<article><h3>{name}/" in page
        listed = f"<li>{name}: " in page or f"<li>{name}/" in page
        assert carded or listed, name


def test_committed_page_accounts_for_every_owner():
    """Every model folder and template in the tree has a card or a reason."""
    page = PAGE.read_text(encoding="utf-8")
    assert_page_coverage(ROOT, page)
    assert len(page.encode("utf-8")) < 1_000_000


def test_regular_file_at_source_root_is_an_error(tmp_path):
    invalid_root = tmp_path / DOMAIN / "library/model_library"
    invalid_root.parent.mkdir(parents=True)
    invalid_root.touch()
    with pytest.raises(NotADirectoryError) as error:
        omissions_for(tmp_path)
    assert Path(error.value.filename) == invalid_root


@pytest.mark.parametrize(
    "present", ["library/model_library", "templates", "library/templates"]
)
def test_page_coverage_checks_missing_roots_and_remaining_owners(tmp_path, present):
    owner = f"{DOMAIN}/{present}/example"
    (tmp_path / owner).mkdir(parents=True)
    _, omissions = omissions_for(tmp_path)
    page = load_module().render_catalogue([], omissions=omissions)
    assert_page_coverage(tmp_path, page)
    wrong_reason = page.replace("source root absent", "wrong reason")
    with pytest.raises(AssertionError):
        assert_page_coverage(tmp_path, wrong_reason)
    with pytest.raises(AssertionError, match="example"):
        assert_page_coverage(tmp_path, page.replace(owner, "another folder"))


def test_page_coverage_matches_escaped_card_and_omission(tmp_path):
    make_roots(tmp_path)
    category = f"{DOMAIN}/templates/synthetic"
    (tmp_path / category / "oil & gas").mkdir(parents=True)
    write(tmp_path, f"{category}/wind & wave/model.yml")
    entries, omissions = omissions_for(tmp_path)
    page = load_module().render_catalogue(entries, omissions=omissions)
    assert_page_coverage(tmp_path, page)


@pytest.mark.parametrize(
    ("folder", "name"),
    [
        ("library/model_library", "example"),
        ("library/templates", "example"),
        ("templates", "include_structure"),
    ],
)
def test_owner_discovery_does_not_list_single_owner_contents(
    tmp_path, monkeypatch, folder, name
):
    root = tmp_path / folder
    owner = root / name
    (owner / "base").mkdir(parents=True)
    module = load_module()
    iterdir = Path.iterdir

    def list_root_only(path):
        assert path == root, path
        return iterdir(path)

    monkeypatch.setattr(Path, "iterdir", list_root_only)
    assert module.template_owners(root, folder) == [owner]
