# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Solver-free checks that every catalogue owner has a card or an omission."""

import importlib.util
from pathlib import Path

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


def test_committed_page_accounts_for_every_owner():
    """Every model folder and template in the tree has a card or a reason."""
    page = PAGE.read_text(encoding="utf-8")
    module = load_module()
    owners = []
    for folder in ("library/model_library", "library/templates"):
        owners += sorted(p for p in (ROOT / DOMAIN / folder).iterdir() if p.is_dir())
    templates = ROOT / DOMAIN / "templates"
    for category in sorted(p for p in templates.iterdir() if p.is_dir()):
        children = [
            child
            for child in sorted(category.iterdir())
            if child.is_dir() and child.name not in module.STRUCTURAL_FOLDERS
        ]
        if category.name == "include_structure" or not children:
            owners.append(category)
        else:
            owners += children
    assert owners
    for owner in owners:
        name = owner.relative_to(ROOT).as_posix()
        carded = f"<article><h3>{name}/" in page
        listed = f"<li>{name}: " in page or f"<li>{name}/" in page
        assert carded or listed, name
    assert len(page.encode("utf-8")) < 1_000_000
