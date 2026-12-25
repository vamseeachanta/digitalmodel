"""Register of shared criterion-operator coverage across solver adapters (#6960).

The register is `docs/standards/analysis-criteria-operator-coverage.yml`.
"""

from __future__ import annotations

from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
REGISTER = ROOT / "docs" / "standards" / "analysis-criteria-operator-coverage.yml"
PACKAGES = {
    "src/digitalmodel/ansys",
    "src/digitalmodel/solvers/ghs",
    "src/digitalmodel/solvers/orcaflex",
    "src/digitalmodel/solvers/orcawave",
    "src/digitalmodel/hydrodynamics/diffraction",
    "src/digitalmodel/solvers/openfoam",
    "src/digitalmodel/solvers/calculix",
}
CLASSES = {"shared-operator", "signed-by-design", "gap"}
SHARED_IMPORT = "digitalmodel.infrastructure.analysis_criteria"


@pytest.fixture(scope="module")
def register():
    return yaml.safe_load(REGISTER.read_text(encoding="utf-8"))


def test_header_records_search_and_all_seven_packages(register):
    assert register["search_command"].strip()
    assert {p["path"] for p in register["packages"]} == PACKAGES
    for package in register["packages"]:
        assert package["status"] in {"enumerated", "not-yet-enumerated"}
        assert (ROOT / package["path"]).is_dir()


def test_rows_cite_existing_module_and_line_in_enumerated_package(register):
    enumerated = {p["path"] for p in register["packages"] if p["status"] == "enumerated"}
    assert register["rows"]
    modules = [row["module"] for row in register["rows"]]
    assert len(modules) == len(set(modules)), "one row per module"
    for row in register["rows"]:
        path = ROOT / row["module"]
        assert path.is_file(), row["module"]
        assert any(row["module"].startswith(p + "/") for p in enumerated), row["module"]
        n_lines = len(path.read_text(encoding="utf-8").splitlines())
        assert isinstance(row["line"], int) and 1 <= row["line"] <= n_lines, row
        assert row["operator"].strip()


def test_row_class_carries_its_reason_or_follow_up(register):
    for row in register["rows"]:
        assert row["class"] in CLASSES, row
        if row["class"] == "signed-by-design":
            assert row.get("reason", "").strip(), row
        if row["class"] == "gap":
            assert isinstance(row.get("follow_up"), int) and row["follow_up"] > 0, row


def test_shared_operator_rows_import_the_shared_module(register):
    for row in register["rows"]:
        if row["class"] == "shared-operator":
            assert SHARED_IMPORT in (ROOT / row["module"]).read_text(encoding="utf-8"), row


def test_ansys_package_is_enumerated(register):
    status = {p["path"]: p["status"] for p in register["packages"]}
    assert status["src/digitalmodel/ansys"] == "enumerated"


def test_enumerated_packages_list_every_operator_caller(register):
    """A module that calls a shared or limit operator in an enumerated package has a row."""
    listed = {row["module"] for row in register["rows"]}
    for package in register["packages"]:
        if package["status"] != "enumerated":
            continue
        for path in sorted((ROOT / package["path"]).rglob("*.py")):
            text = path.read_text(encoding="utf-8")
            if SHARED_IMPORT in text or "within_limit(" in text:
                assert path.relative_to(ROOT).as_posix() in listed, path


def test_enumerated_packages_list_every_reference_check_module(register):
    """A module that defines a pass band or a relative error against a reference has a row."""
    listed = {row["module"] for row in register["rows"]}
    for package in register["packages"]:
        if package["status"] != "enumerated":
            continue
        for path in sorted((ROOT / package["path"]).rglob("*.py")):
            text = path.read_text(encoding="utf-8")
            if "PASS_BAND" in text or "def relative_error(" in text:
                assert path.relative_to(ROOT).as_posix() in listed, path


def test_gap_rows_do_not_delegate_to_a_shared_operator(register):
    """A gap row's module neither imports the shared module nor a listed shared-operator module."""
    shared_modules = {
        row["module"].removeprefix("src/").removesuffix(".py").replace("/", ".")
        for row in register["rows"]
        if row["class"] == "shared-operator"
    }
    for row in register["rows"]:
        if row["class"] != "gap":
            continue
        text = (ROOT / row["module"]).read_text(encoding="utf-8")
        assert SHARED_IMPORT not in text, row
        for dotted in shared_modules:
            package, _, name = dotted.rpartition(".")
            assert dotted not in text and f"from {package} import {name}" not in text, (row, dotted)
