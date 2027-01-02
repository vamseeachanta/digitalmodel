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


def enumerated_roots(register):
    """Directories whose modules are enumerated: whole packages, or the listed
    sub-packages of a partly-enumerated package."""
    roots = set()
    for package in register["packages"]:
        if package["status"] == "enumerated":
            roots.add(package["path"])
        elif package["status"] == "partly-enumerated":
            paths = package["enumerated_paths"]
            assert isinstance(paths, list), package
            roots.update(paths)
    return roots


def unlisted_modules(register, markers, root=ROOT):
    """Modules under the enumerated roots that contain a marker but have no row."""
    listed = {row["module"] for row in register["rows"]}
    missing = []
    for sub in sorted(enumerated_roots(register)):
        base = root / sub
        for path in [base] if base.is_file() else sorted(base.rglob("*.py")):
            text = path.read_text(encoding="utf-8")
            if any(marker in text for marker in markers):
                rel = path.relative_to(root).as_posix()
                if rel not in listed:
                    missing.append(rel)
    return missing


def test_header_records_search_and_all_seven_packages(register):
    assert register["search_command"].strip()
    assert {p["path"] for p in register["packages"]} == PACKAGES
    for package in register["packages"]:
        assert package["status"] in {"enumerated", "partly-enumerated", "not-yet-enumerated"}
        assert (ROOT / package["path"]).is_dir()
        if package["status"] == "partly-enumerated":
            assert package["enumerated_paths"], package
            for sub in package["enumerated_paths"]:
                assert sub.startswith(package["path"] + "/"), sub
                # A sub-package, or one module file read on its own.
                assert (ROOT / sub).is_dir() or (
                    sub.endswith(".py") and (ROOT / sub).is_file()), sub
        else:
            assert "enumerated_paths" not in package, package


def test_rows_cite_existing_module_and_line_in_enumerated_package(register):
    enumerated = enumerated_roots(register)
    assert register["rows"]
    modules = [row["module"] for row in register["rows"]]
    assert len(modules) == len(set(modules)), "one row per module"
    for row in register["rows"]:
        path = ROOT / row["module"]
        assert path.is_file(), row["module"]
        assert any(row["module"] == p or row["module"].startswith(p + "/")
                   for p in enumerated), row["module"]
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


def test_openfoam_warm_start_is_enumerated(register):
    assert "src/digitalmodel/solvers/openfoam/warm_start" in enumerated_roots(register)


def test_orcaflex_mooring_tension_iteration_is_enumerated(register):
    """The tension-iteration convergence rule has a row (part of #2122)."""
    sub = "src/digitalmodel/solvers/orcaflex/mooring_tension_iteration"
    assert sub in enumerated_roots(register)
    rows = {row["module"]: row for row in register["rows"]}
    row = rows[sub + "/tension_analyzer.py"]
    assert row["class"] == "shared-operator", row
    assert "def line_converged(" in (ROOT / row["module"]).read_text(encoding="utf-8").splitlines()[row["line"] - 1]


def test_enumerated_packages_list_every_operator_caller(register):
    """A module that calls a shared or limit operator in an enumerated package has a row."""
    assert unlisted_modules(register, (SHARED_IMPORT, "within_limit(")) == []


REFERENCE_MARKERS = ("PASS_BAND", "def relative_error(")


def test_enumerated_packages_list_every_reference_check_module(register):
    """A module that defines a pass band or a relative error against a reference has a row."""
    assert unlisted_modules(register, REFERENCE_MARKERS) == []


@pytest.mark.parametrize("marker", ["PASS_BAND = (0.98, 1.02)\n", "def relative_error(a, b):\n    pass\n"])
def test_reference_check_scan_covers_partly_enumerated_sub_package(tmp_path, marker):
    """A marker in an unrowed module of a listed sub-package is reported (#7059 round 2)."""
    sub = tmp_path / "pkg" / "sub"
    sub.mkdir(parents=True)
    (sub / "unrowed.py").write_text(marker, encoding="utf-8")
    (tmp_path / "pkg" / "outside.py").write_text(marker, encoding="utf-8")
    register = {
        "packages": [
            {"path": "pkg", "status": "partly-enumerated", "enumerated_paths": ["pkg/sub"]}
        ],
        "rows": [],
    }
    assert unlisted_modules(register, REFERENCE_MARKERS, root=tmp_path) == ["pkg/sub/unrowed.py"]


def test_enumerated_paths_must_be_a_list():
    register = {
        "packages": [{"path": "pkg", "status": "partly-enumerated", "enumerated_paths": "pkg/sub"}],
        "rows": [],
    }
    with pytest.raises(AssertionError):
        enumerated_roots(register)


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


@pytest.mark.parametrize(
    "name, cls, marker",
    [
        ("comprehensive_analysis/pretension.py", "shared-operator", "def line_converged("),
        ("comprehensive_analysis/fender_forces.py", "signed-by-design", "within_limit(self.critical_utilization * 100, util)"),
        ("natural_periods.py", "signed-by-design", "validation[dof] = min_val <= period <= max_val"),
    ],
)
def test_orcaflex_mooring_analysis_is_enumerated(register, name, cls, marker):
    """Each mooring_analysis criterion module has a row at its comparison (part of #2122)."""
    sub = "src/digitalmodel/solvers/orcaflex/mooring_analysis"
    assert sub in enumerated_roots(register)
    row = {row["module"]: row for row in register["rows"]}[f"{sub}/{name}"]
    assert row["class"] == cls, row
    assert marker in (ROOT / row["module"]).read_text(encoding="utf-8").splitlines()[row["line"] - 1]


def test_fender_demand_sign_convention(register):
    row = next(r for r in register["rows"] if r["module"].endswith("/fender_forces.py"))
    reason = row["reason"].lower()
    assert "positive compression" in reason
    assert "convert signed" in reason


ORCAFLEX = "src/digitalmodel/solvers/orcaflex"
ORCAFLEX_SMALL_SUB_PACKAGES = (
    "analysis", "browser", "core", "examples_integration", "format_converter",
    "model_generator", "post_process", "preprocess", "semantic_diff", "universal", "utils",
)


def test_orcaflex_small_sub_packages_are_enumerated(register):
    """The small orcaflex sub-packages are enumerated, and the mooring
    convergence count in analysis/comparative.py has a shared-operator row (part of #2122)."""
    roots = enumerated_roots(register)
    for name in ORCAFLEX_SMALL_SUB_PACKAGES:
        assert f"{ORCAFLEX}/{name}" in roots, name
    rows = {row["module"]: row for row in register["rows"]}
    row = rows[f"{ORCAFLEX}/analysis/comparative.py"]
    line = (ROOT / row["module"]).read_text(encoding="utf-8").splitlines()[row["line"] - 1]
    assert "CONVERGED_CRITERION.evaluate(" in line, line

VALIDATION = "src/digitalmodel/solvers/openfoam/validation"
VALIDATION_VERDICT_MODULES = {
    "__init__.py": "def within_tolerance(",
    "cylinder_stats.py": "settled = ",
    "double_body_form_factor.py": "stable = ",
    "floating_body.py": "monotone = all(p2 <= p1 * 1.05",
    "free_surface_closed_form.py": "criterion.evaluate(value, Quantity(_exact(reference), unit))",
    "kcs_step1.py": '"passed": abs(actual - expected) <= bound',
    "maccamy_fuchs.py": "force = Criterion(",
    "referent_free_resistance.py": "if identity_residual <=",
    "ship_resistance.py": '"passed": abs(error) <= SHIP_RESISTANCE_CT_TOLERANCE',
    "sloshing_2d_analysis.py": "result = criterion.evaluate(",
    "wave_excited_body.py": '"rao": bool(abs(rao - 1.0) <= RAO_TOLERANCE)',
    "wave_excited_body_rao.py": "result = criterion.evaluate(value, Quantity(_exact(ref), _RAO_UNIT))",
}


def test_wave_tank_exclusion_identifies_the_input_check():
    source = (ROOT / VALIDATION / "wave_tank.py").read_text().splitlines()
    assert "0.0 < kh < SHALLOW_WATER_KH_LIMIT" in source[157]
    assert "wave_tank.py:158" in REGISTER.read_text()


def test_openfoam_validation_is_enumerated(register):
    """Each validation module that sets a verdict against a limit has a row whose
    line is that comparison (part of #2122)."""
    assert VALIDATION in enumerated_roots(register)
    rows = {row["module"]: row for row in register["rows"]}
    for name, text in VALIDATION_VERDICT_MODULES.items():
        row = rows[f"{VALIDATION}/{name}"]
        line = (ROOT / row["module"]).read_text(encoding="utf-8").splitlines()[row["line"] - 1]
        assert text in line, (row["module"], row["line"], line)


def test_orcaflex_reporting_is_enumerated(register):
    """The report's design-check and mesh verdicts have rows (part of #2122)."""
    sub = "src/digitalmodel/solvers/orcaflex/reporting"
    assert sub in enumerated_roots(register)
    rows = {row["module"]: row for row in register["rows"]}
    expected = {
        "models/design_checks.py": "within_limit(self.uc, 1.0)",
        "models/mesh.py": "< MESH_ADJACENT_RATIO_LIMIT",
        "extractors/aggregator.py": "worst < 3.0",
        "extractors/mesh_extractor.py": "worst_ratio < 3.0",
        "section_builders/utils.py": "within_limit(0.8, uc)",
    }
    for module, comparison in expected.items():
        row = rows[f"{sub}/{module}"]
        line = (ROOT / row["module"]).read_text(encoding="utf-8").splitlines()[row["line"] - 1]
        assert comparison in line, (row, line)

    reason = rows[f"{sub}/models/design_checks.py"]["reason"]
    assert "Either failure gives FAIL" in reason


def test_orcaflex_results_analysis_is_enumerated(register):
    """The results-analysis limit checks have rows; the typical-maximum check
    and the percent-difference band use the shared operator (#8428, #8425)
    (part of #2122)."""
    sub = "src/digitalmodel/solvers/orcaflex/results_analysis"
    assert sub in enumerated_roots(register)
    rows = {row["module"]: row for row in register["rows"]}
    expected = {
        "anomaly_detection.py": ("value < limit.min_value", "signed-by-design"),
        "data_validator.py": ("return Criterion(", "shared-operator"),
        "comparative_analysis.py": ("EQUIVALENCE_CRITERION = Criterion(", "shared-operator"),
    }
    for module, (comparison, cls) in expected.items():
        row = rows[f"{sub}/{module}"]
        line = (ROOT / row["module"]).read_text(encoding="utf-8").splitlines()[row["line"] - 1]
        assert comparison in line, (row, line)
        assert row["class"] == cls, row


def test_orcaflex_modular_generator_is_enumerated(register):
    """The tensioner capacity check and the S-lay Table B checks have rows (part of #2122)."""
    sub = "src/digitalmodel/solvers/orcaflex/modular_generator"
    assert sub in enumerated_roots(register)
    rows = {row["module"]: row for row in register["rows"]}
    expected = {
        "schema/equipment.py": ("self.tension_value > self.capacity_kn", "signed-by-design"),
        "slay_probe.py": ("criterion.evaluate(", "shared-operator"),
    }
    for module, (comparison, cls) in expected.items():
        row = rows[f"{sub}/{module}"]
        line = (ROOT / row["module"]).read_text(encoding="utf-8").splitlines()[row["line"] - 1]
        assert comparison in line, (row, line)
        assert row["class"] == cls, row


def test_calculix_elbow_row_cites_the_drop_comparison(register):
    """The elbow row cites the line that holds its operator, not the line above (#8230)."""
    rows = {row["module"]: row for row in register["rows"]}
    row = rows["src/digitalmodel/solvers/calculix/elbow_response.py"]
    line = (ROOT / row["module"]).read_text(encoding="utf-8").splitlines()[row["line"] - 1]
    assert "mom[-1] < limit" in line, (row["line"], line)


def test_diffraction_solver_is_enumerated_with_no_criterion_rows(register):
    """diffraction/solver extracts solver results and evaluates no criterion (part of #2122).

    Its hits are complex magnitudes (np.abs, abs(rao_value)) and period and heading
    matching (orcawave_data_extraction.py:158, :159, :231, :290), which the header excludes.
    """
    sub = "src/digitalmodel/hydrodynamics/diffraction/solver"
    assert sub in enumerated_roots(register)
    status = {p["path"]: p["status"] for p in register["packages"]}
    assert status["src/digitalmodel/hydrodynamics/diffraction"] == "partly-enumerated"
    assert not [row for row in register["rows"] if row["module"].startswith(sub + "/")]
    assert unlisted_modules(register, (SHARED_IMPORT, "within_limit(") + REFERENCE_MARKERS) == []


def test_orcaflex_modular_input_validation_is_enumerated_with_no_criterion_rows(register):
    """modular_input_validation checks model inputs and evaluates no response criterion.

    Its hits compare model inputs (Hs, Tp, line MBL, buoy and safety-factor values)
    with project data and CALM buoy reference ranges, which the header excludes as
    input validation (part of #2122).
    """
    sub = "src/digitalmodel/solvers/orcaflex/modular_input_validation"
    assert sub in enumerated_roots(register)
    assert not [row for row in register["rows"] if row["module"].startswith(sub + "/")]
    assert unlisted_modules(register, (SHARED_IMPORT, "within_limit(") + REFERENCE_MARKERS) == []
    header = REGISTER.read_text(encoding="utf-8").split("schema_version:")[0]
    excluded = {
        "utils.py": (93, "diff_percent <= tolerance_percent"),
        "config.py": (59, "0 < self.tolerance_percent <= 100"),
        "level_3_physical.py": (680, "abs(mbl_diff) < 5.0"),
    }
    for module, (line, text) in excluded.items():
        assert f"modular_input_validation/{module}:{line}" in " ".join(header.replace("#", "").split()), module
        assert text in (ROOT / sub / module).read_text(encoding="utf-8").splitlines()[line - 1], module


OPENFOAM_TOP_LEVEL_ROWS = {
    "src/digitalmodel/solvers/openfoam/ladder_mesh_gate.py": ("signed-by-design", "passed = record.severe_faces <= limit"),
    "src/digitalmodel/solvers/openfoam/vent_runup.py": ("shared-operator", 'statuses = {criterion.evaluate(Quantity(_exact(v), "m3"), reference).status'),
    "src/digitalmodel/solvers/openfoam/phase_volume_gate.py": ("shared-operator", "passed = checks[i_max].status == PASS"),
    "src/digitalmodel/solvers/openfoam/convergence_guard.py": ("shared-operator", 'if check.status == "FAIL":'),
    "src/digitalmodel/solvers/openfoam/heat_run_monitor.py": ("shared-operator", "results = [criterion.evaluate(Quantity(out, _TERM_UNIT), Quantity(inc, _TERM_UNIT))"),
}


def test_openfoam_top_level_gate_modules_have_rows(register):
    """Five top-level openfoam gate modules are listed at their verdict line (part of #6960)."""
    assert set(OPENFOAM_TOP_LEVEL_ROWS) <= enumerated_roots(register)
    rows = {row["module"]: row for row in register["rows"]}
    for module, (cls, text) in OPENFOAM_TOP_LEVEL_ROWS.items():
        row = rows[module]
        assert row["class"] == cls, row
        line = (ROOT / module).read_text(encoding="utf-8").splitlines()[row["line"] - 1]
        assert text in line, (module, line)


OPENFOAM_READ_ROWS = {
    "src/digitalmodel/solvers/openfoam/near_wall_acceptance.py": (
        "signed-by-design", "y_pass = (lower <= Fraction(str(measurement.y_plus_min))"),
    "src/digitalmodel/solvers/openfoam/convergence_audit.py": (
        "shared-operator", "return ASYMPTOTE_AGREEMENT.evaluate(_force(aitken_total), _force(fit_total))"),
}


def test_openfoam_near_wall_and_audit_modules_have_rows(register):
    """Two more top-level openfoam modules are listed at their verdict line (part of #6960)."""
    assert set(OPENFOAM_READ_ROWS) <= enumerated_roots(register)
    rows = {row["module"]: row for row in register["rows"]}
    for module, (cls, text) in OPENFOAM_READ_ROWS.items():
        row = rows[module]
        assert row["class"] == cls, row
        line = (ROOT / module).read_text(encoding="utf-8").splitlines()[row["line"] - 1]
        assert text in line, (module, line)


def test_openfoam_warm_start_admissibility_is_a_shared_operator_row(register):
    """admissibility.py's A1, A6 and A7 comparisons use the shared relative_error (#7056)."""
    module = "src/digitalmodel/solvers/openfoam/warm_start/admissibility.py"
    row = {row["module"]: row for row in register["rows"]}[module]
    assert row["class"] == "shared-operator" and "follow_up" not in row, row
    lines = (ROOT / module).read_text(encoding="utf-8").splitlines()
    assert "return FIT_CYCLE_AGREEMENT.evaluate(" in lines[row["line"] - 1]
    assert "speed_hop_criterion(hop, max_du).evaluate(" in lines[96 - 1]
    assert "return CELL_COUNT_MATCH.evaluate(" in lines[102 - 1]
    text = "\n".join(lines)
    for local in ("max(abs(cycle), 1e-9)", "abs(u2-u1)/u1", "/ target_cells <= .10"):
        assert local not in text, local


def test_openfoam_grid_convergence_is_read_with_no_row(register):
    """grid_convergence.py reports a two-window drift and sets no verdict (part of #6960)."""
    module = "src/digitalmodel/solvers/openfoam/grid_convergence.py"
    assert module in enumerated_roots(register)
    assert module not in {row["module"] for row in register["rows"]}


def test_openfoam_force_cycle_average_is_a_shared_operator_row(register):
    """force_cycle_average.py's settling agreement uses the shared relative_error (#9032)."""
    module = "src/digitalmodel/solvers/openfoam/force_cycle_average.py"
    assert module in enumerated_roots(register)
    row = {row["module"]: row for row in register["rows"]}[module]
    assert row["class"] == "shared-operator" and "follow_up" not in row, row
    lines = (ROOT / module).read_text(encoding="utf-8").splitlines()
    line = lines[row["line"] - 1]
    assert "return SETTLING_AGREEMENT.evaluate(" in line, line
    assert "cycle_change_pct\"] = float(abs(" in lines[334 - 1], "cycle power gate moved"


OPENFOAM_READ_NO_ROW = {
    "src/digitalmodel/solvers/openfoam/domain_builder.py": "geo_depth = abs(bb_min[2])",
    "src/digitalmodel/solvers/openfoam/hull_placement.py": "if short_lo <= tol and short_hi <= tol:",
    "src/digitalmodel/solvers/openfoam/partial_fill.py": "adjusted = abs(snapped_level - fill_level) > 1e-9",
    "src/digitalmodel/solvers/openfoam/results_models.py": "return float(np.max(np.abs(self.total_fx)))",
}


def test_openfoam_modules_read_with_no_row(register):
    """Four more top-level openfoam modules are read and set no response verdict (part of #6960)."""
    listed = {row["module"] for row in register["rows"]}
    header = " ".join(REGISTER.read_text(encoding="utf-8").split("schema_version:")[0]
                      .replace("#", "").split())
    for module, text in OPENFOAM_READ_NO_ROW.items():
        assert module in enumerated_roots(register), module
        assert module not in listed, module
        assert module.rsplit("/", 1)[1] in header, module
        assert text in (ROOT / module).read_text(encoding="utf-8"), module


def test_warm_start_alpha_volume_row_cites_the_shared_criterion(register):
    """The A8 mapped alpha mass row cites ALPHA_VOLUME_MATCH, a shared operator (#7057)."""
    rows = {row["module"]: row for row in register["rows"]}
    row = rows["src/digitalmodel/solvers/openfoam/warm_start/fields.py"]
    lines = (ROOT / row["module"]).read_text(encoding="utf-8").splitlines()
    assert "ALPHA_VOLUME_MATCH = Criterion(" in lines[row["line"] - 1], (row, lines[row["line"] - 1])
    assert "alpha_volume_match(volume, expected_volume)" in "\n".join(lines)
    assert row["class"] == "shared-operator", row
