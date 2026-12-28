"""Cross-check R5 against source and test definitions without importing solvers."""

import ast
import re
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
AUDIT = ROOT / "docs/field-development/offshore-hydrodynamics-coverage-audit.md"
CORE = {
    "orcawave/rao_processing.py",
    "orcawave/motion_statistics.py",
    "orcawave/hydro_coefficients.py",
    "orcawave/wave_spectrum.py",
    "orcawave/vessel_database.py",
    "naval_architecture/seakeeping.py",
    "naval_architecture/hull_form.py",
    "orcaflex/installation_analysis.py",
    "orcaflex/viv_screening.py",
    "hydrodynamics/seakeeping.py",
    "hydrodynamics/wave_spectra.py",
}
# Primary suites used for the static name count. All others mirror the source.
DIRECT = {
    "hydrodynamics/seakeeping.py": [
        "hydrodynamics/test_seakeeping.py",
        "hydrodynamics/test_seakeeping_closed_form.py",
        "hydrodynamics/test_seakeeping_analysis.py",
    ],
    "hydrodynamics/wave_spectra.py": [
        "marine_ops/marine_engineering/test_wave_spectra.py",
        "unit/hydrodynamics/test_wave_spectra_extended.py",
        "unit/hydrodynamics/test_wave_spectra_tail.py",
    ],
    "hydrodynamics/capytaine/solver.py": [
        "hydrodynamics/capytaine/test_result_coordinates.py",
        "hydrodynamics/capytaine/test_solver_compatibility.py",
        "hydrodynamics/capytaine/test_solver_smoke.py",
    ],
    "hydrodynamics/capytaine/rao.py": [
        "hydrodynamics/capytaine/test_rao_manual_input_contract.py",
        "hydrodynamics/capytaine/test_rao_manual_sign.py",
    ],
    "hydrodynamics/diffraction/solver/orcawave_data_extraction.py": [
        "hydrodynamics/diffraction/test_solver_orcawave_data_extraction.py",
    ],
    "vessel_seakeeping/workflow.py": [
        "reporting/test_seakeeping_report_contract.py",
        "reporting/test_vessel_seakeeping_module_report.py",
    ],
}


@pytest.fixture(scope="module")
def audit():
    return AUDIT.read_text(encoding="utf-8")


def test_inventory_and_evidence(audit):
    for section in (
        "Rubric", "Coverage table", "Per-module review",
        "Integration diagram", "Ranked gap list", "Limitations",
    ):
        assert f"## {section}\n" in audit
    diagram = audit.split("```mermaid\n")[1].split("```")[0]
    for path in CORE:
        assert f"### `{path}`" in audit
        assert path in diagram
    roots = ("src/", "tests/", "docs/", "examples/", "benchmarks/")
    for path in re.findall(r"`([\w.-]+/[\w./-]*)`", audit):
        base = ROOT if path.startswith(roots) else ROOT / "src/digitalmodel"
        assert (base / path).exists(), path
    for link in re.findall(r"\]\((\.\./[^)#]+)", audit):
        assert (AUDIT.parent / link).is_file(), link


def test_ranked_gaps(audit):
    gaps = audit.split("## Ranked gap list\n")[1].split("\n## ")[0]
    entries = re.findall(r"^\d+\. .*", gaps, re.M)
    assert entries
    for rank, entry in enumerate(entries, 1):
        assert re.match(rf"{rank}\. \*\*P[0-2]\b.*`[^`]+\.py`", entry), entry


def fraction(hits, total):
    return f"{hits}/{total} ({100 * hits / total:.1f}%)"


def parse(path):
    return ast.parse(path.read_text(encoding="utf-8"), filename=str(path))


def test_coverage_table(audit):
    seen = set()
    for line in audit.splitlines():
        if not line.startswith("| ") or ".py` |" not in line:
            continue
        _, module, refs, direct, names, cases, statements, branches, status = (
            cell.strip() for cell in line.strip("|").split("|")
        )
        path = module.strip("`")
        assert path not in seen
        seen.add(path)
        source = ROOT / "src/digitalmodel" / path
        public = {
            n.name for n in parse(source).body
            if isinstance(n, (ast.FunctionDef, ast.ClassDef, ast.AsyncFunctionDef))
            and not n.name.startswith("_")
        }
        if path in CORE:
            review = audit.split(f"### `{path}`")[1].split("\n### ")[0]
            assert public <= set(re.findall(r"\w+", review)), path
        files = DIRECT.get(path, [Path(path).with_name("test_" + source.name)])
        nodes = [
            n for file in files
            for n in ast.walk(parse(ROOT / "tests" / file))
        ]
        definitions = sum(
            isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef))
            and n.name.startswith("test_") for n in nodes
        )
        used = {n.id for n in nodes if isinstance(n, ast.Name)}
        used.update(n.attr for n in nodes if isinstance(n, ast.Attribute))
        assert direct == f"{len(files)}/{definitions}", path
        assert names == fraction(len(public & used), len(public)), path
        assert refs and "compliant" not in refs.lower()
        assert status in {"STRONG", "PARTIAL"} and int(cases) > 0
        if status == "STRONG":
            assert len(public & used) >= 0.8 * len(public)
        for metric in (statements, branches):
            hit, total = map(int, metric.split()[0].split("/"))
            assert 0 <= hit <= total and metric == fraction(hit, total), path
    assert CORE <= seen
    assert re.search(r"^\| .+ \| — \| .+ \| GAP \|$", audit, re.M)
