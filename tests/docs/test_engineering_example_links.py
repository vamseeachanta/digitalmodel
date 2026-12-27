"""Regression checks for worked examples and module notes."""

from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "src" / "digitalmodel"


def test_signal_readme_points_to_executable_filter_example():
    readme = (SRC / "signal_processing/signal_analysis/README.md").read_text(encoding="utf-8")
    assert "basic_usage.py" not in readme
    assert "test_filtering_workflow" in readme
    path = ROOT / "tests/signal_processing/signal_analysis/test_signal_integration.py"
    assert "def test_filtering_workflow(" in path.read_text(encoding="utf-8")


def test_volume_checks_link_the_invalid_input_sweep():
    pack = (SRC / "reservoir/docs/agent-pack.md").read_text(encoding="utf-8")
    for row in ("S14", "S15"):
        line = next(line for line in pack.splitlines() if line.startswith(f"| {row} |"))
        assert "test_input_sweep_5364_rest.py" in line


def test_production_notes_reflect_cost_checks_and_interest_scaling():
    pack = (SRC / "production_engineering/docs/agent-pack.md").read_text(encoding="utf-8")
    assert "lack working-interest scaling" not in pack
    assert "NaN passes comparison-only tests" not in pack
    assert "incremental decline not checked" not in pack
    assert "Finite values/integer horizon not generally checked" not in pack


def test_legacy_ffs_comparison_names_the_implementation():
    doc = (ROOT / "docs/domains/asset-integrity/ffs-architecture.md").read_text(encoding="utf-8")
    style = next(line for line in doc.splitlines() if line.startswith("| Style |"))
    assert "API579_components" in style
