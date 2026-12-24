"""CLI tests for diffraction inverse resolver."""

from __future__ import annotations

from pathlib import Path

import pytest
import yaml
from click.testing import CliRunner

from digitalmodel.hydrodynamics.diffraction.cli import cli
from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec


def test_resolve_cli_writes_spec_and_prints_assumptions(tmp_path: Path) -> None:
    mesh = tmp_path / "box.gdf"
    mesh.write_text(
        "\n".join(
            [
                "0 0 -2",
                "10 0 -2",
                "10 4 -2",
                "0 4 -2",
                "0 0 0",
                "10 0 0",
            ]
        ),
        encoding="utf-8",
    )
    out = tmp_path / "resolved.yml"

    result = CliRunner().invoke(
        cli,
        [
            "resolve",
            "--estimate-inertia",
            "--outcome",
            "ship_raos",
            "--mesh",
            str(mesh),
            "--water-depth",
            "50",
            "--out",
            str(out),
        ],
    )

    assert result.exit_code == 0, result.output
    assert out.exists()
    spec = DiffractionSpec.from_yaml(out)
    assert spec.vessel.geometry.mesh_file == str(mesh)
    assert "Assumptions:" in result.output
    assert "vessel.inertia.mass" in result.output
    assert "[UNCITED ESTIMATE]" in result.output
    assert "uncited-estimate:vessel.inertia" in spec.metadata.tags


def _resolve(tmp_path, *extra):
    return CliRunner().invoke(cli, [
        "resolve", "--mesh", "box.gdf", "--outcome", "ship_raos",
        "--water-depth", "50", "--out", str(tmp_path / "spec.yml"), *extra,
    ])


def test_missing_inertia_names_the_required_options(tmp_path):
    result = _resolve(tmp_path, "--displacement", "82")
    assert result.exit_code == 1
    assert not (tmp_path / "spec.yml").exists()
    for flag in ("--mass", "--cog", "--radii-of-gyration", "--estimate-inertia"):
        assert flag in result.output


def test_partial_template_sets_inertia_and_grids(tmp_path):
    template = tmp_path / "partial.yml"
    template.write_text(yaml.safe_dump({
        "vessel": {"inertia": {"mass": 82000, "centre_of_gravity": [5, 0, -1],
                               "radii_of_gyration": [1.291, 2.944, 3.109]}},
        "frequencies": {"input_type": "frequency", "values": [0.5, 1.]},
        "wave_headings": {"values": [0, 90]},
    }))
    result = _resolve(tmp_path, "--template", str(template))
    assert result.exit_code == 0, result.output
    spec = DiffractionSpec.from_yaml(tmp_path / "spec.yml")
    assert spec.frequencies.values == [0.5, 1.]
    assert spec.wave_headings.values == [0, 90]
    assert spec.vessel.inertia.mass == 82000
    assert "frequencies.range" not in result.output
    assert "wave_headings.range" not in result.output


@pytest.mark.parametrize("text, error", [
    ("vessel: {inertia: {mass: 100}}", "vessel.inertia.mass"),
    ("vessel: {geometry: {mesh_file: other.gdf}}", "mesh_file"),
    ("environment: {water_depth: 30}", "water_depth"),
    ("[]", "mapping"),
])
def test_conflicting_template_writes_nothing(tmp_path, text, error):
    template = tmp_path / "template.yml"
    template.write_text(text)
    result = _resolve(tmp_path, "--template", str(template), "--mass", "82000")
    assert result.exit_code == 1
    assert error in result.output
    assert not (tmp_path / "spec.yml").exists()


def test_resolve_help_names_inputs():
    help_text = " ".join(CliRunner().invoke(cli, ["resolve", "--help"]).output.split())
    for term in ("--mass", "centre of gravity", "radii of gyration", "water depth",
                 "--template", "--estimate-inertia", "rad/s"):
        assert term in help_text
