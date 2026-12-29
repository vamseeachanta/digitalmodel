"""Check skill discovery and the public unit-box example without a solver."""

import shlex
from pathlib import Path

import yaml
from click.testing import CliRunner

from digitalmodel.hydrodynamics.diffraction.cli import cli
from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
    AQWAInputParser,
    OrcaWaveInputParser,
)

ROOT = Path(__file__).resolve().parents[3]
SKILLS = ROOT / ".claude/skills"
NAME = "diffraction-spec-converter"
GUIDE = SKILLS / "eng" / NAME / "SKILL.md"


def test_converter_discovery():
    entry = (SKILLS / NAME / "SKILL.md").read_text(encoding="utf-8")
    guide = GUIDE.read_text(encoding="utf-8")
    metadata = yaml.safe_load(guide.split("---", 2)[1])
    assert metadata["name"] == NAME
    assert metadata["description"]
    assert yaml.safe_load(entry.split("---", 2)[1]) == metadata
    link = GUIDE.relative_to(SKILLS).as_posix()
    assert f"](../{link})" in entry
    assert f"]({link})" in (SKILLS / "README.md").read_text(encoding="utf-8")


def test_unit_box_skill_example(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    runner = CliRunner()
    guide = GUIDE.read_text(encoding="utf-8")
    commands = guide.split("```sh\n", 1)[1].split("```", 1)[0].splitlines()
    for command in commands:
        executable, action, spec, *options = shlex.split(command)
        assert executable == "diffraction"
        result = runner.invoke(cli, [action, str(ROOT / spec), *options])
        assert result.exit_code == 0, result.output

    for parser, source in (
        (AQWAInputParser(), Path("decks/aqwa/canonical_example.dat")),
        (OrcaWaveInputParser(), Path("decks/orcawave/UnitBoxRAO.yml")),
    ):
        candidate = source.with_name("imported.yml")
        parser.parse(source).to_yaml(candidate)
        recovered = DiffractionSpec.from_yaml(candidate)
        # From unit_box_rao/spec.yml. Ixx = mass * radius of gyration squared.
        assert recovered.vessel.inertia.mass == 1025
        assert recovered.vessel.inertia.inertia_tensor["Ixx"] == 164  # 1025 × 0.4²
        assert recovered.environment.water_depth == 100
        # The AQWA deck contains the full signed expansion.
        expected = [-180, -90, 0, 90, 180] if source.suffix == ".dat" else [0, 90, 180]
        assert recovered.wave_headings.values == expected
