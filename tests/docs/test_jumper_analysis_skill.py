"""Exercise the preparation example and its source-bound jumper library claims.

Expected quantities are read directly from native YAML, independently of the
converter. No native solver is imported or probed.
"""

from __future__ import annotations

import os
import re
import subprocess
import sys
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SKILL = ROOT / ".claude/skills/orcaflex-jumper-analysis/SKILL.md"
LIBRARY = ROOT / "docs/domains/orcaflex/jumper"


def load(path):
    """Read source fields without the conversion code under test."""
    loader = getattr(yaml, "CSafeLoader", yaml.SafeLoader)
    return yaml.load(path.read_bytes(), Loader=loader)


def test_skill_metadata_and_sources():
    """Every group reference resolves to a source that readers can inspect."""
    text = SKILL.read_text()
    frontmatter = yaml.safe_load(text.split("---", 2)[1])
    assert frontmatter["name"] == "orcaflex-jumper-analysis"
    assert frontmatter["description"]
    for group in ("manifold_to_plet", "plet_to_plem", "sut_mm", "sut_mm/resonance"):
        assert f"{group}/spec.yml" in text
        assert (LIBRARY / group / "spec.yml").is_file()
    references = re.findall(
        r"`((?:manifold_to_plet|plet_to_plem|sut_mm)/[^`]+\.yml)`", text
    )
    assert references
    assert all((LIBRARY / path).is_file() for path in references)


@pytest.mark.parametrize("group", ["manifold_to_plet", "plet_to_plem"])
def test_rigid_jumper_configuration_and_environment(group):
    """Source: each group's native DZ_AHCoff.yml and SZ.yml, OrcaFlex exports.

    JumperLine explicitly selects curvature and nonzero prebends; both ends
    are free during lifting. DZ: regular H=2 m, T=8 s, depth=1996 m.
    SZ: JONSWAP Hs=1.5 m, Tz=8 s. These are inputs, not acceptance limits.
    """
    deep = load(LIBRARY / group / "monolithic/DZ_AHCoff.yml")
    splash = load(LIBRARY / group / "monolithic/SZ.yml")
    jumper = next(line for line in deep["Lines"] if line["Name"] == "JumperLine")
    assert jumper["PreBendSpecifiedBy"] == "Curvature"
    sections = next(v for k, v in jumper.items() if k.startswith("LineType, Length,"))
    assert any(row[3] or row[4] for row in sections)
    connections = next(
        v for k, v in jumper.items() if k.startswith("Connection, ConnectionX,")
    )
    assert [row[0] for row in connections] == ["Free", "Free"]
    env = deep["Environment"]
    assert env["SeabedOriginDepth"] == 1996
    wave = env["WaveTrains"][0]
    assert (wave["WaveType"], wave["WaveHeight"], wave["WavePeriod"]) == (
        "Dean stream",
        2,
        8,
    )
    wave = splash["Environment"]["WaveTrains"][0]
    assert (wave["WaveType"], wave["WaveHs"], wave["WaveTz"]) == ("JONSWAP", 1.5, 8)


def test_seed_cases_and_incomplete_spec():
    """Source: sut_mm seed overrides and spec.yml, native YAML inventory.

    Hand count: two Hs sets times twenty explicit seeds gives forty overrides.
    WaveTp=9 s and direction=165 degrees are fields inside each override.
    """
    cases = sorted((LIBRARY / "sut_mm/monolithic").glob("*_Seed_*.yml"))
    assert len(cases) == 2 * 20
    heights = []
    for path in cases:
        data = load(path)
        assert data["BaseFile"] == "SZ.dat"
        env = data["Environment"]
        assert env["WaveTp"] == 9
        assert env["WaveDirection"] == 165
        heights.append(env["WaveHs"])
    assert heights.count(2.25) == heights.count(2.5) == 20
    spec = load(LIBRARY / "sut_mm/spec.yml")
    assert spec["generic"] == {}
    assert spec["environment"]["water"]["depth"] == 100
    assert (
        load(LIBRARY / "sut_mm/monolithic/SZ.yml")["Environment"]["SeabedOriginDepth"]
        == 2000
    )


def test_resonance_sweep_is_suspension_depth():
    """Source: resonance/monolithic/SUT_DZ_30deg_{200,1990}m.yml.

    Endpoints set body InitialZ=-200 and -1990 m; WaterDepth is absent, so the
    sweep varies suspension position rather than declaring new water depths.
    The properties file references a binary base, which is absent here.
    """
    folder = LIBRARY / "sut_mm/resonance/monolithic"
    for depth in (200, 1990):
        data = load(folder / f"SUT_DZ_30deg_{depth}m.yml")
        assert data["6DBuoys"]["SUT_DZ_30deg"]["InitialZ"] == -depth
        assert "WaterDepth" not in data.get("Environment", {})
    props = load(folder / "SUT_MM_DZ_30deg_properties.yml")
    assert not (folder / props["BaseFile"]).exists()
    assert load(LIBRARY / "sut_mm/resonance/spec.yml")["generic"].get("lines", []) == []


def test_worked_example(tmp_path):
    """Run the exact Python block in the skill, including both CLI conversions.

    Independent expected inputs: plet_to_plem/spec.yml declares depth=1996 m,
    wave H=2 m, T=8 s and stages [10,10,1] s. Its native DZ_AHCoff.yml has the
    same values. The named SZ.yml supplies comparison Hs=1.5 m, used only as
    a procedural regular-wave height input, without changing wave theory.
    Hand calculation: sum of the three stage durations = 10+10+1 = 21 s.
    """
    text = SKILL.read_text()
    blocks = re.findall(r"```python\n(.*?)\n```", text, flags=re.DOTALL)
    assert len(blocks) == 1
    # Every Python child inherits a tripwire against native binding imports.
    (tmp_path / "sitecustomize.py").write_text(
        "import sys\n"
        "def guard(event, args):\n"
        "    if event == 'import' and args[0].split('.')[0] == 'OrcFxAPI':\n"
        "        raise AssertionError('Native solver import is outside this example')\n"
        "sys.addaudithook(guard)\n"
    )
    env = dict(
        os.environ,
        OUTPUT_DIR=str(tmp_path),
        PYTHONPATH=os.pathsep.join((str(tmp_path), str(ROOT / "src"))),
    )
    run = subprocess.run(
        [sys.executable, "-c", blocks[0]],
        cwd=ROOT,
        env=env,
        capture_output=True,
        text=True,
        check=False,
    )
    assert run.returncode == 0, run.stderr + run.stdout
    assert "Preparation complete" in run.stdout
    # Rigging shapes are logged as starting guesses (#6574), not suppressed;
    # JumperLine (native table 74.98 m against 74.99 m of sections) passes.
    assert "(named starting guess; native statics decides)" in run.stderr
    for line in ("Cranewire#1", "Sling#4", "Connector2"):
        assert f"Line '{line}': arc length FAIL" in run.stderr
    assert "'JumperLine'" not in run.stderr
    for case, height in (("baseline", 2), ("height_case", 1.5)):
        out = tmp_path / case
        assert (out / "modular/master.yml").is_file()
        merged = load(out / "model.yml")
        wave = merged["Environment"]["WaveTrains"][0]
        assert wave["WaveHeight"] == height
        assert wave["WavePeriod"] == 8
        assert wave["WaveType"] == "Dean stream"
        assert merged["Environment"]["SeabedOriginDepth"] == 1996
        assert sum(merged["General"]["StageDuration"]) == 21
        assert any(line["Name"] == "JumperLine" for line in merged["Lines"])
    single = load(tmp_path / "named_model/includes/03_environment.yml")
    assert single["Environment"]["WaveTrains"][0]["WaveHeight"] == 2
