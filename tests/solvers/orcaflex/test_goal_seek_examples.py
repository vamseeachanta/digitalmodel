from pathlib import Path

import pytest


ROOT = Path(__file__).resolve().parents[3]
GUIDE = ROOT / "docs/domains/orcaflex/support/optimization/goal_seek.md"


@pytest.mark.parametrize(
    ("script", "package", "directory", "model"),
    [
        (
            "FinalRollerClearance.py",
            "Python-Automation-2018.zip",
            "4. Stinger tip clearance",
            "E01 Explicit Geometry Stinger.dat",
        ),
        ("TowedFish.py", "Python-automation-2013.zip", "3. Optimisation", "Towed Fish.dat"),
    ],
)
def test_goal_seek_example_setup(script, package, directory, model):
    paragraphs = GUIDE.read_text(encoding="utf-8").split("\n\n")
    instructions = next((p for p in paragraphs if f"`{script}`" in p), "")
    assert f"(https://www.orcina.com/wp-content/uploads/ugm/{package})" in instructions
    assert f"`{directory}`" in instructions
    assert f"`{model}`" in instructions
    example = ROOT / "scripts/python/digitalmodel/analysis" / script
    assert f"OrcFxAPI.Model('{model}')" in example.read_text(encoding="utf-8")
