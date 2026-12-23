"""Check four independent winch connections through a generic round trip (#498)."""
from pathlib import Path

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.extractor import GeneratedModelExtractor
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from scripts.semantic_validate import load_modular, validate

MOORING = (Path(__file__).resolve().parents[5]
           / "docs/domains/orcaflex/examples/modular/typed/mooring_spread_catenary/spec.yml")


def test_each_winch_keeps_its_own_leg_fairlead_and_stage_tension(tmp_path):
    generator = ModularModelGenerator(MOORING)
    legs = generator.spec.mooring.lines
    # Distinct synthetic commands expose reordered winches or copied tensions.
    for i, leg in enumerate(legs):
        leg.pretension += i
    generator.generate(tmp_path / "first")
    model = load_modular(tmp_path / "first")
    vessel, = model["Vessels"]
    lines = {line["Name"]: line for line in model["Lines"]}
    winches = {winch["Name"]: winch for winch in model["Winches"]}
    assert len(lines) == len(winches) == len(legs) == 4
    for i, leg in enumerate(legs):
        line = lines[leg.name]
        assert line["EndBConnection"] == "Free"
        assert [line["EndB" + axis] for axis in "XYZ"] == leg.line_end_position
        winch = winches["Winch_" + leg.name]
        points = next(v for k, v in winch.items() if k.startswith("Connection,"))
        assert points == [
            [vessel["Name"], *leg.fairlead.position], [leg.name, 0, 0, 0, "End B"],
        ]
        assert winch["StageMode, StageValue"] == [
            ["Specified tension", 500 + i]
        ] * (len(model["General"]["StageDuration"]) + 1)

    recovered = GeneratedModelExtractor(tmp_path / "first/master.yml").extract()
    spec = ProjectInputSpec.model_validate(recovered)
    assert spec.is_generic()
    ModularModelGenerator.from_spec(spec).generate(tmp_path / "second")
    rebuilt = load_modular(tmp_path / "second")
    assert set(rebuilt) == set(model)
    assert not [s for s in validate(model, rebuilt) if s.has_diffs]
