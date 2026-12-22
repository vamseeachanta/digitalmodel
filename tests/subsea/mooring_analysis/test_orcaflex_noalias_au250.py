"""The mooring OrcaFlex writer emits no YAML anchors or aliases (assetutilities#250).

Oracle: the YAML 1.1 serialisation rule that a plain ``yaml.Dumper`` writes an
object referenced twice as ``&id001`` / ``*id001``; the OrcaFlex reader rejects
both, so the written file must repeat the object in full.
"""

from dataclasses import replace

import yaml

from digitalmodel.subsea.mooring_analysis.models import (
    CHAIN_R3_84MM,
    WIRE_76MM,
    AnchorProperties,
    MooringLine,
    MooringSystem,
    MooringType,
    VesselParticulars,
)
from digitalmodel.subsea.mooring_analysis.orcaflex_generator import OrcaFlexModelGenerator


def _system():
    vessel = VesselParticulars(
        vessel_type="fpso", length=250.0, beam=42.0, draft=16.0,
        displacement=120000.0, windage_area=5000.0,
    )
    lines = [
        MooringLine(
            line_id=f"ML{i + 1}",
            segments=[replace(seg, length=400.0)],
            anchor=AnchorProperties("drag", 4000.0, (400.0 * (1 - 2 * i), 0.0, -100.0)),
            fairlead_location=(20.0 * (1 - 2 * i), 0.0, -10.0),
            pretension=500.0,
        )
        for i, seg in enumerate((CHAIN_R3_84MM, WIRE_76MM))
    ]
    return MooringSystem(MooringType.SPREAD, 100.0, lines, vessel)


def test_plain_dumper_would_alias_a_shared_object():
    """Control: the hazard exists for a shared object with the default dumper."""
    shared = {"Name": "ML1"}
    text = yaml.dump({"Lines": [shared, shared]}, default_flow_style=False)
    assert "&id001" in text and "*id001" in text


def test_generated_file_writes_a_shared_object_in_full(tmp_path, monkeypatch):
    generator = OrcaFlexModelGenerator(_system())
    shared = generator.generate_line_data(generator.system.lines[0])
    monkeypatch.setattr(generator, "generate_line_data", lambda line: shared)

    path = generator.generate_model_yml(tmp_path / "model.yml")
    text = (tmp_path / "model.yml").read_text(encoding="utf-8")

    assert path == str(tmp_path / "model.yml")
    assert "&id" not in text and "*id" not in text
    lines = yaml.safe_load(text)["Lines"]
    assert len(lines) == 2
    assert lines[0] == lines[1] == yaml.safe_load(yaml.safe_dump(shared))


def test_unshared_model_bytes_match_the_plain_dumper(tmp_path, monkeypatch):
    """With no shared object the file is byte-identical to the earlier plain dump."""
    from digitalmodel.subsea.mooring_analysis import orcaflex_generator as module

    captured = []
    real_dump = yaml.dump

    def recording_dump(data, stream=None, **kwargs):
        captured.append(data)
        return real_dump(data, stream, **kwargs)

    monkeypatch.setattr(module.yaml, "dump", recording_dump)
    OrcaFlexModelGenerator(_system()).generate_model_yml(tmp_path / "model.yml")
    monkeypatch.undo()

    text = (tmp_path / "model.yml").read_text(encoding="utf-8")
    assert len(captured) == 1
    assert text == yaml.dump(captured[0], default_flow_style=False, sort_keys=False)
