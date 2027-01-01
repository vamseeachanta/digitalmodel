"""Failed encoding repairs preserve the original model."""
import os

import pytest

from digitalmodel.solvers.orcaflex.utils.validate_bom import BOMValidator as BOM


@pytest.mark.parametrize("prefix,repair", [(b"", BOM.add_bom), (BOM.DOUBLE_BOM, BOM.fix_double_bom)])
def test_failed_replacement_preserves_model(tmp_path, monkeypatch, prefix, repair):
    model = tmp_path / "model.yml"
    original = prefix + b"WaterDepth: 50\n"
    model.write_bytes(original)

    def fail(*args):
        raise OSError("disk full")

    monkeypatch.setattr(os, "replace", fail)
    assert not repair(model)
    assert model.read_bytes() == original
    assert list(tmp_path.iterdir()) == [model]


def test_refuse_non_utf8_payload(tmp_path):
    model = tmp_path / "model.yml"
    original = "WaterDepth: 50".encode("utf-16")
    model.write_bytes(original)
    assert not BOM.add_bom(model)
    assert model.read_bytes() == original
    model.write_bytes(BOM.SINGLE_BOM + original)
    assert not BOM.check_file(model)[0]


@pytest.mark.parametrize("prefix,repair", [(b"", BOM.add_bom), (BOM.DOUBLE_BOM, BOM.fix_double_bom)])
def test_repair_preserves_utf8_payload(tmp_path, prefix, repair):
    model = tmp_path / "model.yml"
    payload = "WaterDepth: 50\n".encode()
    model.write_bytes(prefix + payload)
    assert repair(model)
    assert model.read_bytes() == BOM.SINGLE_BOM + payload
