"""Conversion-integrity checks for OrcaFlexConverterEnhanced (issue #4962).

No licensed solver: a stand-in ``OrcFxAPI`` module records the calls and
writes a small file for ``SaveData``, as the other converter tests do.
"""

from __future__ import annotations

import sys
import types
from pathlib import Path

import pytest

from digitalmodel.solvers.orcaflex import orcaflex_converter_enhanced as mod
from digitalmodel.solvers.orcaflex.orcaflex_converter_enhanced import (
    OrcaFlexConverterEnhanced,
    OrcFxAPIUnavailableError,
)


class _StandInModel:
    calls: list = []

    def LoadData(self, path):
        _StandInModel.calls.append(("LoadData", Path(path).name))

    def LoadSimulation(self, path):
        _StandInModel.calls.append(("LoadSimulation", Path(path).name))

    def SaveData(self, path):
        _StandInModel.calls.append(("SaveData", Path(path).name))
        Path(path).write_text(
            "General:\n  StageDuration: [8, 16]\n" + "#" * 120, encoding="utf-8"
        )


@pytest.fixture
def standin_api(monkeypatch):
    fake = types.ModuleType("OrcFxAPI")
    fake.Model = _StandInModel
    fake.Version = lambda: "stand-in"
    monkeypatch.setitem(sys.modules, "OrcFxAPI", fake)
    monkeypatch.setattr(mod.time, "sleep", lambda s: None)
    _StandInModel.calls = []
    return fake


@pytest.fixture
def no_api(monkeypatch):
    # A None entry makes ``import OrcFxAPI`` raise ImportError.
    monkeypatch.setitem(sys.modules, "OrcFxAPI", None)


def _touch(path: Path, text: str = "x" * 50) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    return path


class TestNoSilentMock:
    def test_real_conversion_without_solver_raises(self, tmp_path, no_api):
        with pytest.raises(OrcFxAPIUnavailableError, match="OrcFxAPI"):
            OrcaFlexConverterEnhanced(output_dir=tmp_path, use_mock=False)

    def test_explicit_mock_is_still_available_and_labelled(self, tmp_path, no_api):
        conv = OrcaFlexConverterEnhanced(output_dir=tmp_path / "out", use_mock=True)
        ok, out, err = conv.convert_file(_touch(tmp_path / "M.dat"))
        assert ok and out.suffix == ".yml"
        assert "MockConversion: true" in out.read_text()


class TestOutputCollisions:
    def test_dat_and_sim_with_same_stem_are_not_both_reported_converted(
        self, tmp_path, standin_api
    ):
        src = tmp_path / "in"
        files = [_touch(src / "Model.dat"), _touch(src / "Model.sim")]
        conv = OrcaFlexConverterEnhanced(
            input_dir=src, output_dir=tmp_path / "out", validate=False
        )
        result = conv.convert_batch(file_list=files)
        stats = result["statistics"]
        by_input = {Path(r["input"]).name: r for r in result["results"]}

        assert stats["successful"] == 1
        assert stats["failed"] == 1
        assert stats["status"] != "success"
        assert by_input["Model.dat"]["success"] is True
        assert by_input["Model.sim"]["success"] is False
        assert "Model.dat" in by_input["Model.sim"]["error"]
        assert [n for n in stats["not_converted"]] == [str(files[1])]
        # .sim must still be opened as a simulation, never as data.
        assert ("LoadSimulation", "Model.sim") not in _StandInModel.calls

    def test_yml_to_yml_in_place_is_not_reported_converted(
        self, tmp_path, standin_api
    ):
        src = _touch(tmp_path / "Model.yml")
        conv = OrcaFlexConverterEnhanced(output_format="yml", validate=False)
        ok, out, err = conv.convert_file(src)
        assert ok is False
        assert "overwrite" in err
        assert conv.stats["skipped"] == 0

    def test_all_converted_gives_success_status(self, tmp_path, standin_api):
        src = tmp_path / "in"
        files = [_touch(src / "A.dat"), _touch(src / "B.sim")]
        conv = OrcaFlexConverterEnhanced(
            input_dir=src, output_dir=tmp_path / "out", validate=False
        )
        stats = conv.convert_batch(file_list=files)["statistics"]
        assert stats["status"] == "success"
        assert stats["not_converted"] == []
        assert ("LoadSimulation", "B.sim") in _StandInModel.calls
        assert ("LoadData", "A.dat") in _StandInModel.calls


class TestOutputFormatBoth:
    def test_both_writes_yml_and_dat_not_a_dot_both_file(
        self, tmp_path, standin_api
    ):
        conv = OrcaFlexConverterEnhanced(
            output_dir=tmp_path / "out", output_format="both", validate=False
        )
        ok, out, err = conv.convert_file(_touch(tmp_path / "M.dat"))
        assert ok, err
        names = sorted(p.name for p in (tmp_path / "out").iterdir())
        assert names == ["M.dat", "M.yml"]
        assert not list((tmp_path / "out").glob("*.both"))
        assert conv.stats["successful"] == 1

    def test_both_with_single_explicit_output_path_is_rejected(
        self, tmp_path, standin_api
    ):
        conv = OrcaFlexConverterEnhanced(output_format="both", validate=False)
        with pytest.raises(ValueError, match="both"):
            conv.convert_file(_touch(tmp_path / "M.dat"), tmp_path / "x.yml")


class TestRetries:
    def test_zero_retries_still_makes_one_attempt(self, tmp_path, standin_api):
        conv = OrcaFlexConverterEnhanced(
            output_dir=tmp_path / "out", max_retries=0, validate=False
        )
        ok, out, err = conv.convert_file(_touch(tmp_path / "M.dat"))
        assert ok, err
        assert out.exists()
        assert conv.stats["successful"] == 1

    def test_retries_count_extra_attempts(self, tmp_path, standin_api, monkeypatch):
        attempts = []

        def failing(self, *a, **k):
            attempts.append(1)
            return False, None, "boom"

        monkeypatch.setattr(OrcaFlexConverterEnhanced, "_real_convert", failing)
        conv = OrcaFlexConverterEnhanced(
            output_dir=tmp_path / "out", max_retries=2, validate=False
        )
        ok, out, err = conv.convert_file(_touch(tmp_path / "M.dat"))
        assert ok is False and err == "boom"
        assert len(attempts) == 3  # one attempt plus two retries

    def test_negative_retries_rejected(self, tmp_path, standin_api):
        with pytest.raises(ValueError, match="max_retries"):
            OrcaFlexConverterEnhanced(max_retries=-1)


class TestParallelStats:
    def test_parallel_batch_counts_each_failure_once(self, tmp_path, no_api):
        """Workers return per-file deltas; a collision recorded before
        dispatch must not be re-added by every worker."""
        src = tmp_path / "in"
        files = [_touch(src / "Model.dat"), _touch(src / "Model.sim"),
                 _touch(src / "A.dat"), _touch(src / "B.dat")]
        conv = OrcaFlexConverterEnhanced(
            input_dir=src, output_dir=tmp_path / "out", use_mock=True,
            validate=False, parallel=True, max_workers=2,
        )
        stats = conv.convert_batch(file_list=files)["statistics"]
        assert stats["successful"] == 3
        assert stats["failed"] == 1
        assert len(stats["errors"]) == 1
        assert stats["status"] == "partial"


@pytest.mark.parametrize("directive", ["IncludeFile", "BaseFile"])
def test_changed_dependency_cannot_reuse_dat(tmp_path, standin_api, directive):
    source = _touch(tmp_path / "variation.yml", f"{directive}: loads.yml\n")
    loads = _touch(tmp_path / "loads.yml", "WaterDepth: 120\n")

    class Model:
        def LoadData(self, path):
            self.data = loads.read_text()

        def SaveData(self, path):
            Path(path).write_text(self.data + "#" * 150, encoding="utf-8")

    standin_api.Model = Model
    converter = OrcaFlexConverterEnhanced(output_format="dat", validate=False)
    ok, output, error = converter.convert_file(source)
    assert ok, error
    original = output.read_bytes()
    assert b"WaterDepth: 120" in original
    loads.write_text("WaterDepth: 60\n")
    ok, _, error = converter.convert_file(source)
    assert not ok and "dependenc" in error
    assert converter.stats["skipped"] == 0
    assert output.read_bytes() == original
