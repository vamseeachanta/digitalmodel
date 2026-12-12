"""Tests for the CLI module."""

import builtins
import runpy
import shutil
import sys
from contextlib import redirect_stdout
from functools import partial, partialmethod
from io import StringIO
from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.orcaflex.format_converter.cli import _print_report, create_parser, main
from digitalmodel.solvers.orcaflex.format_converter.protocols import ConversionReport


class TestCLIDetect:
    """Test detect subcommand."""

    def test_detect_single_file(self, a01_single_file: Path):
        """Detect single format from CLI."""
        result = main(["detect", str(a01_single_file)])
        assert result == 0

    def test_detect_modular_dir(self, a01_modular_dir: Path):
        """Detect modular format from CLI."""
        result = main(["detect", str(a01_modular_dir)])
        assert result == 0

    def test_detect_spec_file(self, spec_file: Path):
        """Detect spec format from CLI."""
        result = main(["detect", str(spec_file)])
        assert result == 0

    def test_detect_bom_export(self, tmp_path: Path, capsys):
        source = tmp_path / "export.yml"
        source.write_text("%YAML 1.1\n---\nGeneral: {}\n", encoding="utf-8-sig")
        assert main(["detect", str(source)]) == 0
        assert capsys.readouterr().out.strip() == "single"

    def test_detect_nonexistent(self, tmp_path: Path):
        """Detect returns error for nonexistent file."""
        result = main(["detect", str(tmp_path / "nope.yml")])
        assert result == 1


class TestCLISingle2Modular:
    """Test single2modular subcommand."""

    def test_convert(self, a01_single_file: Path, tmp_path: Path):
        """Convert single to modular via CLI."""
        output = tmp_path / "modular_out"
        result = main(["single2modular", str(a01_single_file), "-o", str(output)])
        assert result == 0
        assert (output / "master.yml").exists()

    def test_no_output_uses_default(self, a01_single_file: Path, tmp_path: Path):
        """Without -o, uses default output directory."""
        src = tmp_path / "test.yml"
        shutil.copy(a01_single_file, src)
        result = main(["single2modular", str(src)])
        assert result == 0
        expected_dir = tmp_path / "test"
        assert expected_dir.exists()


class TestCLIModular2Single:
    """Test modular2single subcommand."""

    def test_convert(self, a01_master_file: Path, tmp_path: Path):
        """Convert modular to single via CLI."""
        output = tmp_path / "single.yml"
        result = main(["modular2single", str(a01_master_file), "-o", str(output)])
        assert result == 0
        assert output.exists()


class TestCLISpec2Modular:
    """Test spec2modular subcommand."""

    def test_convert(self, spec_file: Path, tmp_path: Path):
        """Convert spec to modular via CLI."""
        output = tmp_path / "spec_modular"
        result = main(["spec2modular", str(spec_file), "-o", str(output)])
        assert result == 0
        assert (output / "master.yml").exists()


class TestCLISingle2Spec:
    """Test single2spec subcommand."""

    def test_convert(self, a01_single_file: Path, tmp_path: Path):
        """Convert single to spec via CLI."""
        output = tmp_path / "extracted_spec.yml"
        result = main(["single2spec", str(a01_single_file), "-o", str(output)])
        assert result == 0
        assert output.exists()


class TestCLIModular2Spec:
    @pytest.mark.parametrize("line_name", [
        "Line \N{EM DASH} A", "Line \N{LATIN CAPITAL LETTER A WITH ACUTE}",
    ])
    def test_extracted_spec_upgrader_preserves_unicode_with_cp1252_default(
        self, tmp_path: Path, monkeypatch: pytest.MonkeyPatch, line_name: str,
    ):
        source = tmp_path / "master.yml"
        source.write_text(
            yaml.safe_dump({"Lines": [{"Name": line_name}]}, allow_unicode=True),
            encoding="utf-8",
        )
        output = tmp_path / "spec.yml"
        assert main(["modular2spec", str(source), "-o", str(output)]) == 0
        assert yaml.safe_load(output.read_bytes())["pipeline"]["name"] == line_name

        monkeypatch.setattr(builtins, "open", partial(builtins.open, encoding="cp1252"))
        monkeypatch.setattr(sys, "argv", ["spec_upgrader", str(output)])
        module = "digitalmodel.solvers.orcaflex.spec_upgrader"
        monkeypatch.delitem(sys.modules, module, raising=False)
        namespace = runpy.run_module(module, run_name="__main__")
        assert namespace["spec"]["pipeline"]["name"] == line_name
        namespace = runpy.run_path(namespace["__file__"], run_name="__main__")
        assert namespace["spec"]["pipeline"]["name"] == line_name

    @pytest.mark.parametrize("line_name", [
        "Line \N{EM DASH} A", "Line \N{LATIN CAPITAL LETTER A WITH ACUTE}",
    ])
    def test_generator_cli_validates_utf8_spec_with_cp1252_default(
        self, spec_file: Path, tmp_path: Path, monkeypatch: pytest.MonkeyPatch,
        line_name: str,
    ):
        from digitalmodel.solvers.orcaflex.modular_generator.cli import validate_spec

        spec = yaml.safe_load(spec_file.read_bytes())
        spec["pipeline"]["name"] = line_name
        source = tmp_path / "spec.yml"
        source.write_text(
            yaml.safe_dump(spec, allow_unicode=True, sort_keys=False),
            encoding="utf-8",
        )
        monkeypatch.setattr(builtins, "open", partial(builtins.open, encoding="cp1252"))
        validated = validate_spec(source)
        assert validated is not None
        assert validated.pipeline.name == line_name

    def test_extracted_spec_is_utf8_with_cp1252_default(
        self, a01_master_file: Path, tmp_path: Path, monkeypatch: pytest.MonkeyPatch,
    ):
        output = tmp_path / "spec.yml"
        monkeypatch.setattr(
            Path, "write_text", partialmethod(Path.write_text, encoding="cp1252")
        )
        assert main(["modular2spec", str(a01_master_file), "-o", str(output)]) == 0
        assert "\N{EM DASH}" in output.read_text(encoding="utf-8")


class TestCLIAuto:
    """Test auto subcommand."""

    def test_detect_and_convert_existing_cp1252_spec(
        self, spec_file: Path, tmp_path: Path, capsys,
    ):
        source = tmp_path / "legacy.yml"
        spec = yaml.safe_load(spec_file.read_bytes())
        line_name = "Line \N{EM DASH} legacy"
        spec["pipeline"]["name"] = line_name
        source.write_bytes(
            b"# Extracted \x97 review before use\n"
            + yaml.safe_dump(spec, allow_unicode=True).encode("cp1252")
        )
        assert main(["detect", str(source)]) == 0
        assert capsys.readouterr().out.strip() == "spec"

        output = tmp_path / "modular"
        assert main(["auto", str(source), "--to", "modular", "-o", str(output)]) == 0
        assert (output / "master.yml").is_file()
        lines = yaml.safe_load((output / "includes" / "07_lines.yml").read_bytes())
        assert lines["Lines"][0]["Name"] == line_name

    def test_auto_single_to_modular(self, a01_single_file: Path, tmp_path: Path):
        """Auto-detect and convert single to modular."""
        output = tmp_path / "auto_modular"
        result = main(
            ["auto", str(a01_single_file), "--to", "modular", "-o", str(output)]
        )
        assert result == 0

    def test_auto_modular_to_single(self, a01_master_file: Path, tmp_path: Path):
        """Auto-detect and convert modular to single."""
        output = tmp_path / "auto_single.yml"
        result = main(
            ["auto", str(a01_master_file), "--to", "single", "-o", str(output)]
        )
        assert result == 0


class TestCLIParser:
    """Test parser construction."""

    def test_parser_creates_subcommands(self):
        """Parser has all expected subcommands."""
        parser = create_parser()
        args = parser.parse_args(["detect", "/some/path"])
        assert args.command == "detect"

    def test_no_command_returns_1(self):
        """No subcommand returns exit code 1."""
        result = main([])
        assert result == 1


class TestCLIReporting:
    """Test reverse-extraction reporting text for issue #520."""

    def test_print_report_surfaces_expected_and_actionable_gaps(self, tmp_path: Path):
        report = ConversionReport(
            success=True,
            source_format="modular",
            target_format="spec",
            source_path=tmp_path / "master.yml",
            target_path=tmp_path / "spec.yml",
            unmapped_sections=["VesselTypes", "UnknownSection"],
            expected_gaps=["VesselTypes"],
            actionable_gaps=["UnknownSection"],
            confidence=0.88,
            is_best_effort=True,
        )

        stream = StringIO()
        with redirect_stdout(stream):
            _print_report(report)

        output = stream.getvalue()
        assert "Expected gaps (out of spec scope): VesselTypes" in output
        assert "Actionable gaps (potential improvement): UnknownSection" in output
