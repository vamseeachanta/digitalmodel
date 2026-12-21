"""The unimplemented `validate` commands must not exit 0 (issue #5045)."""

import pytest
from click.testing import CliRunner

from digitalmodel.workflows.agents.orcaflex.cli import cli


@pytest.mark.parametrize("subcommand", ["rao", "matrix"])
def test_unimplemented_validate_command_fails(tmp_path, subcommand):
    target = tmp_path / "input.yml"
    target.write_text("key: value\n")

    result = CliRunner().invoke(cli, ["validate", subcommand, "--file", str(target)])

    assert result.exit_code == 2
    assert "not implemented" in result.stderr
    assert str(target) in result.stderr
    assert "not implemented" not in result.stdout


@pytest.mark.parametrize("subcommand", ["rao", "matrix"])
def test_unimplemented_validate_command_fails_verbose(tmp_path, subcommand):
    target = tmp_path / "input.yml"
    target.write_text("key: value\n")

    result = CliRunner().invoke(
        cli, ["--verbose", "validate", subcommand, "--file", str(target)]
    )

    assert result.exit_code == 2
