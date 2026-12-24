"""The dynacard CLI routes to the workflow's qualified default solver (#1870).

``gibbs`` and ``finite_difference`` are comparison-only paths (solver_guards.py);
the CLI must not select one unless the user asks for it by name.
"""

import pytest
from click.testing import CliRunner

from digitalmodel.marine_ops.artificial_lift.dynacard import cli as cli_module
from digitalmodel.marine_ops.artificial_lift.dynacard.solver import DynacardWorkflow


class _Stop(Exception):
    """Raised by the recorder so no analysis runs."""


@pytest.fixture
def invoke(monkeypatch, tmp_path):
    seen = []

    def recorder(context, solver_method):
        seen.append(solver_method)
        raise _Stop

    monkeypatch.setattr(cli_module, "load_from_json_file", lambda _: object())
    monkeypatch.setattr(cli_module, "DynacardWorkflow", recorder)
    source = tmp_path / "input.json"
    source.write_text("{}", encoding="utf-8")

    def run(*args):
        result = CliRunner().invoke(cli_module.cli, [str(source), *args])
        return result, seen

    return run


def test_default_solver_matches_workflow_default(invoke):
    result, seen = invoke()
    assert seen == ["everitt_jennings"], result.output
    default = DynacardWorkflow.__init__.__defaults__[-1]
    assert seen[0] == default


@pytest.mark.parametrize(
    "given, expected",
    [
        ("everitt_jennings", "everitt_jennings"),
        ("EVERITT_JENNINGS", "everitt_jennings"),
        ("gibbs", "gibbs"),
        ("finite_difference", "finite_difference"),
    ],
)
def test_each_workflow_solver_is_selectable(invoke, given, expected):
    result, seen = invoke("--solver", given)
    assert seen == [expected], result.output


@pytest.mark.parametrize("bad", ["", "nan", "None", "1", "gibbs ", "everitt"])
def test_malformed_solver_text_is_refused(invoke, bad):
    result, seen = invoke("--solver", bad)
    assert result.exit_code == 2
    assert seen == []


def test_help_names_the_default():
    result = CliRunner().invoke(cli_module.cli, ["--help"])
    assert result.exit_code == 0
    text = " ".join(result.output.split())
    assert "default: everitt_jennings" in text
    assert "comparison only" in text
