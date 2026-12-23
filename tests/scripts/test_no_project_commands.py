"""Documented ``uv run --no-project`` commands that pull assetutilities still resolve (#6156).

assetutilities v0.2.1 depends on ``wkhtmltopdf>=0.2``, and PyPI yanked 0.2, the only
release. A fresh ``--no-project`` resolve then fails unless the command pins
``wkhtmltopdf==0.2`` exactly: an exact pin may select a yanked release (PEP 592).
The locked project environment is not affected, since uv.lock already holds 0.2.
"""

from pathlib import Path
import re

import pytest

ROOT = Path(__file__).resolve().parents[2]
PIN = re.compile(r"wkhtmltopdf==([0-9][0-9A-Za-z.]*)")


def _locked_wkhtmltopdf() -> str:
    lock = (ROOT / "uv.lock").read_text(encoding="utf-8")
    match = re.search(r'\[\[package\]\]\nname = "wkhtmltopdf"\nversion = "([^"]+)"', lock)
    assert match, "uv.lock has no wkhtmltopdf entry"
    return match.group(1)


def _agents_test_command() -> str:
    text = (ROOT / "AGENTS.md").read_text(encoding="utf-8")
    match = re.search(r"^test_command: (.+)$", text, flags=re.MULTILINE)
    assert match, "AGENTS.md front matter has no test_command"
    return match.group(1)


def _docstring_commands(path: Path) -> list[str]:
    """Each ``uv run --no-project`` command in a file, with backslash continuations joined."""
    joined = re.sub(r"\\\n\s*", " ", path.read_text(encoding="utf-8"))
    return [" ".join(line.split()) for line in joined.splitlines() if "uv run --no-project" in line]


def _commands() -> list[tuple[str, str]]:
    found = [("AGENTS.md test_command", _agents_test_command())]
    for path in sorted((ROOT / "scripts" / "oss_pilots").glob("*.py")):
        rel = path.relative_to(ROOT).as_posix()
        found += [(rel, command) for command in _docstring_commands(path)]
    return [(name, command) for name, command in found
            if "--no-project" in command and "assetutilities" in command]


COMMANDS = _commands()


def test_the_agents_command_and_both_pilots_are_collected():
    names = {name for name, _ in COMMANDS}
    assert {"AGENTS.md test_command", "scripts/oss_pilots/fatpack_pilot.py",
            "scripts/oss_pilots/flife_pilot.py"} <= names


@pytest.mark.parametrize("name,command", COMMANDS, ids=[name for name, _ in COMMANDS])
def test_no_project_command_pins_the_locked_wkhtmltopdf(name, command):
    pins = PIN.findall(command)
    assert pins == [_locked_wkhtmltopdf()], f"{name} needs --with 'wkhtmltopdf==0.2': {command}"


def test_docstring_parser_joins_continued_lines(tmp_path):
    source = tmp_path / "pilot.py"
    source.write_text('"""\n    uv run --no-project \\\n        --with x==1 \\\n        python a.py\n"""\n',
                      encoding="utf-8")
    assert _docstring_commands(source) == ["uv run --no-project --with x==1 python a.py"]
