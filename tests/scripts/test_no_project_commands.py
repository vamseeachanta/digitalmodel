"""Documented ``uv run --no-project`` commands that pull assetutilities still resolve (#6156).

assetutilities (the v0.2.1 git tag and PyPI 0.1.0 alike) depends on ``wkhtmltopdf>=0.2``.
PyPI lists two wkhtmltopdf releases, 0.1 and 0.2, and yanked both for "Known security
vulnerability". Only 0.2 meets the requirement, so a fresh ``--no-project`` resolve fails
unless the command pins ``wkhtmltopdf==0.2`` exactly: an exact pin may select a yanked
release (PEP 592), but that does not make it safe. The locked project environment is not
affected, since uv.lock already holds 0.2.

Commands are read as shell tokens with comments removed, so a pin inside a trailing
``# ...`` comment or after the executable (where uv never sees it) does not count.
"""

from pathlib import Path
import re
import shlex

import pytest

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "wkhtmltopdf"
# uv run options used in these commands that take a separate value.
VALUE_OPTIONS = {"--python", "-p", "--with", "--with-editable", "--with-requirements",
                 "--index", "--default-index", "--extra-index-url", "--directory", "--project"}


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


def _uv_run_options(command: str) -> list[tuple[str, str | None]] | None:
    """The ``uv run`` options before the executable, as (option, value) pairs.

    Shell comments are dropped. Returns None when the tokens hold no ``uv run``.
    """
    tokens = shlex.split(command, comments=True)
    start = next((i + 2 for i in range(len(tokens) - 1)
                  if tokens[i].lstrip("@") == "uv" and tokens[i + 1] == "run"), None)
    if start is None:
        return None
    options: list[tuple[str, str | None]] = []
    i = start
    while i < len(tokens) and tokens[i].startswith("-"):
        option = tokens[i]
        if option.startswith("--") and "=" in option:
            name, value = option.split("=", 1)
            options.append((name, value))
            i += 1
        elif option in VALUE_OPTIONS:
            options.append((option, tokens[i + 1] if i + 1 < len(tokens) else None))
            i += 2
        else:
            options.append((option, None))
            i += 1
    return options


def _installs_assetutilities(command: str) -> bool:
    """assetutilities comes in directly, or as a dependency of digitalmodel itself."""
    options = _uv_run_options(command)
    if options is None or ("--no-project", None) not in options:
        return False
    for name, value in options:
        if name == "--with-editable":
            return True
        if name == "--with" and value is not None and (
                value == "." or value.startswith(".[") or value.startswith("assetutilities")):
            return True
    return False


def _wkhtmltopdf_pins(command: str) -> list[str]:
    """Every ``--with`` value before the executable that names wkhtmltopdf."""
    return [value for name, value in _uv_run_options(command) or []
            if name == "--with" and value is not None
            and re.match(rf"\s*{PACKAGE}(?![\w.-])", value, flags=re.IGNORECASE)]


def _pins_locked_wkhtmltopdf(command: str, locked: str) -> bool:
    return _wkhtmltopdf_pins(command) == [f"{PACKAGE}=={locked}"]


def _commands() -> list[tuple[str, str]]:
    found = [("AGENTS.md test_command", _agents_test_command())]
    paths = [ROOT / "README.md", ROOT / "Makefile",
             ROOT / "src" / "digitalmodel" / "cathodic_protection" / "README.md",
             *sorted((ROOT / "scripts" / "oss_pilots").glob("*.py"))]
    for path in paths:
        rel = path.relative_to(ROOT).as_posix()
        found += [(f"{rel}#{i}", command) for i, command in enumerate(_docstring_commands(path))]
    return [(name, command) for name, command in found if _installs_assetutilities(command)]


COMMANDS = _commands()


def test_every_known_command_is_collected():
    files = {name.split("#")[0] for name, _ in COMMANDS}
    assert {"AGENTS.md test_command", "README.md", "Makefile",
            "src/digitalmodel/cathodic_protection/README.md",
            "scripts/oss_pilots/fatpack_pilot.py", "scripts/oss_pilots/flife_pilot.py"} <= files


@pytest.mark.parametrize("command,expected", [
    ("uv run --no-project --with . python x.py", True),
    ("uv run --no-project --python 3.11 --with . python x.py", True),
    ("uv run --no-project --with-editable '.[test]' python -m pytest", True),
    ("@uv run --no-project --with-editable '.[test]' python -m pytest $(TEST_ARGS)", True),
    ("uv run --no-project --with 'assetutilities @ git+x' python", True),
    ("uv run --no-project --with pyyaml==6.0.2 python scripts/ci/fast_gate.py", False),
    ("uv run --no-sources --with 'assetutilities @ git+x' python", False),
    ("uv run --no-project --with pyyaml python x.py --with .", False),
    ("# uv run --no-project --with . python x.py", False),
    ("", False),
    ("python x.py", False),
])
def test_selection_of_commands_that_install_assetutilities(command, expected):
    assert _installs_assetutilities(command) is expected


@pytest.mark.parametrize("command,expected", [
    ("uv run --no-project --with 'wkhtmltopdf==0.2' --with . python x.py", True),
    ("uv run --no-project --with=wkhtmltopdf==0.2 --with . python x.py", True),
    ("uv run --no-project --with . --with \"wkhtmltopdf==0.2\" python x.py  # note", True),
    # Review round 2: the pin moved into a trailing shell comment never reaches uv.
    ("uv run --no-project --python 3.12 --with . python x.py # --with 'wkhtmltopdf==0.2'", False),
    # Review round 2: a different version that merely starts with the locked one.
    ("uv run --no-project --with wkhtmltopdf==0.2+local --with . python x.py", False),
    ("uv run --no-project --with 'wkhtmltopdf==0.2.1' --with . python x.py", False),
    # After the executable the option belongs to the script, not to uv.
    ("uv run --no-project --with . python x.py --with wkhtmltopdf==0.2", False),
    ("uv run --no-project --with 'wkhtmltopdf>=0.2' --with . python x.py", False),
    ("uv run --no-project --with 'wkhtmltopdf==0.2' --with 'wkhtmltopdf==0.1' --with . python", False),
    ("uv run --no-project --with . python x.py", False),
    ("uv run --no-project --with", False),
    ("", False),
])
def test_pin_check_reads_uv_options_only(command, expected):
    assert _pins_locked_wkhtmltopdf(command, "0.2") is expected


@pytest.mark.parametrize("name,command", COMMANDS, ids=[name for name, _ in COMMANDS])
def test_no_project_command_pins_the_locked_wkhtmltopdf(name, command):
    locked = _locked_wkhtmltopdf()
    assert _pins_locked_wkhtmltopdf(command, locked), (
        f"{name} needs exactly one --with '{PACKAGE}=={locked}' before the executable; "
        f"found {_wkhtmltopdf_pins(command)}: {command}")


def test_docstring_parser_joins_continued_lines(tmp_path):
    source = tmp_path / "pilot.py"
    source.write_text('"""\n    uv run --no-project \\\n        --with x==1 \\\n        python a.py\n"""\n',
                      encoding="utf-8")
    assert _docstring_commands(source) == ["uv run --no-project --with x==1 python a.py"]
