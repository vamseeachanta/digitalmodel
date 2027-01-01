"""Documented ``uv run --no-project`` commands that pull assetutilities still resolve (#6156).

assetutilities (the v0.2.1 git tag and PyPI 0.1.0 alike) depends on ``wkhtmltopdf>=0.2``.
PyPI lists two wkhtmltopdf releases, 0.1 and 0.2, and yanked both for "Known security
vulnerability". Only 0.2 meets the requirement, and uv skips a yanked release unless it is
pinned exactly. Without ``wkhtmltopdf==0.2``, a command that takes assetutilities from the
git tag (or from ``--with .``) finds no solution, and a ``--no-sources`` command without the
tag falls back to PyPI assetutilities 0.0.8, which lacks ``common.path_resolver`` and
``units``. An exact pin may select a yanked release (PEP 592), but that does not make it safe. The locked project environment is not
affected, since uv.lock already holds 0.2.

Commands are read as shell tokens with comments removed, so a pin inside a trailing
``# ...`` comment or after the executable (where uv never sees it) does not count. A
``--with`` value is split at commas as uv splits it, so ``wkhtmltopdf==0.2,!=0.2`` stays one
requirement (which excludes 0.2) and is not read as the pin. A workflow ``run:`` value is read
as its YAML scalar, so every line of a folded command is checked. Each invocation on the
same shell line needs its own pin, including commands in parenthesized groups.
An embedded ``#`` in a dependency URL stays part of the argument. The guard refuses
unquoted shell redirections and compares dependency names without regard to case.
"""

from pathlib import Path
import re
import shlex

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "wkhtmltopdf"
# Every option of ``uv run`` (uv 0.13.10, ``uv run --help``). An option outside both sets
# is refused, so a new or misspelt option cannot hide the ``--with`` values after it.
VALUE_OPTIONS = {
    "--allow-insecure-host", "--cache-dir", "--color", "--config-file", "--config-setting",
    "--config-settings-package", "--default-index", "--directory", "--env-file",
    "--exclude-newer", "--exclude-newer-package", "--extra", "--extra-index-url",
    "--find-links", "--fork-strategy", "--group", "--index", "--index-strategy", "--index-url",
    "--keyring-provider", "--link-mode", "--no-binary-package", "--no-build-isolation-package",
    "--no-build-package", "--no-editable-package", "--no-extra", "--no-group",
    "--no-sources-package", "--only-group", "--package", "--prerelease", "--prerelease-package",
    "--project", "--python", "--python-platform", "--refresh-package", "--reinstall-package",
    "--resolution", "--upgrade-group", "--upgrade-package", "--with", "--with-editable",
    "--with-requirements", "-C", "-P", "-f", "-i", "-p", "-w"}
FLAG_OPTIONS = {
    "--active", "--all-extras", "--all-groups", "--all-packages", "--compile-bytecode",
    "--exact", "--frozen", "--gui-script", "--help", "--isolated", "--locked",
    "--managed-python", "--module", "--no-binary", "--no-build", "--no-build-isolation",
    "--no-cache", "--no-config", "--no-default-groups", "--no-dev", "--no-editable",
    "--no-env-file", "--no-index", "--no-managed-python", "--no-progress", "--no-project",
    "--no_workspace",
    "--no-python-downloads", "--no-require-build-hashes", "--no-sources", "--no-sync",
    "--offline", "--only-dev", "--quiet", "--refresh", "--reinstall", "--require-build-hashes",
    "--script", "--system-certs", "--upgrade", "--verbose", "-U", "-h", "-m", "-n", "-q",
    "-s", "-v"}
# Short aliases that matter here, read as their long names.
# ``--no_workspace`` is uv's hidden alias of ``--no-project`` (``--no-workspace`` is refused).
ALIASES = {"-w": "--with", "-p": "--python", "-i": "--index-url", "-f": "--find-links",
           "--no_workspace": "--no-project"}
NO_PROJECT_SPELLINGS = ("--no-project", "--no_workspace")
# Leave global options (including quoted paths with spaces) to the shell token parser.
UV_RUN = re.compile(r"(?<![\w-])uv\s+(?:-.*\s+)?run(?![\w-])")
# Leave ordinary words to shlex. Keep a $(...) reference through its first
# closing parenthesis or end of line so an incomplete reference is visible.
SHELL_BOUNDARY = re.compile(
    r"""(?P<literal>'[^'\n]*'|"(?:\\.|[^"\\\n])*"|\\.|\$\([^)\n]*\)?"""
    r"""|(?P<redirect>&?[<>]&?))"""  # Keep the ampersand in 2>&1 and &>file.
    r"""|(?:^|[ \t])#.*|[;&|()]+(?:#.*)?""", re.MULTILINE
)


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


def _workflow_commands(path: Path) -> list[str]:
    """Each ``uv run ... --no-project`` command of each ``run:`` value of a workflow.

    A ``run:`` value is read as the YAML scalar it is, so a folded (``>-``) value that
    spreads one command over several lines gives one command holding every line's options.
    """
    found: list[str] = []

    def walk(node: object) -> None:
        if isinstance(node, dict):
            for key, value in node.items():
                if key == "run" and isinstance(value, str):
                    found.extend(_shell_commands(value))
                else:
                    walk(value)
        elif isinstance(node, list):
            for item in node:
                walk(item)

    walk(yaml.safe_load(path.read_text(encoding="utf-8")))
    return found


def _shell_commands(text: str) -> list[str]:
    """Collect invocations from text (str) with literal options and simple $(NAME) values.

    Make expands references before the shell runs. Keep each name as one word
    without executing Make. Refuse more complex expressions in candidate lines.
    """
    # A shell continuation contributes no space, even inside a --with value.
    joined = re.sub(r"\\\n", "", text)
    separated = SHELL_BOUNDARY.sub(lambda match: match["literal"] or "\n", joined)
    commands = []
    for line in separated.splitlines():
        if UV_RUN.search(line) and any(flag in line for flag in NO_PROJECT_SPELLINGS):
            if re.search(r"\$\((?![\w.-]+\))", line):
                raise ValueError(f"unsupported expression in uv command: {line}")
            commands.append(" ".join(line.split()))
    return commands


def _file_commands(path: Path) -> list[str]:
    """Read a Path to a UTF-8 workflow, default-tab Makefile, source or document."""
    if not isinstance(path, Path):
        raise TypeError("path must be a pathlib.Path")
    if path.suffix in (".yml", ".yaml"):
        return _workflow_commands(path)
    text = path.read_text(encoding="utf-8")
    if path.name == "Makefile":
        # GNU Make §5.1.1 removes just the recipe tab before the shell joins lines.
        text = text.replace("\\\n\t", "\\\n")
    return _shell_commands(text)


def _uv_run_options(command: str) -> list[tuple[str, str | None]] | None:
    """The ``uv run`` options before the executable, as (option, value) pairs.

    Accept one shell command (str) with literal option names and executable.
    Read short aliases as long names. Return None for comments or no ``uv run``.
    Refuse redirections, unknown options, unbalanced quotes and ambiguous expansions.
    """
    if not isinstance(command, str):
        raise TypeError(f"command must be str, not {type(command).__name__}")
    if command.lstrip().startswith("#"):
        return None
    # A redirection can precede more uv options. Never treat it as the executable.
    if any(match["redirect"] for match in SHELL_BOUNDARY.finditer(command)):
        raise ValueError(f"unsupported shell redirection in uv command: {command}")
    tokens = shlex.split(command)
    for start, token in enumerate(tokens):
        if token.lstrip("@`") != "uv":
            continue
        # Global options may come before ``run``; uv reads them for ``run`` too.
        options, i = _read_options(tokens, start + 1, command)
        if i < len(tokens) and tokens[i] == "run":
            run_options, end = _read_options(tokens, i + 1, command)
            # A variable here could expand to more options or to the executable.
            if end < len(tokens) and tokens[end].startswith("$"):
                raise ValueError(f"unsupported expansion before the executable: {command}")
            return options + run_options
    return None


def _read_options(tokens: list[str], i: int, command: str
                  ) -> tuple[list[tuple[str, str | None]], int]:
    """Options from ``tokens[i]`` up to the first non-option, and the index after them."""
    options: list[tuple[str, str | None]] = []
    while i < len(tokens) and tokens[i].startswith("-"):
        option = tokens[i]
        if option == "--":
            break
        name, has_value, value = option.partition("=")
        if name in VALUE_OPTIONS and has_value and name.startswith("--"):
            i += 1
        elif option in VALUE_OPTIONS:
            name, value = option, tokens[i + 1] if i + 1 < len(tokens) else None
            i += 2
        elif option in FLAG_OPTIONS or re.fullmatch(r"-[qv]+", option):
            name, value = option, None
            i += 1
        else:
            raise ValueError(f"unknown uv run option {option!r} in: {command}")
        options.append((ALIASES.get(name, name), value))
    return options, i


def _split_requirements(value: str) -> list[str]:
    """A ``--with`` value split as uv splits it (uv-cli ``comma.rs``).

    A comma splits only outside brackets and only when the next non-blank character is not
    a version operator (``! = < > ~``), so ``requests>=2.1,<3`` stays one requirement and
    ``psycopg[binary,pool]`` keeps its extras. Empty parts are dropped.
    """
    parts: list[str] = []
    depth = start = 0
    for i, char in enumerate(value):
        if char == "[":
            depth += 1
        elif char == "]":
            depth = max(depth - 1, 0)
        elif char == "," and depth == 0:
            rest = value[i + 1:].lstrip()
            if rest[:1] in ("!", "=", "<", ">", "~") and rest:
                continue
            parts.append(value[start:i].strip())
            start = i + 1
    parts.append(value[start:].strip())
    return [part for part in parts if part]


def _with_values(options: list[tuple[str, str | None]]) -> list[str]:
    """Each requirement of each ``--with`` value, split at commas as uv splits them."""
    return [part for name, value in options if name == "--with" and value is not None
            for part in _split_requirements(value)]


def _installs_assetutilities(command: str) -> bool:
    """Check one literal uv command (str) for a direct or project install."""
    options = _uv_run_options(command)
    if options is None or ("--no-project", None) not in options:
        return False
    if any(name == "--with-editable" for name, _ in options):
        return True
    return any(value.rstrip("/") == "." or re.match(r"\./?\[", value)
               or re.match(r"assetutilities(?![\w.-])", value, flags=re.IGNORECASE)
               for value in _with_values(options))


def _wkhtmltopdf_pins(command: str) -> list[str]:
    """Every ``--with`` value before the executable that names wkhtmltopdf."""
    return [value for value in _with_values(_uv_run_options(command) or [])
            if re.match(rf"{PACKAGE}(?![\w.-])", value, flags=re.IGNORECASE)]


def _pins_locked_wkhtmltopdf(command: str, locked: str) -> bool:
    """Check each invocation in shell text against a dotted numeric lock version (str)."""
    if not re.fullmatch(r"[0-9]+(?:\.[0-9]+)*", locked):
        raise ValueError("locked must be a numeric release version")
    commands = _shell_commands(command)
    return bool(commands) and all(
        _wkhtmltopdf_pins(part) == [f"{PACKAGE}=={locked}"] for part in commands
    )


# Files listed in #6156 after #6215. Those with no command that installs assetutilities
# (they take only pytest, numpy and the like) are still read, so a new one there is counted.
FOLLOW_UP_FILES = (
    ".github/workflows/capability-datasets-published.yml",
    "docs/domains/openfoam/hull_tessellation_provenance.md",
    "docs/domains/openfoam/jbc-resistance-validation.md",
    "docs/domains/openfoam/process_supervision_runbook.md",
    "docs/domains/openfoam/resistance-campaign.md",
    "docs/domains/orcaflex/native-yaml-reverse-proof.md",
    "docs/reports/modules/well_tubulars/README.md",
    "scripts/cfd/jbc/build_jbc_cases.py",
    "scripts/cfd/jbc/build_self_propulsion.py",
    "scripts/cfd/jbc/reduce_jbc.py",
    "scripts/cfd/jbc/repair_hull_stl.py",
    "scripts/cfd/jbc/sample_wake.py",
    "scripts/reports/build_well_tubulars_module_report.py",
)


def _commands() -> list[tuple[str, str]]:
    found = [("AGENTS.md test_command", cmd) for cmd in _shell_commands(_agents_test_command())]
    paths = [ROOT / "README.md", ROOT / "Makefile",
             ROOT / "src" / "digitalmodel" / "cathodic_protection" / "README.md",
             *sorted((ROOT / "scripts" / "oss_pilots").glob("*.py")),
             *(ROOT / rel for rel in FOLLOW_UP_FILES)]
    for path in paths:
        rel = path.relative_to(ROOT).as_posix()
        found += [(f"{rel}#{i}", command) for i, command in enumerate(_file_commands(path))]
    return [(name, command) for name, command in found if _selected(command)]


def _selected(command: str) -> bool:
    """A command the parser cannot read is kept, so its pin test fails instead of hiding it."""
    try:
        return _installs_assetutilities(command)
    except ValueError:
        return True


COMMANDS = _commands()
# Commands that install digitalmodel or assetutilities, per file. A command lost to a
# parser gap, or a new one, changes a count and fails the test below.
EXPECTED_COUNTS = {
    "AGENTS.md test_command": 1,
    "README.md": 3,
    "Makefile": 2,
    "src/digitalmodel/cathodic_protection/README.md": 1,
    "scripts/oss_pilots/fatpack_matched_cases.py": 1,
    "scripts/oss_pilots/fatpack_pilot.py": 1,
    "scripts/oss_pilots/fatpack_v1_half_residue.py": 1,
    "scripts/oss_pilots/flife_pilot.py": 1,
    "scripts/oss_pilots/virocon_contour_crosscheck.py": 1,
    ".github/workflows/capability-datasets-published.yml": 1,
    "docs/domains/openfoam/jbc-resistance-validation.md": 3,
    "docs/domains/orcaflex/native-yaml-reverse-proof.md": 1,
    "docs/reports/modules/well_tubulars/README.md": 1,
    "scripts/cfd/jbc/build_jbc_cases.py": 1,
    "scripts/cfd/jbc/build_self_propulsion.py": 1,
    "scripts/cfd/jbc/reduce_jbc.py": 1,
    "scripts/cfd/jbc/sample_wake.py": 1,
    "scripts/reports/build_well_tubulars_module_report.py": 1,
}


def test_every_known_command_is_collected():
    counts: dict[str, int] = {}
    for name, _ in COMMANDS:
        counts[name.split("#")[0]] = counts.get(name.split("#")[0], 0) + 1
    assert counts == EXPECTED_COUNTS


def test_virocon_crosscheck_is_collected_once_from_its_pilot():
    pilot = "scripts/oss_pilots/virocon_contour_crosscheck.py"
    sources = [name.partition("#")[0] for name, command in COMMANDS
               if shlex.split(command)[-2:] == ["python", pilot]]
    assert sources == [pilot]


# Review round 3: lines that put --no-project after another option, or put an option the
# old parser did not know before --with. Each must be collected and selected.
REORDERED = [
    "uv run --python 3.12 --no-project --with . python examples/cathodic_protection/"
    "run_edition_study.py",
    "uv run --no-project --exclude-newer 2026-12-01 --python 3.12 --with . python "
    "examples/cathodic_protection/run_edition_study.py",
    "uv run --no-project --index-url https://x --with . python x.py",
    "uv run --no-project --env-file .env.test --with . python x.py",
    "uv run --no-project --extra test --with . python x.py",
    "uv run --no-project -w . python x.py",
    "uv run -p 3.12 --no-project -w 'assetutilities @ git+x' python x.py",
    # #6156 follow-up: uv options before ``run``, the hidden alias, comma lists and ``./``.
    "uv -q run --no-project --with . python x.py",
    "uv --directory . run --no-project --with . python x.py",
    "uv run --no_workspace --with . python x.py",
    "uv run --no-project --with 'pyyaml,.' python x.py",
    "uv run --no-project --with ./ python x.py",
    "uv run --no-project --with './[test]' python x.py",
]


@pytest.mark.parametrize("command", REORDERED)
def test_reordered_unpinned_command_is_collected_and_fails(tmp_path, command):
    readme = tmp_path / "README.md"
    readme.write_text(f"Run:\n\n```bash\n{command}\n```\n", encoding="utf-8")
    assert _file_commands(readme) == [command]
    assert _installs_assetutilities(command) is True
    assert _pins_locked_wkhtmltopdf(command, "0.2") is False
    flag = next(flag for flag in NO_PROJECT_SPELLINGS if flag in command)
    pinned = command.replace(flag, f"{flag} --with wkhtmltopdf==0.2", 1)
    assert _pins_locked_wkhtmltopdf(pinned, "0.2") is True


@pytest.mark.parametrize("command", [
    "uv run --no-project --made-up-option x --with . python x.py",
    "uv run --no-project -Z --with . python x.py",
    "uv run --no-workspace --with . python x.py",
    "uv --made-up run --no-project --with . python x.py",
    "uv run --no-project --with 'unbalanced python x.py",
])
def test_unreadable_command_is_refused_not_skipped(command):
    with pytest.raises(ValueError):
        _installs_assetutilities(command)
    assert _selected(command) is True


@pytest.mark.parametrize("value", [None, 1, 0.5, float("nan"), True, b"uv run", ["uv", "run"]])
def test_non_text_command_is_refused(value):
    with pytest.raises(TypeError):
        _uv_run_options(value)


@pytest.mark.parametrize("command,expected", [
    ("uv run --no-project --with . python x.py", True),
    ("uv run --no-project --python 3.11 --with . python x.py", True),
    ("uv run --no-project --with-editable '.[test]' python -m pytest", True),
    ("@uv run --no-project --with-editable '.[test]' python -m pytest $(TEST_ARGS)", True),
    ("uv run --no-project --with 'assetutilities @ git+x' python", True),
    ("uv run --no-project --with pyyaml==6.0.2 python scripts/ci/fast_gate.py", False),
    ("uv run --no-sources --with 'assetutilities @ git+x' python", False),
    ("uv run --no-project --with pyyaml python x.py --with .", False),
    ("uv run --no-project --with 'pyyaml,numpy' python x.py", False),
    ("uv run --no-project --with ./scripts python x.py", False),
    ("uv pip install . && uv run --no-project python x.py", False),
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
    ("uv run --no-project --with 'wkhtmltopdf==0.2,.' python x.py", True),
    ("uv -q run --no-project --with wkhtmltopdf==0.2 --with . python x.py", True),
    ("uv --directory . run --no-project --with . python x.py", False),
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
    assert _file_commands(source) == ["uv run --no-project --with x==1 python a.py"]


def test_continued_requirement_list_keeps_both_pins(tmp_path):
    readme = tmp_path / "README.md"
    readme.write_text(
        "uv run --no-project --with . --with wkhtmltopdf==0.2,\\\n"
        "wkhtmltopdf==0.1 python -m pytest\n",
        encoding="utf-8",
    )
    command, = [cmd for cmd in _file_commands(readme) if _selected(cmd)]
    assert not _pins_locked_wkhtmltopdf(command, "0.2")
    assert _wkhtmltopdf_pins(command) == ["wkhtmltopdf==0.2", "wkhtmltopdf==0.1"]


def test_file_commands_requires_a_path():
    with pytest.raises(TypeError):
        _file_commands(float("nan"))


def test_make_recipe_continuation_exposes_conflicting_pin(tmp_path):
    makefile = tmp_path / "Makefile"
    makefile.write_text(
        "fast-check:\n"
        "\tuv run --no-project --with . --with wkhtmltopdf==0.2,\\\n"
        "\twkhtmltopdf==0.1 python -m pytest\n"
        "\tuv run --no-project --with . --with wkhtmltopdf==0.2 python -V\n",
        encoding="utf-8",
    )
    commands = [cmd for cmd in _file_commands(makefile) if _selected(cmd)]
    assert [_pins_locked_wkhtmltopdf(cmd, "0.2") for cmd in commands] == [False, True]
    assert _wkhtmltopdf_pins(commands[0]) == ["wkhtmltopdf==0.2", "wkhtmltopdf==0.1"]


@pytest.mark.parametrize("separator", [" ", "\t"])
def test_make_recipe_continuation_preserves_extra_whitespace(tmp_path, separator):
    makefile = tmp_path / "Makefile"
    makefile.write_text(
        "fast-check:\n"
        "\tuv run --no-project --with .\\\n"
        f"\t{separator}--with wkhtmltopdf==0.\\\n"
        "\t2 python -V\n",
        encoding="utf-8",
    )
    command, = _file_commands(makefile)
    assert _installs_assetutilities(command)
    assert _pins_locked_wkhtmltopdf(command, "0.2")


# Review round 2 of #9702, point 1: uv keeps a comma that comes before a version operator
# (crates/uv-cli/src/comma.rs), so ``wkhtmltopdf==0.2,!=0.2`` is one requirement, which
# excludes 0.2, and must not read as the pin ``wkhtmltopdf==0.2``.
@pytest.mark.parametrize("value,expected", [
    ("flask", ["flask"]),
    ("flask,anyio", ["flask", "anyio"]),
    ("flask,,anyio", ["flask", "anyio"]),
    ("psycopg[binary,pool]", ["psycopg[binary,pool]"]),
    ("psycopg[binary,pool], flask", ["psycopg[binary,pool]", "flask"]),
    ("requests>=2.1,<3", ["requests>=2.1,<3"]),
    ("requests>=2.1,<3, flask", ["requests>=2.1,<3", "flask"]),
    ("wkhtmltopdf==0.2,!=0.2", ["wkhtmltopdf==0.2,!=0.2"]),
    ("wkhtmltopdf==0.2, ~=0.2", ["wkhtmltopdf==0.2, ~=0.2"]),
    ("wkhtmltopdf==0.2,.", ["wkhtmltopdf==0.2", "."]),
    ("", []),
])
def test_with_value_splits_like_uv(value, expected):
    assert _with_values([("--with", value)]) == expected


@pytest.mark.parametrize("command", [
    "uv run --no-project --with 'wkhtmltopdf==0.2,!=0.2' --with-editable '.[test]' "
    "python -m pytest",
    "uv run --no-project --with 'wkhtmltopdf==0.2,<0.2' --with . python x.py",
    "uv run --no-project --with 'wkhtmltopdf==0.2, >0.2,.' python x.py",
])
def test_contradictory_constraint_is_not_a_pin(command):
    assert _installs_assetutilities(command) is True
    assert _pins_locked_wkhtmltopdf(command, "0.2") is False


# Review round 2 of #9702, point 2: a workflow ``run:`` value is one YAML scalar; a folded
# (``>-``) scalar spreads one command over several lines, so the options on every line count.
WORKFLOW = """name: t
on: push
jobs:
  j:
    runs-on: ubuntu-latest
    steps:
      - name: folded
        run: >-
          uv run --no-project --python 3.12 --with 'wkhtmltopdf==0.2' --with-editable '.[test]'
          --with huggingface_hub{extra}
          python -m pytest tests/x.py -q
      - name: literal
        run: |
          echo start
          uv run --no-project --with 'wkhtmltopdf==0.2' \\
            --with . python x.py
"""


def test_folded_workflow_command_is_read_whole(tmp_path):
    workflow = tmp_path / "w.yml"
    workflow.write_text(WORKFLOW.format(extra=""), encoding="utf-8")
    folded, literal = _file_commands(workflow)
    assert folded == ("uv run --no-project --python 3.12 --with 'wkhtmltopdf==0.2' "
                      "--with-editable '.[test]' --with huggingface_hub "
                      "python -m pytest tests/x.py -q")
    assert literal == "uv run --no-project --with 'wkhtmltopdf==0.2' --with . python x.py"
    assert _pins_locked_wkhtmltopdf(folded, "0.2") is True
    assert _pins_locked_wkhtmltopdf(literal, "0.2") is True


def test_folded_workflow_second_line_pin_is_checked(tmp_path):
    workflow = tmp_path / "w.yml"
    workflow.write_text(WORKFLOW.format(extra=" --with wkhtmltopdf==0.1"), encoding="utf-8")
    folded = _file_commands(workflow)[0]
    assert "--with wkhtmltopdf==0.1" in folded
    assert _wkhtmltopdf_pins(folded) == ["wkhtmltopdf==0.2", "wkhtmltopdf==0.1"]
    assert _pins_locked_wkhtmltopdf(folded, "0.2") is False


def test_guarded_workflow_command_is_the_whole_run_value():
    import yaml
    rel = ".github/workflows/capability-datasets-published.yml"
    runs = [step["run"] for job in yaml.safe_load((ROOT / rel).read_text())["jobs"].values()
            for step in job.get("steps", []) if "uv run" in step.get("run", "")]
    assert [command for name, command in COMMANDS if name.startswith(rel)] == [
        " ".join(run.split()) for run in runs]


PINNED = "uv -q run --no-project --with wkhtmltopdf==0.2 --with . python -V"
UNPINNED = "uv run --no-project --with . python -m pytest"


def test_one_pin_cannot_cover_two_invocations():
    assert not _pins_locked_wkhtmltopdf(f"{PINNED} && {UNPINNED}", "0.2")


@pytest.mark.parametrize("operator", [" && ", "||", ";", "|", "&"])
def test_docstring_checks_each_invocation(tmp_path, operator):
    source = tmp_path / "README.md"
    first = PINNED + r""" '&&' "a;b|c" \&"""
    source.write_text(f"{first}{operator}{UNPINNED} # && {PINNED}\n", encoding="utf-8")
    commands = _file_commands(source)
    assert commands == [first, UNPINNED]
    assert [_pins_locked_wkhtmltopdf(cmd, "0.2") for cmd in commands] == [True, False]


def test_folded_workflow_checks_each_invocation(tmp_path):
    workflow = tmp_path / "w.yml"
    workflow.write_text(f"run: >-\n  {PINNED} &&\n  {UNPINNED}\n", encoding="utf-8")
    commands = _file_commands(workflow)
    assert commands == [PINNED, UNPINNED]
    assert [_pins_locked_wkhtmltopdf(cmd, "0.2") for cmd in commands] == [True, False]


@pytest.mark.parametrize("locked", [None, True, float("nan"), "0.2,!=0.2"])
def test_invalid_locked_version_is_refused(locked):
    with pytest.raises((TypeError, ValueError)):
        _pins_locked_wkhtmltopdf(PINNED, locked)


def test_agents_command_checks_later_install(monkeypatch):
    command = f"uv run --no-project --with pytest python -V && {UNPINNED}"
    monkeypatch.setitem(globals(), "_agents_test_command", lambda: command)
    assert [cmd for name, cmd in _commands() if name == "AGENTS.md test_command"] == [UNPINNED]


def test_agents_command_keeps_mixed_case_install(monkeypatch):
    first = (
        "uv run --no-project --with 'AssetUtilities @ "
        "git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1' "
        "python -c 'import assetutilities'"
    )
    second = "uv run --no-project --with . --with wkhtmltopdf==0.2 python -m pytest"
    monkeypatch.setitem(globals(), "_agents_test_command", lambda: f"{first} && {second}")
    commands = [cmd for name, cmd in _commands() if name == "AGENTS.md test_command"]
    assert [_pins_locked_wkhtmltopdf(cmd, "0.2") for cmd in commands] == [False, True]
    assert commands == [first, second]


@pytest.mark.parametrize("redirect", ["2>uv.log", "2>&1", "&>uv.log", "<input"])
def test_redirection_cannot_hide_a_conflicting_pin(tmp_path, redirect):
    readme = tmp_path / "README.md"
    command = (
        "uv run --no-project --with . --with wkhtmltopdf==0.2,pytest "
        f"{redirect} --with wkhtmltopdf==0.1 python -m pytest"
    )
    readme.write_text(command, encoding="utf-8")
    candidate, = [cmd for cmd in _file_commands(readme) if _selected(cmd)]
    with pytest.raises(ValueError, match="redirection"):
        _pins_locked_wkhtmltopdf(candidate, "0.2")
    assert _pins_locked_wkhtmltopdf(f"{PINNED} '{redirect}'", "0.2")


def test_agents_command_checks_parenthesized_pipeline(monkeypatch):
    command = f"{PINNED} && ({UNPINNED} | tee results.log)"
    monkeypatch.setitem(globals(), "_agents_test_command", lambda: command)
    assert [cmd for name, cmd in _commands() if name == "AGENTS.md test_command"] == [
        PINNED, UNPINNED]
    assert not _pins_locked_wkhtmltopdf(command, "0.2")


def test_make_variable_does_not_hide_a_conflicting_pin(tmp_path):
    makefile = tmp_path / "Makefile"
    prefix = "uv run --no-project --with . --with wkhtmltopdf==0.2"
    first = f"{prefix} --python $(PYTHON) --with wkhtmltopdf==0.1 python -m pytest"
    second = f"{prefix} python -V"
    makefile.write_text(
        f"PYTHON = 3.12\nfast-check:\n\t{first}\n\t{second}\n", encoding="utf-8"
    )
    commands = [cmd for cmd in _file_commands(makefile) if _selected(cmd)]
    assert [_pins_locked_wkhtmltopdf(cmd, "0.2") for cmd in commands] == [False, True]
    assert commands == [first, second]


@pytest.mark.parametrize("expression", [
    "--python $(strip $(PYTHON))", "--python $(PYTHON", "$(FLAGS)", "${FLAGS}",
])
def test_unsupported_make_expression_cannot_truncate_options(expression):
    command = (
        "uv run --no-project --with . --with wkhtmltopdf==0.2 "
        f"{expression} --with wkhtmltopdf==0.1 python -V"
    )
    with pytest.raises(ValueError, match="unsupported"):
        _pins_locked_wkhtmltopdf(command, "0.2")
    assert _shell_commands(f"{PINNED} # {expression}") == [PINNED]


@pytest.mark.parametrize("url", [
    "git+https://example.org/repo#subdirectory=libs/pkg",
    r"git+https://example.org/repo?x=1\&#subdirectory=libs/pkg",
])
def test_dependency_fragment_does_not_hide_a_conflicting_pin(url):
    command = (
        "uv run --no-project --with . --with wkhtmltopdf==0.2,pytest "
        f"--with {url} --with wkhtmltopdf==0.1 python -m pytest"
    )
    assert _wkhtmltopdf_pins(command) == ["wkhtmltopdf==0.2", "wkhtmltopdf==0.1"]
    assert not _pins_locked_wkhtmltopdf(command, "0.2")


def test_quoted_global_option_does_not_hide_second_invocation():
    second = 'uv --directory "dir && name" run --no-project --with . python -V'
    assert _shell_commands(f"{PINNED} && {second}") == [PINNED, second]
    assert not _pins_locked_wkhtmltopdf(f"{PINNED} && {second}", "0.2")
