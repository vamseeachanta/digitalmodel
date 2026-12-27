"""Regression checks for the manifest CLI and its generated tests."""

import re
import runpy
import subprocess
import sys

import pytest
import yaml

from scripts.reusable import orcaflex_test_tools as tools

EXAMPLES = tools.ROOT / "examples/orcaflex_test_tools"
CONTRACTS = (EXAMPLES / "contracts.yaml").read_text(encoding="utf-8")


def run(tmp_path, command, text, *options):
    manifest = tmp_path / "manifest.yaml"
    manifest.write_text(text, encoding="utf-8")
    tools.main([command, str(manifest), *options], root=tmp_path)


def test_generated_contracts_run_offline_and_repeat(tmp_path):
    output = tmp_path / "examples/orcaflex_test_tools/test_contracts.py"
    output.parent.mkdir(parents=True)
    run(tmp_path, "generate", CONTRACTS, "--dry")
    assert not output.exists()
    run(tmp_path, "generate", CONTRACTS)
    before = output.read_bytes(), output.stat().st_mtime_ns
    run(tmp_path, "generate", CONTRACTS)
    assert (output.read_bytes(), output.stat().st_mtime_ns) == before
    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", "-p", "no:cacheprovider", str(output)],
        cwd=tools.ROOT,
        capture_output=True,
        text=True,
        encoding="utf-8",
        timeout=55,
    )
    assert result.returncode == 0, result.stdout + result.stderr
    assert "18 passed" in result.stdout


@pytest.mark.parametrize(
    "source, replacement",
    [
        ("test_contracts.py", "../test_escape.py"),
        ("03_environment.yml", "../unexpected.yml"),
        ("rel: 2.0e-6", "abs: -1"),
        ("rel: 2.0e-6", "rel: .inf"),
        ("expected: 1.5", "expected: .nan"),
        ("expected: 1.5", "expected: 1.5, expected: 2"),
        ("expected: 1.5", "waiver: approved"),
        ("slwr_cases.to_modular_spec", "slwr_cases.missing"),
        ("slwr_cases.to_modular_spec", "os.system('command')"),
        ("invocations.worker", "invocations.missing"),
        ("requested: 2", "requested: true"),
        ("native_default: 8", "native_default: 2"),
        ("invalid_failure: raises", "invalid_failure: skip"),
        ("run_to_sim.OrcFxAPI", "run_to_sim.missing"),
    ],
)
def test_refuses_invalid_manifest_before_writing(tmp_path, source, replacement, capsys):
    directory = tmp_path / "examples/orcaflex_test_tools"
    directory.mkdir(parents=True)
    with pytest.raises(SystemExit, match="2"):
        run(tmp_path, "generate", CONTRACTS.replace(source, replacement))
    assert "error:" in capsys.readouterr().err
    assert not list(tmp_path.rglob("*.py"))


def test_refuses_existing_handwritten_file_and_symlink(tmp_path):
    output = tmp_path / "examples/orcaflex_test_tools/test_contracts.py"
    output.parent.mkdir(parents=True)
    output.write_text("# hand-written\n", encoding="utf-8")
    with pytest.raises(SystemExit, match="2"):
        run(tmp_path, "generate", CONTRACTS)
    link = output.with_name("test_link.py")
    link.symlink_to(output)
    with pytest.raises(SystemExit, match="2"):
        run(tmp_path, "generate", CONTRACTS.replace(output.name, link.name))
    assert output.read_text(encoding="utf-8") == "# hand-written\n"


@pytest.mark.parametrize("action", ["LoadData", "CalculateStatics", "RunSimulation"])
def test_mismatch_after_load_or_solve_is_a_failure(tmp_path, monkeypatch, action):
    from digitalmodel.solvers.orcaflex import run_to_sim

    case = tools.Contracts.model_validate(yaml.safe_load(CONTRACTS)).threads[0]

    def broken_runner(runner, **kwargs):
        model = run_to_sim.OrcFxAPI.Model(threadCount=kwargs["solver_threads"])
        assert model.threadCount != kwargs["solver_threads"]
        getattr(model, action)(*(["case"] if action == "LoadData" else []))
        return {"success": False, "error": "8 != 2"}

    with pytest.raises(AssertionError):
        tools.check_threads(
            case, broken_runner, None, "mismatch", monkeypatch, tmp_path
        )


@pytest.fixture
def inventory(tmp_path):
    config = yaml.safe_load((EXAMPLES / "evidence.yaml").read_text(encoding="utf-8"))
    template = tools.ROOT / config["page"]
    page = tmp_path / template.name
    page.write_bytes(template.read_bytes())
    tests = tmp_path / "cases"
    tests.mkdir()
    package = tmp_path / "src/digitalmodel"
    package.mkdir(parents=True)
    (package / "helper.py").write_text(
        "import requests\nimport OrcFxAPI\n", encoding="utf-8"
    )
    (tests / "test_b.py").write_text("import digitalmodel.helper\n", encoding="utf-8")
    (tests / "test_a.py").write_text(
        "raise RuntimeError('must not execute')\n", encoding="utf-8"
    )
    (tests / "test_c.py").write_text("__import__(unknown)\n", encoding="utf-8")
    (tests / "test_d.py").write_text("import socket\n", encoding="utf-8")
    return page, yaml.safe_dump(dict(config, test_dir="cases", page=page.name))


def test_static_refresh_preserves_other_content_and_repeats(tmp_path, inventory):
    page, manifest = inventory
    original = page.read_bytes()
    run(tmp_path, "evidence", manifest, "--dry")
    assert page.read_bytes() == original
    run(tmp_path, "evidence", manifest)
    text = page.read_text(encoding="utf-8")
    assert re.findall(r'data-test-file="([^"]+)" data-test-status="([^"]+)"', text) == [
        ("test_a.py", "offline"),
        ("test_b.py", "interface-dependent external-service-dependent"),
        ("test_c.py", "untraced"),
        ("test_d.py", "external-service-dependent"),
    ]
    assert (
        "Test file counts: 4 files; 1 offline, 1 untraced,\n1 interface-dependent, "
        "2 external-service-dependent (1 also interface-dependent)." in text
    )
    assert (
        text.split("Test file counts:")[0]
        == original.decode().split("Test file counts:")[0]
    )
    assert text.rsplit("</table>", 1)[1] == original.decode().rsplit("</table>", 1)[1]
    before = page.read_bytes(), page.stat().st_mtime_ns
    run(tmp_path, "evidence", manifest)
    assert (page.read_bytes(), page.stat().st_mtime_ns) == before


@pytest.mark.parametrize(
    "extra", ["waiver: true", "status: offline", "import_roots: []"]
)
def test_no_inventory_overrides(tmp_path, inventory, extra):
    page, manifest = inventory
    before = page.read_bytes()
    with pytest.raises(SystemExit, match="2"):
        run(tmp_path, "evidence", manifest + extra + "\n")
    assert page.read_bytes() == before


def test_does_not_erase_unrecognised_rows(tmp_path, inventory):
    page, manifest = inventory
    edited = page.read_text(encoding="utf-8").replace(
        tools.HEADER_ROW, tools.HEADER_ROW + "\n<tr><td>review pending</td></tr>"
    )
    page.write_text(edited, encoding="utf-8")
    with pytest.raises(SystemExit, match="2"):
        run(tmp_path, "evidence", manifest)
    assert page.read_text(encoding="utf-8") == edited


def test_wrong_pin_fails_without_rewriting_the_manifest(tmp_path):
    from digitalmodel.riser_database import flexible_jumper_cases as jumper

    source = CONTRACTS.replace("expected: Power law", "expected: wrong method")
    manifest = tmp_path / "contracts.yaml"
    manifest.write_text(source, encoding="utf-8")
    output = tmp_path / "examples/orcaflex_test_tools/test_contracts.py"
    output.parent.mkdir(parents=True)
    tools.main(["generate", str(manifest)], root=tmp_path)
    generated = runpy.run_path(str(output))
    fixture = jumper.expand_cases(
        jumper.load_jumper_rows(jumper.DATABASE_DIR),
        sea_states=[{"name": "source"}],
        vessel_offsets_m=[0.0],
    )[0]
    with pytest.raises(AssertionError, match="wrong method"):
        tools.check_includes(
            generated["case_0"], fixture, generated["target_0"], tmp_path
        )
    assert manifest.read_text(encoding="utf-8") == source


def test_concurrent_page_edit_is_preserved(tmp_path, inventory, monkeypatch):
    page, manifest = inventory
    original = tools.classify

    def concurrent_edit(root, spec):
        page.write_text("concurrent edit", encoding="utf-8")
        return original(root, spec)

    monkeypatch.setattr(tools, "classify", concurrent_edit)
    with pytest.raises(SystemExit, match="2"):
        run(tmp_path, "evidence", manifest)
    assert page.read_text(encoding="utf-8") == "concurrent edit"
