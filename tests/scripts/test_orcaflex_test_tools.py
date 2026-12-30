"""Regression checks for the manifest CLI and its generated tests."""

import re
import runpy
import subprocess
import sys
from datetime import date, datetime, time, timedelta
from pathlib import PureWindowsPath

import numpy as np
import pytest
import yaml

from digitalmodel.common import validate
from digitalmodel.riser_database import flexible_jumper_cases, slwr_cases
from scripts.reusable import orcaflex_test_tools as tools
from tests.riser_database.test_flexible_jumper_lumped_can_7302 import case as a03_case
from tests.riser_database.test_slwr_flexjoint_bridge_7290 import case as a05_case

__all__ = ["a03_case", "a05_case"]

EXAMPLES = tools.ROOT / "examples/orcaflex_test_tools"
CONTRACTS = (EXAMPLES / "contracts.yaml").read_text(encoding="utf-8")
MODULAR = tools.ROOT / "docs/domains/orcaflex/examples/modular"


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


def test_a03_jumper_matches_converted_current(a03_case, tmp_path):
    """Use the production jumper fixture and finite nonnegative speeds in m/s."""
    sources = a03_case["sources"]
    assert sources["row_id"] == "orcina-a03-production-jumper"
    assert sources["line_name"] == "Product N Out"
    source = MODULAR / "A03/A03 Jumper to high tower/includes"
    contracts = tools.Contracts.model_validate(yaml.safe_load(CONTRACTS))
    case = next(c for c in contracts.includes if c.id == "a03-jumper")
    tools.check_includes(
        case, a03_case, flexible_jumper_cases.to_modular_spec, tmp_path
    )

    current = a03_case["environment"]["current"]
    assert current["profile"] == "power_law"
    speed = validate.non_negative("surface_speed_m_s", current["surface_speed_m_s"])
    assert speed == 1.5
    generated = tmp_path / "model/includes"
    for directory in (source, generated):
        text = (directory / "03_environment.yml").read_text(encoding="utf-8")
        env = yaml.load(text, Loader=tools.StrictLoader)["Environment"]
        assert env["VerticalCurrentVariationMethod"] == "Power law"
        assert (
            validate.non_negative("surface speed", env["CurrentSpeedAtSurface"])
            == speed
        )

    text = (generated / "07_riser_lines.yml").read_text(encoding="utf-8")
    (line,) = yaml.load(text, Loader=tools.StrictLoader)["Lines"]
    assert line["Name"] == "Flexible jumper"
    connections = next(v for k, v in line.items() if k.startswith("Connection, "))
    assert connections[1][0] == "Fixed"


def test_a05_flexjoint_angle_index(a05_case, tmp_path):
    """Use the FPSO lazy-wave fixture and finite nonnegative angles in degrees."""
    assert a05_case["sources"]["row_id"] == "orcina-a05-slwr-fpso"
    source = MODULAR / "A05/A05 Lazy wave with FPSO/includes"
    contracts = tools.Contracts.model_validate(yaml.safe_load(CONTRACTS))
    case = next(c for c in contracts.includes if c.id == "a05-lazy-wave")
    tools.check_includes(case, a05_case, slwr_cases.to_modular_spec, tmp_path)

    joint = a05_case["geometry"]["end_a_bending_stiffness"]
    angles = validate.non_negative_values("angle_deg", joint["angle_deg"])
    assert angles.shape == (25,)
    # A05 02_var_data.yml lines 84-112: five angles from 0 to 0.08,
    # then nine from 0.1 to 0.9. The next pair is at index 5 + 9 = 14.
    assert np.flatnonzero(angles == 1.0).tolist() == [14]
    for directory in (source, tmp_path / "model/includes"):
        text = (directory / "02_var_data.yml").read_text(encoding="utf-8")
        data = yaml.load(text, Loader=tools.StrictLoader)["VariableData"]
        (table,) = data["Bendingconnectionstiffness"]
        assert table["Name"] == "Flexjoint Stiffness"
        pairs = table["IndependentValue, DependentValue"]
        column = validate.non_negative_values("angle", [angle for angle, _ in pairs])
        np.testing.assert_array_equal(column, angles)


def test_optimized_generated_tests_fail_on_wrong_pins(tmp_path):
    output = tmp_path / "examples/orcaflex_test_tools/test_contracts.py"
    output.parent.mkdir(parents=True)
    wrong = (
        CONTRACTS.replace("expected: 1.5", "expected: 999")
        .replace("expected: 1.0", "expected: 2.0")
        .replace("success: true", "success: WRONG")
    )
    run(tmp_path, "generate", wrong)
    result = subprocess.run(
        [
            sys.executable,
            "-O",
            "-m",
            "pytest",
            "-q",
            "-p",
            "no:cacheprovider",
            str(output),
            "-k",
            "a03 or a05 or run-to-sim-explicit",
        ],
        cwd=tools.ROOT,
        capture_output=True,
        text=True,
        encoding="utf-8",
        timeout=55,
    )
    assert result.returncode == 1, result.stdout + result.stderr
    assert "3 failed" in result.stdout
    for reason in ("expected 999", "expected 2.0", "WRONG"):
        assert reason in result.stdout


def test_fake_simulation_cannot_write_outside_test_directory(tmp_path, monkeypatch):
    from digitalmodel.solvers.orcaflex import run_to_sim

    case = tools.Contracts.model_validate(yaml.safe_load(CONTRACTS)).threads[0]
    outside = tmp_path / "outside.sim"

    def save_elsewhere(runner, **kwargs):
        model = run_to_sim.OrcFxAPI.Model(threadCount=kwargs["solver_threads"])
        model.SaveSimulation(outside)

    with pytest.raises(AssertionError, match="outside"):
        tools.check_threads(
            case, save_elsewhere, None, "explicit", monkeypatch, tmp_path / "allowed"
        )
    assert not outside.exists()


def test_refuses_non_numeric_inputs_before_coercion():
    thread = yaml.safe_load(CONTRACTS)["threads"][0]
    for bad in (
        True,
        np.bool_(True),
        np.ma.masked,
        np.ma.array(1, mask=True),
        np.ma.masked_all((3, 1)),
        np.full((3, 1), np.nan),
        float("nan"),
        None,
        timedelta(days=1),
        np.timedelta64(1, "ns"),
        date.min,
        time.min,
        datetime.min,
        np.datetime64("NaT"),
        1 + 0j,
        np.complex64(0),
        "bad",
    ):
        for key in ("requested", "native_default"):
            with pytest.raises((TypeError, ValueError)):
                tools.Threads.model_validate({**thread, key: bad})
        for key in ("abs", "rel"):
            with pytest.raises((TypeError, ValueError)):
                tools.Assertion(path=["k"], expected=1, **{key: bad})
        if not isinstance(bad, str):
            with pytest.raises((TypeError, ValueError)):
                tools.Assertion(path=["k", bad], expected=1)
        # YAML has separate literal text, boolean and null expectations.
        if type(bad) not in (str, bool, type(None)):
            with pytest.raises((TypeError, ValueError)):
                tools.Assertion(path=["k"], expected=bad)
            with pytest.raises((TypeError, ValueError)):
                tools.Threads.model_validate({**thread, "invalid": [bad]})


def test_numpy_integer_counts_indices_and_exact_pins():
    thread = yaml.safe_load(CONTRACTS)["threads"][0]
    case = tools.Threads.model_validate({**thread, "requested": np.int32(2)})
    assert type(case.requested) is int and case.requested == 2
    pin = tools.Assertion(path=["k", np.int32(0)], expected=np.int64(2**53 + 1))
    assert pin.path == ["k", 0] and type(pin.path[1]) is int
    assert pin.expected == 2**53 + 1


def test_thread_mode_accepts_only_named_modes_and_valid_indices(tmp_path, monkeypatch):
    case = tools.Contracts.model_validate(yaml.safe_load(CONTRACTS)).threads[0]

    def reject_zero(runner, **kwargs):
        assert kwargs["solver_threads"] == 0
        raise ValueError("solver_threads must be positive")

    tools.check_threads(case, reject_zero, None, np.int32(0), monkeypatch, tmp_path)
    for bad in (
        True,
        np.bool_(True),
        -1,
        len(case.invalid),
        np.timedelta64(1),
        None,
        "bad",
    ):
        with pytest.raises((TypeError, ValueError)):
            tools.check_threads(case, reject_zero, None, bad, monkeypatch, tmp_path)


@pytest.mark.parametrize(
    "field, wrong", [("success", 1), ("solver_threads_requested", True)]
)
def test_boolean_and_thread_count_are_distinct(tmp_path, monkeypatch, field, wrong):
    from digitalmodel.solvers.orcaflex import run_to_sim

    thread = yaml.safe_load(CONTRACTS)["threads"][0]
    case = tools.Threads.model_validate({**thread, "requested": 1})

    def invoke(runner, **kwargs):
        model = run_to_sim.OrcFxAPI.Model(threadCount=kwargs["solver_threads"])
        observed = model.threadCount
        model.CalculateStatics()
        result = {
            "success": True,
            "solver_threads": observed,
            "solver_threads_requested": 1,
        }
        result[field] = wrong
        return result

    with pytest.raises(AssertionError):
        tools.check_threads(case, invoke, None, "explicit", monkeypatch, tmp_path)


def test_windows_rooted_path_cannot_change_the_destination(monkeypatch):
    # Model a Windows drive with no symlinks, including on POSIX CI.
    monkeypatch.setattr(tools, "Path", PureWindowsPath)
    monkeypatch.setattr(PureWindowsPath, "resolve", lambda self: self, raising=False)
    root = PureWindowsPath("D:/workspace")
    assert tools.local(root, "examples/test_file.py") == root / "examples/test_file.py"
    with pytest.raises(ValueError, match="repository-relative"):
        tools.local(root, "/examples/test_file.py")


@pytest.mark.parametrize("name", ["D:/examples/test_file.py", "D:page.html"])
def test_rejects_drive_paths_on_any_host(tmp_path, name):
    with pytest.raises(ValueError, match="repository-relative"):
        tools.local(tmp_path, name)


def test_resolved_target_must_stay_in_repository(tmp_path):
    root = tmp_path / "repo"
    root.mkdir()
    (root / "examples").symlink_to(tmp_path, target_is_directory=True)
    with pytest.raises(ValueError, match="outside"):
        tools.local(root, "examples/test_file.py")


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


@pytest.mark.parametrize(
    "label, edited",
    [
        ("offline", "offline, fixture-dependent"),
        ("offline", "untraced"),
        ("interface-dependent, external-service-dependent", "interface-dependent"),
        ("offline", " "),
    ],
)
def test_refuses_edited_status_cells(tmp_path, inventory, label, edited):
    page, manifest = inventory
    run(tmp_path, "evidence", manifest)
    original = page.read_bytes()
    changed = original.replace(
        f"<td>{label}</td>".encode(), f"<td>{edited}</td>".encode()
    )
    assert changed != original
    page.write_bytes(changed)
    with pytest.raises(SystemExit, match="2"):
        run(tmp_path, "evidence", manifest)
    assert page.read_bytes() == changed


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
