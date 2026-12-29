"""Exercise the CLI, its generated tests and patches on disposable copies."""

import importlib.util
import os
import subprocess
import sys
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reusable/refusal_tests.py"
EXAMPLES = ROOT / "examples/refusal_tests"
INPUTS = {
    "rejections": EXAMPLES / "scalar_cases.yaml",
    "guards": EXAMPLES / "scalar_guards.yaml",
    "collisions": EXAMPLES / "case_generators.yaml",
}


def cli(mode, manifest, *args, cwd=ROOT, success=True):
    result = subprocess.run(
        [sys.executable, SCRIPT, mode, manifest, *args],
        cwd=cwd,
        capture_output=True,
        text=True,
        encoding="utf-8",
    )
    if success:
        assert result.returncode == 0, result.stderr
    else:
        assert result.returncode != 0
        assert "error:" in result.stderr and "Traceback" not in result.stderr
        assert not result.stdout
    return result


@pytest.mark.parametrize("mode", INPUTS)
def test_dry_repeat_and_protect_existing_output(tmp_path, mode):
    output = tmp_path / "result"
    args = (mode, INPUTS[mode], "-o", output)
    preview = cli(*args, "--dry").stdout
    assert preview and not output.exists()
    cli(*args)
    assert output.read_bytes() == preview.encode()
    stamp = output.stat().st_mtime_ns
    cli(*args)
    assert output.stat().st_mtime_ns == stamp
    output.write_text("independent edits", encoding="utf-8")
    cli(*args, success=False)
    assert output.read_text(encoding="utf-8") == "independent edits"


def test_real_generated_suites(tmp_path):
    for mode in ("rejections", "collisions"):
        cli(mode, INPUTS[mode], "-o", tmp_path / f"test_{mode}.py")
    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", "-p", "no:cacheprovider", str(tmp_path)],
        cwd=ROOT,
        capture_output=True,
        text=True,
        env={
            **os.environ,
            "PYTEST_DISABLE_PLUGIN_AUTOLOAD": "1",
            "PYTEST_ADDOPTS": "",
            "PYTHONPATH": str(ROOT / "src"),
        },
    )
    assert result.returncode == 0, result.stdout + result.stderr
    assert "74 passed" in result.stdout


def apply_patch(directory, patch, path):
    subprocess.run(
        ["git", "apply", "--no-index", "-"],
        input=patch.encode(),
        check=True,
        cwd=directory,
        env={**os.environ, "GIT_CEILING_DIRECTORIES": str(directory.parent)},
    )
    spec = importlib.util.spec_from_file_location("patched", path)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def test_real_guard_patch_preserves_calculations(tmp_path):
    relative = Path("src/digitalmodel/marine_ops/barge_environmental_loads.py")
    path = tmp_path / relative
    path.parent.mkdir(parents=True)
    original = (ROOT / relative).read_bytes()
    path.write_bytes(original)
    patch = cli("guards", INPUTS["guards"], cwd=tmp_path).stdout
    assert path.read_bytes() == original
    assert not any(
        line.startswith("-") and not line.startswith("---")
        for line in patch.splitlines()
    )
    module = apply_patch(tmp_path, patch, path)
    # Synthetic identities at zero heading and unit displaced volume.
    assert module.force_at_heading(2, 3, 0) == 2
    assert module.metacentric_radius(4, 1) == 4
    with pytest.raises(ValueError, match="heading_rad"):
        module.force_at_heading(2, 3, float("inf"))
    with pytest.raises(TypeError, match="displaced_volume"):
        module.metacentric_radius(4, True)
    cli("guards", INPUTS["guards"], cwd=tmp_path, success=False)


def test_bounds_and_docstring(tmp_path):
    path = tmp_path / "model.py"
    path.write_text(
        'def f(x, *, y):\n    """Sum."""\n    return x + y\n', encoding="utf-8"
    )
    manifest = tmp_path / "rules.yaml"
    manifest.write_text(
        """cases:
  - callable: model.f
    parameters:
      x: {rule: in_range, label: fraction, low: 0, high: 1, high_inclusive: false}
      y: {rule: non_negative, label: offset}
""",
        encoding="utf-8",
    )
    patch = cli("guards", manifest, cwd=tmp_path).stdout
    module = apply_patch(tmp_path, patch, path)
    assert module.f.__doc__ == "Sum."
    assert module.f(0, y=1) == 1
    with pytest.raises(ValueError, match="fraction"):
        module.f(1, y=1)
    with pytest.raises(ValueError, match="offset"):
        module.f(0, y=-1)


@pytest.mark.parametrize(
    ("mode", "before", "after"),
    [
        ("rejections", "pipes.0.od_m", "pipes.1.od_m"),
        ("rejections", "raises: ValueError", "raises: Exception"),
        ("rejections", "raises: ValueError", "raises: UnknownError"),
        ("rejections", "raises: ValueError", "waiver: true"),
        ("rejections", "match: positive", 'match: "["'),
        ("rejections", "[float, int]", "[int]"),
        ("rejections", "r_outer: 1.0", "unknown: 1.0"),
        ("rejections", "coaxial_current_per_length", "no_such_target"),
        ("guards", "rule: positive", "rule: in_range"),
        ("guards", "rule: finite", "rule: real"),
        ("guards", "heading_rad:", "typo:"),
        ("collisions", "policy: reject", "policy: skip"),
        ("collisions", "count: 2", "count: true"),
        ("collisions", "directory: directory", "directory: cases"),
    ],
)
def test_bad_row_leaves_no_output(tmp_path, mode, before, after):
    source = INPUTS[mode].read_text(encoding="utf-8")
    assert before in source
    manifest = tmp_path / "bad.yaml"
    manifest.write_text(source.replace(before, after, 1), encoding="utf-8")
    output = tmp_path / "result"
    cli(mode, manifest, "-o", output, success=False)
    assert not output.exists()


@pytest.mark.parametrize(
    "data",
    [
        None,
        "cases: []",
        "cases: []\ncases: []",
        "cases: &items [*items]",
        "!!python/name:os.system",
    ],
)
def test_bad_yaml(tmp_path, data):
    manifest = tmp_path / "input.yaml"
    if data is not None:
        manifest.write_text(data, encoding="utf-8")
    cli("rejections", manifest, success=False)


def test_ambiguous_function(tmp_path):
    (tmp_path / "model.py").write_text(
        "def f(x):\n    return x\n" * 2, encoding="utf-8"
    )
    manifest = tmp_path / "guards.yaml"
    manifest.write_text(
        """cases:
  - callable: model.f
    parameters: {x: {rule: finite, label: input}}
""",
        encoding="utf-8",
    )
    assert "ambiguous" in cli("guards", manifest, cwd=tmp_path, success=False).stderr


def test_partial_write_is_detected(tmp_path):
    (tmp_path / "writer.py").write_text(
        """def write(cases, directory):
    directory.mkdir()
    (directory / 'partial').touch()
    raise ValueError('duplicate')
""",
        encoding="utf-8",
    )
    data = yaml.safe_load(INPUTS["collisions"].read_text(encoding="utf-8"))
    writer = data["cases"][-1]
    writer["callable"] = "writer.write"
    writer["scenarios"] = [
        dict(writer["scenarios"][0], raises="ValueError", match="duplicate")
    ]
    manifest = tmp_path / "writer.yaml"
    manifest.write_text(yaml.safe_dump({"cases": [writer]}), encoding="utf-8")
    tests = tmp_path / "test_writer.py"
    cli("collisions", manifest, "-o", tests, cwd=tmp_path)
    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", str(tests), "-k", "duplicate"],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        env={**os.environ, "PYTEST_DISABLE_PLUGIN_AUTOLOAD": "1", "PYTEST_ADDOPTS": ""},
    )
    assert result.returncode == 1 and "assert not" in result.stdout, result.stdout


def test_generator_body_is_consumed_inside_raises(tmp_path):
    (tmp_path / "model.py").write_text(
        """def expand(rows):
    for row in rows:
        yield row
    if len(rows) > 1:
        raise ValueError("duplicate")
""",
        encoding="utf-8",
    )
    manifest = tmp_path / "generators.yaml"
    manifest.write_text(
        """cases:
  - callable: model.expand
    kwargs: {rows: [a]}
    scenarios:
      - name: repeated
        axes: {rows: [a, a]}
        policy: reject
        raises: ValueError
        match: duplicate
""",
        encoding="utf-8",
    )
    code = cli("collisions", manifest, cwd=tmp_path).stdout
    assert "        list(_subject_1.expand(**kwargs))" in code


def test_linked_output_is_refused(tmp_path):
    output = tmp_path / "link"
    destination = tmp_path / "destination"
    output.symlink_to(destination)
    cli("rejections", INPUTS["rejections"], "-o", output, success=False)
    assert not destination.exists()


@pytest.mark.parametrize("value", ["12:30", "12:30:00", "-1:30", "1:30.5", "+1_0:00"])
def test_sexagesimal_bound_is_refused(tmp_path, value):
    # YAML 1.1 reads 12:30 as 750 and 12:30:00 as 45000 unless refused.
    (tmp_path / "model.py").write_text("def f(x):\n    return x\n", encoding="utf-8")
    manifest = tmp_path / "guards.yaml"
    manifest.write_text(
        f"""cases:
  - callable: model.f
    parameters:
      x: {{label: x, rule: in_range, low: -100, high: {value}}}
""",
        encoding="utf-8",
    )
    error = cli("guards", manifest, "--dry", cwd=tmp_path, success=False).stderr
    assert "implicit base-60 number" in error


@pytest.mark.parametrize("value", ["12:30", "12:30:00", "1:30.5"])
def test_sexagesimal_kwarg_is_refused(tmp_path, value):
    source = INPUTS["rejections"].read_text(encoding="utf-8")
    assert "r_outer: 1.0" in source
    manifest = tmp_path / "bad.yaml"
    manifest.write_text(source.replace("r_outer: 1.0", f"r_outer: {value}", 1),
                        encoding="utf-8")
    error = cli("rejections", manifest, "--dry", success=False).stderr
    assert "implicit base-60 number" in error


def test_quoted_time_text_stays_text():
    data = yaml.load('a: "12:30"\nb: 1_000\nc: 0x1F\n', Loader=load_script().Manifest)
    assert data == {"a": "12:30", "b": 1000, "c": 31}


def load_script():
    spec = importlib.util.spec_from_file_location("refusal_tests_script", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


@pytest.mark.parametrize("low", ["010", "+010", "-010", "0_10"])
def test_leading_zero_bound_is_refused(tmp_path, low):
    manifest = tmp_path / "guards.yaml"
    manifest.write_text(
        f"""%YAML 1.2
---
cases:
  - callable: digitalmodel.marine_ops.barge_environmental_loads.metacentric_radius
    parameters:
      displaced_volume: {{label: displaced_volume, rule: in_range, low: {low}, high: 20}}
""",
        encoding="utf-8",
    )
    error = cli("guards", manifest, "--dry", success=False).stderr
    assert f"leading-zero integer {low!r} at line 6" in error


@pytest.mark.parametrize("directive", ["%YAML 1.2\n---\n", ""])
def test_leading_zero_baseline_is_refused(tmp_path, directive):
    source = INPUTS["rejections"].read_text(encoding="utf-8")
    source = source.replace("water_density_kgm3: 1025.0", "water_density_kgm3: 01025")
    manifest = tmp_path / "cases.yaml"
    manifest.write_text(directive + source, encoding="utf-8")
    output = tmp_path / "test_cases.py"
    error = cli("rejections", manifest, "-o", output, success=False).stderr
    assert "leading-zero integer '01025'" in error
    assert not output.exists()


@pytest.mark.parametrize("token", ["08", "1e-3", "+2E5", "-.5e2", "0o10"])
def test_plain_number_cannot_become_a_text_probe(tmp_path, token):
    source = """%YAML 1.2
---
cases:
  - callable: digitalmodel.common.validate.positive
    kwargs: {name: count, value: 1}
    fields:
      - paths: [value]
        nonfinite: {raises: ValueError}
        booleans: {raises: TypeError}
        extra: [{values: [PROBE], raises: TypeError}]
"""
    manifest = tmp_path / "cases.yaml"
    manifest.write_text(source.replace("PROBE", f'"{token}"'), encoding="utf-8")
    assert f"({token!r}, TypeError, None)" in cli("rejections", manifest).stdout

    manifest.write_text(source.replace("PROBE", token), encoding="utf-8")
    error = cli("rejections", manifest, success=False).stderr
    assert f"ambiguous number {token!r} at line 10" in error


@pytest.mark.parametrize("token", ["01029", "1e-3"])
def test_plain_number_cannot_become_baseline_text(tmp_path, token):
    source = INPUTS["rejections"].read_text(encoding="utf-8")
    source = source.replace("water_density_kgm3: 1025.0", f"water_density_kgm3: {token}")
    manifest = tmp_path / "cases.yaml"
    manifest.write_text("%YAML 1.2\n---\n" + source, encoding="utf-8")
    error = cli("rejections", manifest, success=False).stderr
    assert repr(token) in error
