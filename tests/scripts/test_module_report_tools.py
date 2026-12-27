"""Real report replays in disposable checkouts. Never modify committed evidence."""

import ast
import json
from pathlib import Path
import shutil
import subprocess
import sys
from xml.etree import ElementTree

import pytest

from scripts.reusable import module_report_tools as tool

ROOT = tool.ROOT


def fixture_report(tmp_path, monkeypatch, slug):
    report = tool.Report(tool.module_dir(slug))
    paths = [
        report.builder,
        *report.bound,
        "scripts/reports/module_report_kit.py",
        "src/digitalmodel/__init__.py",
        "src/digitalmodel/_compat.py",
        "pyproject.toml",
    ]
    paths.extend(report.directory / n for n in report.files)
    for path in paths:
        (tmp_path / path).parent.mkdir(exist_ok=True, parents=True)
        shutil.copyfile(ROOT / path, tmp_path / path)
    for name in report.bound:
        if name.startswith("src/") and name.endswith("/__init__.py"):
            package = Path(name).parent
            shutil.copytree(
                ROOT / package,
                tmp_path / package,
                dirs_exist_ok=True,
                ignore=shutil.ignore_patterns("__pycache__"),
            )
    # Resolve transitive package imports that the report does not hash.
    # The disposable tree takes priority over the unchanged checkout.
    package = tmp_path / "src/digitalmodel/__init__.py"
    with package.open("a", encoding="utf-8") as stream:
        stream.write(f"\n__path__.append({str(ROOT / 'src/digitalmodel')!r})\n")
    monkeypatch.setattr(tool, "ROOT", tmp_path)
    return report


def snapshot():
    tool.git("init", "-q")
    tool.git("add", "-f", ".")
    tool.git(
        "-c",
        "user.name=Test",
        "-c",
        "user.email=test@example.invalid",
        "commit",
        "-qm",
        "fixture",
    )
    tool.git("update-ref", "refs/remotes/origin/main", "HEAD")
    return tool.git("rev-parse", "HEAD").decode().strip()


@pytest.mark.parametrize("slug", ["power", "thermal"])
def test_append_from_merged_history(tmp_path, monkeypatch, capsys, slug):
    report = fixture_report(tmp_path, monkeypatch, slug)
    snapshot()
    before = json.loads(report.files["changes.json"])
    cfg = dict(
        module=slug,
        date=before[-1]["date"],
        change="F1 <evidence> & reference.",
        findings=["F1"],
        sources=["pyproject.toml"],
    )
    tool.append_revision(cfg, None, True)
    assert "F1 &lt;evidence&gt;" in capsys.readouterr().out
    assert not tool.git("diff")
    tool.append_revision(cfg, None, False)
    updated = tool.Report(report.directory)
    assert "pyproject.toml" in updated.bound
    history = json.loads(updated.files["changes.json"])
    assert history[-1]["findings"] == cfg["findings"]
    assert history[:-1] == before and history[-1]["revision"] == tool.letter(
        len(history)
    )
    capsys.readouterr()
    tool.append_revision(cfg, None, False)
    assert not capsys.readouterr().out
    with pytest.raises(ValueError, match="diverges"):
        tool.append_revision(dict(cfg, change="F1 different"), None, False)


def test_rollover_and_invalid_input(tmp_path, capsys):
    assert [tool.letter(n) for n in (26, 27, 52, 53)] == ["Z", "AA", "AZ", "BA"]
    path = tmp_path / "revision.yml"
    for body in (
        "module: thermal\nmodule: power",
        "module: ../escape",
        "module: thermal",
    ):
        path.write_text(body, encoding="utf-8")
        with pytest.raises(SystemExit) as error:
            tool.main(["append-revision", str(path)])
        assert error.value.code != 0 and "error:" in capsys.readouterr().err
    with pytest.raises(ValueError, match="finite"):
        tool.finite(float("nan"))
    with pytest.raises(ValueError, match="unsafe"):
        tool.local("../pyproject.toml")


@pytest.mark.parametrize("slug", ["added_resistance"])
def test_rebind_to_last_matching_tree(tmp_path, monkeypatch, capsys, slug):
    report = fixture_report(tmp_path, monkeypatch, slug)
    commit = snapshot()
    source = next(p for p in report.bound if p.startswith("src/"))
    (tmp_path / source).write_bytes(b"# other tree\n")
    snapshot()
    shutil.copyfile(ROOT / source, tmp_path / source)
    path = tmp_path / report.directory / "manifest.json"
    tool.main(["rebind", str(path)])
    assert tool.read(path)["reviewed_source_revision"] == commit
    capsys.readouterr()
    tool.main(["rebind", str(path)])
    assert not capsys.readouterr().out
    with pytest.raises(ValueError, match="no ancestor"):
        tool.newest_match({source: "0" * 64})


def test_rebind_refuses_independent_provenance_statement(tmp_path, monkeypatch, capsys):
    # The ovality test expects exactly the two F1 files to differ from the
    # reviewed commit. Any rebind to matching bytes would leave zero.
    report = fixture_report(tmp_path, monkeypatch, "ovality")
    snapshot()
    path = tmp_path / report.directory / "manifest.json"
    before = {p: (tmp_path / p).read_bytes() for p in (path, tmp_path / report.builder)}
    with pytest.raises(SystemExit):
        tool.main(["rebind", str(path)])
    assert "reconcile" in capsys.readouterr().err
    assert all(p.read_bytes() == data for p, data in before.items())


def test_refresh_refuses_source_off_reviewed_revision(tmp_path, monkeypatch, capsys):
    report = fixture_report(tmp_path, monkeypatch, "added_resistance")
    commit = snapshot()
    path = tmp_path / report.directory / "manifest.json"
    tool.main(["rebind", str(path)])
    assert tool.read(path)["reviewed_source_revision"] == commit
    capsys.readouterr()
    name = next(p for p in report.bound if p.startswith("src/") and p.endswith(".py"))
    changed = tmp_path / name
    changed.write_bytes(changed.read_bytes() + b"\n# documentation only\n")
    with pytest.raises(ValueError, match="differs from reviewed revision"):
        tool.refresh([name], None, False)
    assert not capsys.readouterr().out


class _AnyStr(type):
    def __instancecheck__(cls, value):
        return isinstance(value, str)


class windows_str(str, metaclass=_AnyStr):
    """Stand-in for the builtin: str(WindowsPath) uses backslashes."""

    def __new__(cls, value="", *args):
        if isinstance(value, tool.PurePath):
            return value.as_posix().replace("/", "\\")
        return str(value, *args)


def test_posix_identifiers_with_windows_separators(tmp_path, monkeypatch, capsys):
    report = fixture_report(tmp_path, monkeypatch, "thermal")
    monkeypatch.setattr(tool, "str", windows_str, raising=False)
    name = "src/digitalmodel/thermal/natick.py"
    assert name in report.bound
    changed = tmp_path / name
    changed.write_bytes(changed.read_bytes() + b"\n# documentation only\n")
    tool.refresh([name], None, False)
    diff = capsys.readouterr().out
    assert tool.digest(changed.read_bytes()) in diff
    assert "+++ b/docs/reports/modules/thermal/manifest.json" in diff
    assert "\\" not in "".join(
        x for x in diff.splitlines() if x[:4] in ("+++ ", "--- ")
    )


@pytest.mark.parametrize("slug", ["power", "thermal"])
def test_digest_patch_only(tmp_path, monkeypatch, capsys, slug):
    report = fixture_report(tmp_path, monkeypatch, slug)
    name = next(p for p in report.bound if p.startswith("src/") and p.endswith(".py"))
    changed = tmp_path / name
    changed.write_bytes(changed.read_bytes() + b"\n# documentation only\n")
    tool.refresh([name], None, False)
    diff = capsys.readouterr().out
    assert tool.digest(changed.read_bytes()) in diff
    assert [
        line.split("/")[-1] for line in diff.splitlines() if line.startswith("+++ ")
    ] == ["index.html", "manifest.json"]
    tool.refresh([name], None, False)
    assert capsys.readouterr().out == diff
    subprocess.run(["git", "apply"], cwd=tmp_path, input=diff.encode(), check=True)
    tool.refresh([name], None, False)
    assert not capsys.readouterr().out
    builder = tmp_path / report.builder
    for old, new, reason in [
        (b"<title>", b"<title>New ", "beyond source digests"),
        (
            b"data = calculate()",
            b"data = dict(calculate(), extra=True)",
            "results changed",
        ),
    ]:
        assert old in report.code.encode()
        builder.write_bytes(report.code.encode().replace(old, new))
        with pytest.raises(ValueError, match=reason):
            tool.refresh([str(report.builder)], None, False)
        assert not capsys.readouterr().out


@pytest.mark.parametrize("slug,fmt", [("thermal", "manifest"), ("power", "yaml")])
def test_register_missing_then_preserve(tmp_path, monkeypatch, capsys, slug, fmt):
    path = ROOT / tool.MODULES / slug / "manifest.json"
    cfg = tool.read(path)
    builder = str(tool.builder_path(cfg))
    test = next(p for p in cfg["sources"] if p.startswith("tests/reporting/"))
    if fmt == "yaml":
        path = tmp_path / "report.yaml"
        cfg = dict(builder=builder, test=test, output_dir=str(tool.MODULES / slug))
        with pytest.raises(ValueError):
            tool.owner(dict(cfg, output_dir="docs/api"), path)
    # Validate the proposed registry against the entire real scanner census.
    registry = tmp_path / "registry.py"
    monkeypatch.setattr(tool, "REGISTRY", registry)
    original = dict(tool.scanner.DISCOVERY_FALSE_POSITIVES)
    reduced = {k: v for k, v in original.items() if k != builder}
    registry.write_text(
        "DISCOVERY_FALSE_POSITIVES = " + json.dumps(reduced, indent=4)[:-2] + ",\n}\n",
        encoding="utf-8",
    )
    tool.ownership(cfg, path, False)
    entries = ast.literal_eval(
        tool.assignment(registry.read_bytes(), "DISCOVERY_FALSE_POSITIVES")
    )
    assert test in entries[builder] and slug in entries.pop(builder)
    assert entries == reduced
    capsys.readouterr()
    tool.ownership(cfg, path, False)
    assert not capsys.readouterr().out


def test_ownership_example_with_windows_separators(monkeypatch, capsys):
    monkeypatch.setattr(tool, "str", windows_str, raising=False)
    tool.main(tool.EXAMPLE.split()[2:])
    assert not capsys.readouterr().out


@pytest.mark.parametrize(
    "mutation",
    [
        'outputs["summary.html"] = render(data)',
        'outputs.update({"summary.html": render(data)})',
        'outputs.setdefault("summary.html", render(data))',
        'outputs |= {"summary.html": render(data)}',
        "extra = outputs",
    ],
)
def test_ownership_refuses_output_mutation(tmp_path, monkeypatch, mutation):
    builder = "scripts/reports/build_power_module_report.py"
    code = (ROOT / builder).read_text(encoding="utf-8")
    loop = "    for name, text in outputs.items():"
    assert code.count(loop) == 1
    shutil.copytree(
        ROOT / "docs/reports/modules/power", tmp_path / "docs/reports/modules/power"
    )
    for name in (builder, "tests/reporting/test_power_module_report.py"):
        (tmp_path / name).parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(ROOT / name, tmp_path / name)
    cfg = dict(
        builder=builder,
        test="tests/reporting/test_power_module_report.py",
        output_dir="docs/reports/modules/power",
    )
    monkeypatch.setattr(tool, "ROOT", tmp_path)
    assert tool.owner(cfg, tmp_path / "report.yaml")[0] == builder
    (tmp_path / builder).write_text(
        code.replace(loop, f"    {mutation}\n{loop}"), encoding="utf-8"
    )
    with pytest.raises(ValueError, match="outputs"):
        tool.owner(cfg, tmp_path / "report.yaml")


def test_refusals_are_live_and_escaped(tmp_path, monkeypatch, capsys):
    report = fixture_report(tmp_path, monkeypatch, "geotechnical")
    tables = [
        dict(
            path=f"{key}.refusals",
            id=f"new-{key}",
            findings=[finding],
            caption="Input <limits> & refusals",
            before='<h2 id="s6">',
        )
        for key, finding in [("slope_profile", "F49"), ("spudcan", "F52")]
    ]
    cfg = dict(module="geotechnical", tables=tables)
    tool.refusal_tables(cfg, None, False)
    updated = tool.Report(report.directory)
    assert (
        updated.files["index.html"].count(b"Input &lt;limits&gt; &amp; refusals") == 2
    )
    assert "sorted(data['spudcan']['refusals'].items())" in updated.code
    capsys.readouterr()
    tool.refusal_tables(cfg, None, False)
    assert not capsys.readouterr().out
    tables[0]["path"] = "spudcan.inputs"
    with pytest.raises(ValueError, match="recorded refusal"):
        tool.refusal_tables(cfg, None, False)


@pytest.mark.parametrize(
    "slug,series,x,y,scale,xlim,ylim",
    [
        (
            "thermal",
            "liquid_sweep",
            "liquid_fraction",
            "rack_air_kw",
            "linear",
            [0, 1],
            [0, 100],
        ),
        (
            "economics",
            "sweep",
            "wall_thickness_m",
            "steel_mass_kg",
            "log",
            [0.01, 1],
            [0, 15000],
        ),
    ],
)
def test_chart(slug, series, x, y, scale, xlim, ylim, capsys):
    cfg = dict(
        module=slug,
        title="A & B",
        x=dict(scale=scale, label=x, unit="x", limits=xlim),
        y=dict(scale="linear", label=y, unit="y", limits=ylim),
        references=[dict(axis="y", value=0, label="baseline")],
        series=[dict(path=series, x=x, y=y, label="Sweep")],
    )
    tool.svg(cfg, None, True)
    output = capsys.readouterr().out
    chart = ElementTree.fromstring(output)
    assert chart.attrib["aria-label"] == "A & B"
    points = chart.find(".//{*}polyline").attrib["points"].split()
    assert len(chart.findall(".//{*}circle")) == len(points) >= 2
    tool.svg(cfg, None, False)
    assert capsys.readouterr().out == output
    for limits in ([1, 1], [1, float("inf")], [0, 1] if scale == "log" else [2, 1]):
        cfg["x"]["limits"] = limits
        with pytest.raises(ValueError):
            tool.svg(cfg, None, False)


def test_generate_and_execute_wind_regressions(tmp_path, capsys):
    revisions = [
        dict(
            revision=rev,
            assertion=f"assert_revision_{rev.lower()}",
            path=f"{key}.periods_s.pitch",
            replacement=-1,
            markers=[marker, f"<td>{rev}</td>"],
        )
        for rev, key, marker in [
            ("U", "natural", "[H28]"),
            ("V", "natural_frequency", "[H29]"),
        ]
    ]
    cfg = dict(module="floating_wind", revisions=revisions)
    tool.revision_tests(cfg, None, False)
    generated = capsys.readouterr().out
    tool.revision_tests(cfg, None, False)
    assert capsys.readouterr().out == generated
    path = tmp_path / "test_generated.py"
    path.write_text(generated, encoding="utf-8")
    proc = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", "-p", "no:cacheprovider", str(path)],
        cwd=ROOT,
        capture_output=True,
        text=True,
    )
    assert proc.returncode == 0 and "8 passed" in proc.stdout, proc.stdout + proc.stderr
    revisions[0]["assertion"] = "assert_unknown"
    with pytest.raises(ValueError, match="independent function"):
        tool.revision_tests(cfg, None, False)


@pytest.mark.parametrize(
    "value",
    [
        [],
        [None],
        [True],
        [float("nan")],
        [__import__("numpy").int32(1)],
        [__import__("numpy").timedelta64(1, "s")],
        [__import__("numpy").bool_(True)],
        [1 + 2j],
        ["src\\digitalmodel\\thermal\\natick.py"],
        ["src/digitalmodel/thermal/../thermal/natick.py"],
        ["src/digitalmodel/thermal/missing.py"],
        "src/digitalmodel/thermal/natick.py",
        {"path": "src/digitalmodel/thermal/natick.py"},
    ],
)
def test_refresh_refuses_malformed_changed_files(value, capsys):
    with pytest.raises(ValueError):
        tool.refresh(value, None, False)
    assert not capsys.readouterr().out
