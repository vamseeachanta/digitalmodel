"""Real report replays in disposable checkouts. Never modify committed evidence."""

import ast
from datetime import datetime, timedelta
import hashlib
import json
from pathlib import Path
import runpy
import shutil
import subprocess
import sys
from xml.etree import ElementTree

import numpy as np
import pytest

from scripts.reusable import module_report_tools as tool

ROOT = tool.ROOT
INVALID_NUMBERS = (
    True,
    np.bool_(True),
    np.ma.masked,
    np.ma.array(1, mask=True),
    float("nan"),
    float("inf"),
    None,
    timedelta(days=1),
    np.timedelta64(1, "s"),
    datetime(2099, 1, 1),
    np.datetime64("2099-01-01"),
    1 + 0j,
    "1",
    "bad",
)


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

    # Exercise Windows f-string formatting without changing filesystem calls.
    class WindowsDisplayPath(type(report.directory)):
        def __format__(self, spec):
            return self.as_posix().replace("/", "\\")

    monkeypatch.setattr(
        tool, "module_dir", lambda name: WindowsDisplayPath(tool.MODULES / name)
    )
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


@pytest.mark.parametrize("slug", ["power", "thermal"])
def test_append_binds_published_builder_with_windows_newlines(
    tmp_path, monkeypatch, slug
):
    report = fixture_report(tmp_path, monkeypatch, slug)
    snapshot()
    write_text = Path.write_text

    def windows_write_text(path, data, encoding=None, errors=None, newline=None):
        return write_text(
            path, data, encoding, errors, newline="\r\n" if newline is None else newline
        )

    monkeypatch.setattr(Path, "write_text", windows_write_text)
    cfg = dict(
        module=slug,
        date=json.loads(report.files["changes.json"])[-1]["date"],
        change="F1 checked.",
        findings=["F1"],
        sources=["pyproject.toml"],
    )
    tool.append_revision(cfg, None, False)
    path = tmp_path / report.directory / "manifest.json"
    manifest = tool.read(path)
    builder = (tmp_path / report.builder).read_bytes()
    assert (
        manifest["sources"][report.builder.as_posix()]
        == hashlib.sha256(builder).hexdigest()
    )
    assert tool.owner(manifest, path)[0] == report.builder.as_posix()


def test_replay_requires_source_text_and_repository_paths(tmp_path, monkeypatch):
    report = fixture_report(tmp_path, monkeypatch, "power")
    for value in (*INVALID_NUMBERS, np.int32(1)):
        with pytest.raises(ValueError):
            report.replay(value)
        with pytest.raises(ValueError):
            report.replay(report.code, [value])
    with pytest.raises(ValueError):
        report.replay(report.code, {"pyproject.toml": True})


@pytest.mark.parametrize(
    "operation",
    [
        'if output_dir.resolve() == ROOT / OUT:\n        (output_dir / "summary.html").touch()',
        'shutil.copy2(output_dir / "index.html", ROOT / "summary.html")',
        'shutil.copy2(output_dir / "index.html", ROOT / "pyproject.toml")',
        '(ROOT / "pyproject.toml").rename(ROOT / "other.toml")',
        'if (output_dir / "index.html").exists():\n'
        '        shutil.copy2(output_dir / "index.html", output_dir / "previous.html")',
        'if (output_dir / "index.html").exists():\n'
        '        shutil.copy2(output_dir / "index.html", ROOT / "previous.html")',
    ],
    ids=[
        "module-output",
        "extra-file",
        "overwrite-input",
        "rename-input",
        "backup-existing",
        "backup-existing-outside",
    ],
)
def test_replay_refuses_other_changes_to_checkout(tmp_path, monkeypatch, operation):
    report = fixture_report(tmp_path, monkeypatch, "power")
    # Backups run before any output is written, so only an existing report
    # (the documented rebuild) triggers them.
    marker = "    outputs = {" if "previous" in operation else "    manifest = {"
    assert report.code.count(marker) == 1
    code = report.code.replace(marker, f"    import shutil\n    {operation}\n{marker}")
    with pytest.raises(ValueError, match="unexpected report outputs"):
        report.replay(code)


@pytest.mark.parametrize("name", tool.kit.ARTIFACTS)
def test_append_refuses_generated_evidence(tmp_path, monkeypatch, name):
    report = fixture_report(tmp_path, monkeypatch, "power")
    snapshot()
    cfg = dict(
        module="power",
        date=json.loads(report.files["changes.json"])[-1]["date"],
        change="F1 checked.",
        findings=["F1"],
        sources=["pyproject.toml", (report.directory / name).as_posix()],
    )
    with pytest.raises(ValueError, match="generated"):
        tool.append_revision(cfg, None, False)
    assert not tool.git("diff")


def test_append_requires_calendar_date(tmp_path, monkeypatch):
    fixture_report(tmp_path, monkeypatch, "power")
    # Invalid dates must fail before any access to a revision in Git.
    for value in (*INVALID_NUMBERS, np.int32(20990101), "2099-02-30", "12:00"):
        cfg = dict(
            module="power",
            date=value,
            change="F1 checked.",
            findings=["F1"],
            sources=["pyproject.toml"],
        )
        with pytest.raises(ValueError, match="date"):
            tool.append_revision(cfg, None, False)


def test_rollover_and_invalid_input(tmp_path, capsys):
    assert [tool.letter(n) for n in (26, 27, 52, 53)] == ["Z", "AA", "AZ", "BA"]
    assert tool.letter(np.int32(26 * 26 + 26 + 1)) == "AAA"
    for value in (*INVALID_NUMBERS, 0, -1, 1.5):
        with pytest.raises((ValueError, TypeError)):
            tool.letter(value)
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
    with pytest.raises(ValueError, match="unsafe"):
        tool.local("../pyproject.toml")


@pytest.mark.parametrize("prefix", ["src/", "tests/subsea/"])
def test_rebind_to_last_matching_tree(tmp_path, monkeypatch, capsys, prefix):
    report = fixture_report(tmp_path, monkeypatch, "on_bottom_stability")
    commit = snapshot()
    source = next(p for p in report.bound if p.startswith(prefix))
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


def test_rebind_matches_document_in_kit_sources(tmp_path, monkeypatch):
    # Add a document to a rebindable kit report. Survey QA now pins a baseline.
    report = fixture_report(tmp_path, monkeypatch, "on_bottom_stability")
    name = "docs/domains/example.md"
    doc = tmp_path / name
    doc.parent.mkdir(parents=True)
    doc.write_bytes(b"Reviewed example\n")
    builder = tmp_path / report.builder
    builder.write_text(
        report.code.replace("sources=[", f"sources=[{name!r}] + ["), encoding="utf-8"
    )
    path = tmp_path / report.directory / "manifest.json"
    manifest = report.manifest
    manifest["sources"][name] = hashlib.sha256(doc.read_bytes()).hexdigest()
    manifest["generator_sha256"] = hashlib.sha256(builder.read_bytes()).hexdigest()
    path.write_text(json.dumps(manifest), encoding="utf-8")
    reviewed = snapshot()
    doc.write_bytes(b"Later example\n")
    snapshot()
    doc.write_bytes(b"Reviewed example\n")

    tool.main(["rebind", str(path)])
    # The builder prepends its directory and imports the kit by short name.
    monkeypatch.setattr(sys, "path", sys.path.copy())
    monkeypatch.setitem(sys.modules, "module_report_kit", tool.kit)
    spec = runpy.run_path(str(builder))["SPEC"]
    monkeypatch.setattr(tool.kit, "ROOT", tmp_path)
    tool.kit.check_reviewed_revision(spec, tool.read(path))
    assert spec.reviewed_revision == reviewed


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
    report = fixture_report(tmp_path, monkeypatch, "on_bottom_stability")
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


@pytest.mark.parametrize("spelling", ["thermal/Natick.py", "Thermal/natick.py"])
def test_refresh_refuses_case_mismatch(tmp_path, monkeypatch, capsys, spelling):
    report = fixture_report(tmp_path, monkeypatch, "thermal")
    name = "src/digitalmodel/thermal/natick.py"
    requested = "src/digitalmodel/" + spelling
    changed = tmp_path / name
    changed.write_bytes(changed.read_bytes() + b"\n# documentation only\n")
    assert hashlib.sha256(changed.read_bytes()).hexdigest() != report.bound[name]

    # Model a case-insensitive lookup that preserves the requested spelling.
    is_file = Path.is_file
    monkeypatch.setattr(
        Path, "is_file", lambda p: is_file(changed if p == tmp_path / requested else p)
    )
    assert (tmp_path / requested).is_file()
    with pytest.raises(ValueError, match="case"):
        tool.refresh([requested], None, False)
    assert not capsys.readouterr().out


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
            tool.refresh([report.builder.as_posix()], None, False)
        assert not capsys.readouterr().out


@pytest.mark.parametrize("slug,fmt", [("thermal", "manifest"), ("power", "yaml")])
def test_register_missing_then_preserve(tmp_path, monkeypatch, capsys, slug, fmt):
    path = ROOT / tool.MODULES / slug / "manifest.json"
    cfg = tool.read(path)
    builder = tool.builder_path(cfg).as_posix()
    test = next(p for p in cfg["sources"] if p.startswith("tests/reporting/"))
    if fmt == "yaml":
        path = tmp_path / "report.yaml"
        cfg = dict(
            builder=builder, test=test, output_dir=(tool.MODULES / slug).as_posix()
        )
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


def test_owner_requires_canonical_declaration(tmp_path, monkeypatch):
    report = fixture_report(tmp_path, monkeypatch, "power")
    path = tmp_path / report.directory / "manifest.json"
    with pytest.raises(ValueError, match="manifest"):
        tool.owner({}, path)
    cfg = dict(
        builder=report.builder.as_posix(),
        test="tests/reporting/test_power_module_report.py",
        output_dir=report.directory.as_posix(),
    )
    for field in cfg:
        for value in (*INVALID_NUMBERS, np.int32(1), cfg[field].replace("/", "//")):
            with pytest.raises(ValueError):
                tool.owner({**cfg, field: value}, tmp_path / "report.yaml")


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
    report = fixture_report(tmp_path, monkeypatch, "power")
    builder = report.builder.as_posix()
    code = report.code
    loop = "    for name, text in outputs.items():"
    assert code.count(loop) == 1
    cfg = dict(
        builder=builder,
        test="tests/reporting/test_power_module_report.py",
        output_dir="docs/reports/modules/power",
    )
    assert tool.owner(cfg, tmp_path / "report.yaml")[0] == builder
    (tmp_path / builder).write_text(
        code.replace(loop, f"    {mutation}\n{loop}"), encoding="utf-8"
    )
    with pytest.raises(ValueError, match="outputs"):
        tool.owner(cfg, tmp_path / "report.yaml")


@pytest.mark.parametrize(
    "old,new",
    [
        (
            "    outputs = {",
            "    outputs = pages = {",
        ),
        (
            "for name, text in outputs.items():",
            'for name, text in [*outputs.items(), ("summary.html", render(data))]:',
        ),
        ("for name, text in outputs.items():", "for text, name in outputs.items():"),
        (
            "for name, text in outputs.items():",
            'for name, text in outputs.items():\n        name = "summary.html"',
        ),
        (
            "    manifest = {",
            '    name = "summary.html"\n    (output_dir / name).write_text(render(data))\n    manifest = {',
        ),
        (
            "    manifest = {",
            '    save = (output_dir / "summary.html").write_text\n    save(render(data))\n    manifest = {',
        ),
        (
            "    manifest = {",
            '    import shutil\n    shutil.copy2(output_dir / "index.html", '
            'output_dir / "summary.html")\n    manifest = {',
        ),
        (
            "    manifest = {",
            '    from shutil import copy2 as duplicate\n    duplicate(output_dir / "index.html", '
            'output_dir / "summary.html")\n    manifest = {',
        ),
        (
            "    manifest = {",
            "    import shutil\n"
            '    module = ROOT / "docs/reports/modules/power"\n'
            "    module.mkdir(parents=True, exist_ok=True)\n"
            '    shutil.copy2(output_dir / "index.html", module / "summary.html")\n'
            "    manifest = {",
        ),
        (
            "    outputs = {",
            "    import shutil\n"
            '    if (output_dir / "index.html").exists():\n'
            '        shutil.copy2(output_dir / "index.html", output_dir / "previous.html")\n'
            "    outputs = {",
        ),
    ],
    ids=[
        "alias",
        "extra-item",
        "swapped",
        "reassigned",
        "outside-loop",
        "indirect-write",
        "copy",
        "aliased-copy",
        "hardcoded-module-copy",
        "backup-existing",
    ],
)
def test_ownership_requires_direct_output_loop(tmp_path, monkeypatch, old, new):
    report = fixture_report(tmp_path, monkeypatch, "power")
    cfg = dict(
        builder=report.builder.as_posix(),
        test="tests/reporting/test_power_module_report.py",
        output_dir=report.directory.as_posix(),
    )
    assert report.code.count(old) == 1
    code = report.code.replace(old, new)
    if "pages =" in new:
        loop = "    for name, text in outputs.items():"
        code = code.replace(loop, f'    pages["summary.html"] = render(data)\n{loop}')
    (tmp_path / report.builder).write_text(code, encoding="utf-8")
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
        for key, finding in [("slope_profile", "F49"), ("anchors", "F38")]
    ]
    cfg = dict(module="geotechnical", tables=tables)
    tool.refusal_tables(cfg, None, False)
    updated = tool.Report(report.directory)
    assert (
        updated.files["index.html"].count(b"Input &lt;limits&gt; &amp; refusals") == 2
    )
    assert "sorted(data['anchors']['refusals'].items())" in updated.code
    capsys.readouterr()
    tool.refusal_tables(cfg, None, False)
    assert not capsys.readouterr().out
    tables[0]["path"] = "anchors.inputs"
    with pytest.raises(ValueError, match="recorded refusal"):
        tool.refusal_tables(cfg, None, False)


@pytest.mark.parametrize("scale,mid,high", [("linear", 2, 3), ("log", 10, 100)])
def test_axis_numeric_domain(scale, mid, high):
    spec = dict(
        scale=scale, label="Input", unit="m", limits=[np.int32(1), np.int32(high)]
    )
    coord, _ = tool.axis(spec, np.int32(90), np.int32(600))
    assert coord(np.int32(mid)) == "345.000"  # half way from 90 to 600
    for value in INVALID_NUMBERS:
        for limits in ([value, high], [1, value]):
            with pytest.raises((TypeError, ValueError)):
                tool.axis(dict(spec, limits=limits), 90, 600)
        for endpoints in ((value, 600), (90, value)):
            with pytest.raises((TypeError, ValueError)):
                tool.axis(spec, *endpoints)
        with pytest.raises((TypeError, ValueError)):
            coord(value)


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
    missing = dict(cfg["series"][0], x="missing_column")
    with pytest.raises(ValueError, match="unknown result path"):
        tool.svg(dict(cfg, series=[missing]), None, True)
    assert not capsys.readouterr().out
    for limits in ([1, 1], [1, float("inf")], [0, 1] if scale == "log" else [2, 1]):
        cfg["x"]["limits"] = limits
        with pytest.raises(ValueError):
            tool.svg(cfg, None, False)


@pytest.mark.parametrize("value", ["1:30", "1:30.5"])
def test_svg_rejects_yaml_time_before_conversion(tmp_path, capsys, value):
    path = tmp_path / "chart.yml"
    path.write_text(
        """module: thermal
title: Rack air load
x: {limits: [0, 1], scale: linear, label: Liquid fraction, unit: "1"}
y: {limits: [0, 100], scale: linear, label: Air load, unit: kW}
series: [{path: liquid_sweep, x: liquid_fraction, y: rack_air_kw, label: Rack}]
references: [{axis: y, value: VALUE, label: Limit}]
""".replace("VALUE", value),
        encoding="utf-8",
    )
    with pytest.raises(SystemExit):
        tool.main(["svg", str(path)])
    captured = capsys.readouterr()
    assert "sexagesimal" in captured.err and not captured.out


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
