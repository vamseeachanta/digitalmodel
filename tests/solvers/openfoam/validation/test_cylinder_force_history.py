"""Exercise the Re=100 case postprocessor with synthetic force histories."""

import json
from pathlib import Path
import runpy
import sys

import pytest


SCRIPT = Path(__file__).resolve().parents[4] / "docs/api/cfd/cases/cylinder_re100/analyze_cyl.py"


def analyze(case, monkeypatch, header, rows, columns="time,cd,cl"):
    history = case / "postProcessing/forceCoeffs/0/coefficient.dat"
    history.parent.mkdir(parents=True)
    history.write_text(header + "".join(" ".join(map(str, row)) + "\n" for row in rows))
    argv = [str(SCRIPT), str(case)]
    if columns is not None:
        argv += ["--columns", columns]
    monkeypatch.setattr(sys, "argv", argv)
    monkeypatch.syspath_prepend(str(SCRIPT.parent))
    runpy.run_path(str(SCRIPT), run_name="__main__")
    return json.loads((case / "cyl_results/results.json").read_text())


@pytest.mark.parametrize(
    "header,columns,order",
    [
        ("# Cd Cl\n", "time,cd,cl", ("cd", "cl")),
        ("# Time Cl Cd\n", "time,cl,cd", ("cl", "cd")),
        ("", "time,cm,cd,cl", ("cm", "cd", "cl")),
        ("", "time=0,cd=2,cl=3", ("cm", "cd", "cl")),
    ],
)
def test_force_columns_follow_the_map(tmp_path, monkeypatch, header, columns, order):
    rows = []
    for t in range(120, 161):
        values = {"cd": 1.35, "cl": 0.2 * (-1) ** t, "cm": 0.03}
        rows.append((t, *(values[name] for name in order)))
    result = analyze(tmp_path, monkeypatch, header, rows, columns)
    assert result["mean_cd"] == pytest.approx(1.35)
    assert result["cl_amp"] == pytest.approx(0.2)
    assert result["window_start"] == 150


# Every header from the review rounds of #4279, #4315, #4327 and #4348 (#4350).
# Without a map each one is refused: no comment line selects a column.
REVIEW_HEADERS = [
    ("# Cd Cl\n", 3),
    ("# Time Cd Cl Cm\n", 3),
    ("# Time Cd(f) Cd(r) Cl(f) Cl(r)\n", 5),
    ("# Cd Cl Re\n", 4),
    ("# Time Cx Cy Cz\n", 4),
    ("# Cd AoA Cl\n", 4),
    ("# Time Fx Fy Fz\n", 4),
    ("# Time in seconds for Cd and Cl\n", 7),
    ("# Force coefficients\n", 4),
    ("# Cd and Cl\n", 4),
    ("", 4),
]


@pytest.mark.parametrize("header,width", REVIEW_HEADERS)
def test_no_map_is_refused_whatever_the_header(tmp_path, monkeypatch, header, width):
    rows = [(t, *([1.0] * (width - 1))) for t in range(101)]
    with pytest.raises(ValueError, match="column map required"):
        analyze(tmp_path, monkeypatch, header, rows, columns=None)


@pytest.mark.parametrize("header,columns,order", [
    ("# Cd Cl Re\n", "time,cd,cl,re", ("cd", "cl", "re")),
    ("# Cd AoA Cl\n", "time,cd,aoa,cl", ("cd", "aoa", "cl")),
    ("# Time in seconds for Cd and Cl\n", "time,cd,cl,x1,x2,x3,x4", ("cd", "cl", "x", "x", "x", "x")),
    ("# Force coefficients\n", "time,cm,cd,cl", ("cm", "cd", "cl")),
    # A header contradicting the map does not override it.
    ("# Time Cl Cd\n", "time,cd,cl", ("cd", "cl")),
])
def test_review_headers_with_a_map_read_the_mapped_columns(tmp_path, monkeypatch, header, columns, order):
    rows = []
    for t in range(101):
        values = {"cd": 1.35, "cl": 0.2 * (-1) ** t, "cm": 0.03, "re": 100, "aoa": 5.0, "x": 7.0}
        rows.append((t, *(values[name] for name in order)))
    result = analyze(tmp_path, monkeypatch, header, rows, columns)
    assert result["mean_cd"] == pytest.approx(1.35)
    assert result["cl_amp"] == pytest.approx(0.2)


@pytest.mark.parametrize("columns,match", [
    ("time,cd", "names 2 columns"),
    ("time,cd,cl,cm", "names 4 columns"),
    ("time,cd,cd", "'cd' exactly once; got 2"),
    ("time,cd,lift", "'cl' exactly once; got 0"),
    ("t,cd,cl", "'time' exactly once"),
    ("time=0,cd=1", "missing \\['cl'\\]"),
    ("time=0,cd=1,cl=1", "two roles"),
    ("time=0,cd=1,cl=3", "outside the 3 columns"),
    ("time=0,cd=1,cl=-1", "outside the 3 columns"),
    ("time=0,cd=1,cl=x", "must be an integer"),
    ("time=0,cd=1,cl=2,cm=3", "unknown \\['cm'\\]"),
    ("time,cd=1,cl=2", "mixes"),
    ("time,,cl", "empty entry"),
])
def test_invalid_column_map_rejected(tmp_path, monkeypatch, columns, match):
    rows = [(t, 1.35, 0.2) for t in range(101)]
    with pytest.raises(ValueError, match=match):
        analyze(tmp_path, monkeypatch, "# Time Cd Cl\n", rows, columns)


@pytest.mark.parametrize("config", [
    ["time", "cm", "cd", "cl"],
    {"time": 0, "cd": 2, "cl": 3},
    {"columns": ["Time", "Cm", "Cd", "Cl"]},
])
def test_case_config_supplies_the_map(tmp_path, monkeypatch, config):
    (tmp_path / "force_columns.json").write_text(json.dumps(config))
    rows = [(t, 0.03, 1.35, 0.2 * (-1) ** t) for t in range(101)]
    result = analyze(tmp_path, monkeypatch, "", rows, columns=None)
    assert result["mean_cd"] == pytest.approx(1.35)
    assert result["cl_amp"] == pytest.approx(0.2)


def test_boolean_index_in_config_rejected(tmp_path, monkeypatch):
    (tmp_path / "force_columns.json").write_text(json.dumps({"time": 0, "cd": True, "cl": 2}))
    rows = [(t, 1.35, 0.2) for t in range(101)]
    with pytest.raises(ValueError, match="must be an integer"):
        analyze(tmp_path, monkeypatch, "", rows, columns=None)


@pytest.mark.parametrize("bad", ["nan", "inf"])
def test_non_finite_force_value_rejected(tmp_path, monkeypatch, bad):
    rows = [(t, 1.35, 0.2) for t in range(101)]
    rows[90] = (90, bad, 0.2)
    with pytest.raises(ValueError, match="non-finite"):
        analyze(tmp_path, monkeypatch, "", rows)


def test_missing_history_file_reported(tmp_path, monkeypatch):
    monkeypatch.setattr(sys, "argv", [str(SCRIPT), str(tmp_path), "--columns", "time,cd,cl"])
    monkeypatch.syspath_prepend(str(SCRIPT.parent))
    with pytest.raises(FileNotFoundError, match="forceCoeffs"):
        runpy.run_path(str(SCRIPT), run_name="__main__")


def test_explicit_output_directory_is_used(tmp_path, monkeypatch):
    case = tmp_path / "case"
    out = tmp_path / "elsewhere"
    history = case / "postProcessing/forceCoeffs/0/coefficient.dat"
    history.parent.mkdir(parents=True)
    history.write_text("".join(f"{t} 1.35 {0.2 * (-1) ** t}\n" for t in range(101)))
    monkeypatch.setattr(sys, "argv", [str(SCRIPT), str(case), str(out), "--columns", "time,cd,cl"])
    monkeypatch.syspath_prepend(str(SCRIPT.parent))
    runpy.run_path(str(SCRIPT), run_name="__main__")
    assert json.loads((out / "results.json").read_text())["mean_cd"] == pytest.approx(1.35)
    assert not (case / "cyl_results").exists()


def test_constant_lift_reports_drag_without_shedding(tmp_path, monkeypatch):
    rows = [(t, 1.35 if t >= 75 else 3, 0.2) for t in range(101)]
    result = analyze(tmp_path, monkeypatch, "# Time Cd Cl\n", rows)
    json.dumps(result, allow_nan=False)
    assert result["mean_cd"] == pytest.approx(1.35)
    assert result["n_periods_sampled"] == 0
    for key in ("period", "shedding_freq", "strouhal", "fft_strouhal", "st_err_pct"):
        assert result[key] is None


def test_one_upcrossing_keeps_fft_without_period_estimate(tmp_path, monkeypatch):
    rows = [(t, 1.35, t - 87.5) for t in range(101)]
    result = analyze(tmp_path, monkeypatch, "# Time Cd Cl\n", rows)
    assert result["n_periods_sampled"] == 0
    assert result["fft_strouhal"] > 0
    for key in ("period", "shedding_freq", "strouhal", "st_err_pct"):
        assert result[key] is None


def test_short_record_uses_labeled_last_quarter(tmp_path, monkeypatch):
    rows = [(t, 1.35 if t >= 75 else 3, (-1) ** t) for t in range(101)]
    result = analyze(tmp_path, monkeypatch, "# Time Cd Cl\n", rows)
    assert result["window_start"] == 75
    assert result["window_basis"] == "last_quarter_fallback"
    assert result["mean_cd"] == pytest.approx(1.35)
    assert result["strouhal"] == pytest.approx(0.5)


@pytest.mark.parametrize("times", [[100], [0, 100], [115, 115]])
def test_insufficient_window_rejected(tmp_path, monkeypatch, times):
    rows = [(t, 1.35, 0.2) for t in times]
    with pytest.raises(ValueError, match="insufficient force history"):
        analyze(tmp_path, monkeypatch, "# Time Cd Cl\n", rows)


def test_duplicate_final_time_uses_last_quarter(tmp_path, monkeypatch):
    rows = [(t, 1.35, 0.2) for t in (0, 90, 100, 120, 120)]
    result = analyze(tmp_path, monkeypatch, "# Time Cd Cl\n", rows)
    assert result["window_start"] == 90
    assert result["window_basis"] == "last_quarter_fallback"
    assert result["mean_cd"] == pytest.approx(1.35)


@pytest.mark.parametrize("rows", [
    [(0, 0, 0), (75, 0, 0), (100, 0, 0), (90, 10, 0), (80, 0, 0), (100, 0, 0)],
    [(0, 0, 0), (75, 0, -1), (90, 0, -1), (90, 0, 1), (90, 0, -1), (90, 0, 1), (100, 0, 0)],
    [(0, 0, 0), (0, 1, 0), (75, 0, 0), (100, 0, 0)],
], ids=["time-reversal", "conflicting-lift", "conflicting-drag-before-window"])
def test_invalid_time_history_rejected(tmp_path, monkeypatch, rows):
    with pytest.raises(ValueError, match="time"):
        analyze(tmp_path, monkeypatch, "# Time Cd Cl\n", rows)


def test_window_start_matches_integrated_samples(tmp_path, monkeypatch):
    rows = [(t, t, 0) for t in (0, 70, 85, 100)]
    result = analyze(tmp_path, monkeypatch, "# Time Cd Cl\n", rows)
    assert result["window_start"] == 85
    assert result["t_end"] == 100
    assert result["mean_cd"] == pytest.approx(92.5)


def test_headerless_short_row_against_a_wider_map_has_clear_error(tmp_path, monkeypatch):
    rows = [(t, 1.35, 0.2) for t in range(101)]
    with pytest.raises(ValueError, match="names 4 columns but each history row has 3"):
        analyze(tmp_path, monkeypatch, "", rows, "time,cm,cd,cl")


def test_variable_step_drag_mean_is_time_weighted(tmp_path, monkeypatch):
    rows = [(t, t - 150, 0.2) for t in (120, 150, 151, 160)]
    result = analyze(tmp_path, monkeypatch, "# Time Cd Cl\n", rows)
    # Integral of the linear Cd ramp 0 to 10 over 10 s, divided by 10 s.
    assert result["mean_cd"] == pytest.approx(5.0)
    assert result["cd_amp"] == pytest.approx(5.0)


@pytest.mark.parametrize("filename,header,forces,columns", [
    ("coefficient.dat", "# Cd Cl\n", "1.35 0.2", ["time", "cd", "cl"]),
    ("coefficient.dat", "", "0.03 1.35 0.2", ["time", "cm", "cd", "cl"]),
    ("forceCoeffs.dat", "", "0.03 1.35 0.2", {"time": 0, "cd": 2, "cl": 3}),
])
def test_interactive_force_traces_from_raw_history(tmp_path, monkeypatch, filename, header, forces, columns):
    import numpy as np

    case = tmp_path / "cyl"
    history = case / "postProcessing/forceCoeffs/0" / filename
    history.parent.mkdir(parents=True)
    history.write_text(f"{header}0 {forces}\n1 {forces}\n")
    (case / "force_columns.json").write_text(json.dumps(columns))
    results = case / "cyl_results/results.json"
    results.parent.mkdir()
    results.write_text(json.dumps({"mean_cd": 1.35, "strouhal": None}))

    # Run the report's cylinder section up to the unrelated mesh animation.
    path = SCRIPT.parents[2] / "report_build/upgrade_reports.py"
    source = path.read_text(encoding="utf-8").split("# forceCoeffs history (full run)\n", 1)[1]
    source = source.split("# vorticity animation", 1)[0]
    namespace = dict(SP=tmp_path, np=np, json=json, Path=Path, sys=sys, __file__=str(path),
                     BLUE="blue", RED="red", r4=list, display=lambda *_: "unavailable",
                     plot_div=lambda chart_id, data, layout: data)
    monkeypatch.setattr(sys, "path", sys.path.copy())
    exec(compile(source, str(path), "exec"), namespace)
    drag, lift = namespace["force_chart"]
    assert list(drag["x"]) == list(lift["x"]) == [0, 1]
    assert list(drag["y"]) == [1.35, 1.35]
    assert list(lift["y"]) == [0.2, 0.2]


@pytest.mark.parametrize("strouhal,error,expected", [(None, None, "unavailable"), (0.164, 0.0, "0.1640")])
@pytest.mark.parametrize("consumer", ["summary", "interactive"])
def test_report_consumers_render_shedding_result(strouhal, error, expected, consumer):
    """Execute the consumer's real cylinder rendering without other case inputs."""
    import ast
    import numpy as np

    root = SCRIPT.parents[5]
    cyl = {"mean_cd": 1.35, "cd_err_pct": 0.0, "strouhal": strouhal, "st_err_pct": error}
    namespace = {"cyl": cyl, "rows": [], "Path": Path}
    if consumer == "summary":
        path = root / "docs/reports/2026-10-09-compute-program/build_reports.py"
        tree = ast.parse(path.read_text(encoding="utf-8"))
        nodes = [n for n in tree.body if isinstance(n, ast.FunctionDef)]
        nodes += [n for n in tree.body if isinstance(n, ast.If) and ast.unparse(n.test) == "cyl"]
    else:
        path = root / "docs/api/cfd/report_build/upgrade_reports.py"
        tree = ast.parse(path.read_text(encoding="utf-8"))
        house = runpy.run_path(str(path.with_name("house.py")))
        namespace.update(
            plot_div=house["plot_div"], BLUE="#000000", RED="#ffffff",
            t=np.array([0, 1]), cdh=np.array([1.35, 1.35]),
            clh=np.array([0.2, 0.2]), dec=1,
            r4=lambda xs: [round(float(v), 5) for v in xs],
        )
        nodes = [n for n in tree.body if isinstance(n, ast.FunctionDef) and n.name != "upgrade"]
        nodes += [n for n in tree.body if isinstance(n, ast.Assign) and any(
            isinstance(target, ast.Name) and target.id == "force_chart" for target in n.targets
        )]
    assert nodes
    exec(compile(ast.Module(body=nodes, type_ignores=[]), str(path), "exec"), namespace)
    rendered = str(namespace["rows"]) if consumer == "summary" else namespace["force_chart"]
    assert expected in rendered
    if consumer == "summary":
        assert namespace["rows"][1][-1] == ("unavailable" if error is None else "+0.0 %")
