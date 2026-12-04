"""Exercise the Re=100 case postprocessor with synthetic force histories."""

import json
from pathlib import Path
import runpy
import sys

import pytest


SCRIPT = Path(__file__).resolve().parents[4] / "docs/api/cfd/cases/cylinder_re100/analyze_cyl.py"


def analyze(case, monkeypatch, header, rows):
    history = case / "postProcessing/forceCoeffs/0/coefficient.dat"
    history.parent.mkdir(parents=True)
    history.write_text(header + "".join(" ".join(map(str, row)) + "\n" for row in rows))
    monkeypatch.setattr(sys, "argv", [str(SCRIPT), str(case)])
    runpy.run_path(str(SCRIPT), run_name="__main__")
    return json.loads((case / "cyl_results/results.json").read_text())


@pytest.mark.parametrize(
    "header,columns",
    [
        ("# Cd Cl\n", ("cd", "cl")),
        ("# Time Cl Cd\n", ("cl", "cd")),
        ("", ("cm", "cd", "cl")),
    ],
)
def test_force_columns(tmp_path, monkeypatch, header, columns):
    rows = []
    for t in range(120, 161):
        values = {"cd": 1.35, "cl": 0.2 * (-1) ** t, "cm": 0.03}
        rows.append((t, *(values[name] for name in columns)))
    result = analyze(tmp_path, monkeypatch, header, rows)
    assert result["mean_cd"] == pytest.approx(1.35)
    assert result["cl_amp"] == pytest.approx(0.2)
    assert result["window_start"] == 150


def test_ambiguous_named_header_rejected(tmp_path, monkeypatch):
    rows = [(t, 1.35, (-1) ** t) for t in range(120, 161)]
    with pytest.raises(ValueError, match="header"):
        analyze(tmp_path, monkeypatch, "# Time Cd Cl Cm\n", rows)


def test_component_only_header_rejected(tmp_path, monkeypatch):
    rows = [(t, 0.80, 0.55, (-1) ** t, 0.0) for t in range(101)]
    with pytest.raises(ValueError, match="header"):
        analyze(tmp_path, monkeypatch, "# Time Cd(f) Cd(r) Cl(f) Cl(r)\n", rows)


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


@pytest.mark.parametrize("header", ["# Force coefficients\n", "# Cd Cl\n# Force coefficients\n"])
def test_descriptive_comment_is_not_a_column_header(tmp_path, monkeypatch, header):
    columns = ("cm", "cd", "cl") if header.startswith("# Force") else ("cd", "cl")
    rows = []
    for t in range(101):
        values = {"cm": 0.03, "cd": 1.35, "cl": 0.2 * (-1) ** t}
        rows.append((t, *(values[name] for name in columns)))
    result = analyze(tmp_path, monkeypatch, header, rows)
    assert result["mean_cd"] == pytest.approx(1.35)
    assert result["cl_amp"] == pytest.approx(0.2)


def test_duplicate_final_time_uses_last_quarter(tmp_path, monkeypatch):
    rows = [(t, 1.35, 0.2) for t in (0, 90, 100, 120, 120)]
    result = analyze(tmp_path, monkeypatch, "# Time Cd Cl\n", rows)
    assert result["window_start"] == 90
    assert result["window_basis"] == "last_quarter_fallback"
    assert result["mean_cd"] == pytest.approx(1.35)


def test_headerless_short_row_has_clear_error(tmp_path, monkeypatch):
    rows = [(t, 1.35, 0.2) for t in range(101)]
    with pytest.raises(ValueError, match="classic.*four columns"):
        analyze(tmp_path, monkeypatch, "", rows)


def test_variable_step_drag_mean_is_time_weighted(tmp_path, monkeypatch):
    rows = [(t, t - 150, 0.2) for t in (120, 150, 151, 160)]
    result = analyze(tmp_path, monkeypatch, "# Time Cd Cl\n", rows)
    # Integral of the linear Cd ramp 0 to 10 over 10 s, divided by 10 s.
    assert result["mean_cd"] == pytest.approx(5.0)
    assert result["cd_amp"] == pytest.approx(5.0)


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
        tree = ast.parse(path.read_text())
        nodes = [n for n in tree.body if isinstance(n, ast.FunctionDef)]
        nodes += [n for n in tree.body if isinstance(n, ast.If) and ast.unparse(n.test) == "cyl"]
    else:
        path = root / "docs/api/cfd/report_build/upgrade_reports.py"
        tree = ast.parse(path.read_text())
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
