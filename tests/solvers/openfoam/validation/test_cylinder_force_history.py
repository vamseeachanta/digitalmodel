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
        ("# Cd Cl Re\n", ("cd", "cl", "re")),
        ("# Time Cl Cd\n", ("cl", "cd")),
        ("# Time Cd Cl AoA\n", ("cd", "cl", "aux")),
        ("# Cd AoA Cl\n", ("cd", "aux", "cl")),
        ("# t aux CL other cD\n", ("aux", "cl", "aux", "cd")),
        ("# Cl Cd aux\n# Cd and Cl\n", ("cl", "cd", "aux")),
        ("# Time Cd aux aux Cl\n", ("cd", "aux", "aux", "cl")),
        ("", ("cm", "cd", "cl")),
    ],
)
def test_force_columns(tmp_path, monkeypatch, header, columns):
    rows = []
    for t in range(120, 161):
        values = {"cd": 1.35, "cl": 0.2 * (-1) ** t, "cm": 0.03, "re": 100, "aux": 5}
        rows.append((t, *(values[name] for name in columns)))
    result = analyze(tmp_path, monkeypatch, header, rows)
    assert result["mean_cd"] == pytest.approx(1.35)
    assert result["cl_amp"] == pytest.approx(0.2)
    assert result["window_start"] == 150


def test_classic_history_with_descriptive_comment(tmp_path, monkeypatch):
    rows = [(t, 0.03, 1.35, 0.2 * (-1) ** t) for t in range(161)]
    result = analyze(tmp_path, monkeypatch, "# Force coefficients\n", rows)
    assert result["mean_cd"] == pytest.approx(1.35)
    assert result["cl_amp"] == pytest.approx(0.2)


def test_ambiguous_named_header_rejected(tmp_path, monkeypatch):
    rows = [(t, 1.35, (-1) ** t) for t in range(120, 161)]
    with pytest.raises(ValueError, match="header"):
        analyze(tmp_path, monkeypatch, "# Time Cd Cl Cm\n", rows)


def test_component_only_header_rejected(tmp_path, monkeypatch):
    rows = [(t, 0.80, 0.55, (-1) ** t, 0.0) for t in range(101)]
    with pytest.raises(ValueError, match="header"):
        analyze(tmp_path, monkeypatch, "# Time Cd(f) Cd(r) Cl(f) Cl(r)\n", rows)


def test_time_header_without_drag_or_lift_rejected(tmp_path, monkeypatch):
    rows = [(t, 1.35, 0.2, 0.0) for t in range(101)]
    with pytest.raises(ValueError, match="header"):
        analyze(tmp_path, monkeypatch, "# Time Cx Cy Cz\n", rows)


def test_dimensional_forces_rejected(tmp_path, monkeypatch):
    rows = [(t, 1, 7, 4 * (-1) ** t) for t in range(120, 161)]
    with pytest.raises(ValueError, match="header"):
        analyze(tmp_path, monkeypatch, "# Time Fx Fy Fz\n", rows)


def test_constant_lift_reports_drag_without_shedding(tmp_path, monkeypatch):
    rows = [(t, 1.35 if t >= 75 else 3, 0.2) for t in range(101)]
    result = analyze(tmp_path, monkeypatch, "# Time Cd Cl\n", rows)
    json.dumps(result, allow_nan=False)
    assert result["mean_cd"] == pytest.approx(1.35)
    assert result["n_periods_sampled"] == 0
    for key in ("period", "shedding_freq", "strouhal", "fft_strouhal", "st_err_pct"):
        assert result[key] is None


def test_constant_lift_report_title_shows_unavailable_strouhal(tmp_path, monkeypatch):
    rows = [(t, 1.35, 0.2) for t in range(161)]
    analyze(tmp_path / "cyl", monkeypatch, "# Time Cd Cl\n", rows)

    # The report script processes three other cases before the cylinder.
    reports = tmp_path / "docs/api/cfd"
    reports.mkdir(parents=True)
    for name, path, data in [
        ("flat-plate-blasius", "fp/validation_results", {"cf": [], "profiles": []}),
        ("turbulent-flat-plate", "tfp/tflat_results",
         {"cf": [], "profile_yplus": [], "profile_uplus": [], "profile_re_x": 0}),
        ("naca0012-airfoil", "naca/naca_results",
         {"slope_per_deg": 0, "built_in_incidence_deg": 0}),
    ]:
        (reports / f"{name}-verification.html").write_text("<h2>Case</h2><h2>Results</h2>")
        (tmp_path / path).mkdir(parents=True)
        (tmp_path / path / "results.json").write_text(json.dumps(data))
    (tmp_path / "naca/polar.csv").write_text("alpha,cl,cd\n0,0,0\n1,0,0\n")

    script = SCRIPT.parents[2] / "report_build/upgrade_reports.py"
    monkeypatch.syspath_prepend(str(script.parent))
    import house

    class CylinderChartRendered(Exception):
        pass

    plot_div = house.plot_div

    def capture_chart(div_id, *args, **kwargs):
        html = plot_div(div_id, *args, **kwargs)
        if div_id == "cy-force":
            raise CylinderChartRendered(html)  # stop before the mesh animation
        return html

    monkeypatch.setattr(house, "plot_div", capture_chart)
    monkeypatch.setattr(sys, "argv", [str(script), str(tmp_path), str(tmp_path)])
    title = r"Force-coefficient history \(mean Cd = 1\.350, St = n/a\)"
    with pytest.raises(CylinderChartRendered, match=title):
        runpy.run_path(str(script), run_name="__main__")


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


def test_labelled_header_without_lift_rejected(tmp_path, monkeypatch):
    rows = [(t, 1.35, 100, 0.03) for t in range(120, 161)]
    with pytest.raises(ValueError, match="header"):
        analyze(tmp_path, monkeypatch, "# Cd Re Cm\n", rows)


@pytest.mark.parametrize("comment", [
    "# Cd and Cl\n",
    "# Time in seconds\n",
    "# Time in seconds for Cd and Cl\n",
])
def test_classic_history_with_prose_comment(tmp_path, monkeypatch, comment):
    rows = [(t, 0.03, 1.35, 0.2 * (-1) ** t) for t in range(161)]
    result = analyze(tmp_path, monkeypatch, comment, rows)
    assert result["mean_cd"] == pytest.approx(1.35)
    assert result["cl_amp"] == pytest.approx(0.2)


def test_full_width_prose_keeps_classic_columns(tmp_path, monkeypatch):
    rows = [(t, 0.03, 1.35, 0.2 * (-1) ** t, 0.7, 5, 0) for t in range(161)]
    result = analyze(tmp_path, monkeypatch, "# Time in seconds for Cd and Cl\n", rows)
    assert result["mean_cd"] == pytest.approx(1.35)
    assert result["cl_amp"] == pytest.approx(0.2)


@pytest.mark.parametrize("header", [
    "# Time Cd Cd Cl aux",
    "# Time Cl Cd Cl aux",
    "# Time Cd Cl t aux",
    "# Time Cd aux other Re",  # no lift
    "# Time Cl aux other Re",  # no drag
    "# Time Cd Cl aux other extra",  # header wider than the rows
])
def test_invalid_extended_header(tmp_path, monkeypatch, header):
    rows = [(t, 0.03, 1.35, (-1) ** t, 5) for t in range(120, 161)]
    with pytest.raises(ValueError, match="header"):
        analyze(tmp_path, monkeypatch, header + "\n", rows)


def test_classic_history_missing_lift_column(tmp_path, monkeypatch):
    rows = [(t, 0.03, 1.35) for t in range(120, 161)]
    with pytest.raises(ValueError, match="classic force history"):
        analyze(tmp_path, monkeypatch, "", rows)


@pytest.mark.parametrize("header", ["", "# Time Cd Cl aux\n"])
def test_empty_history(tmp_path, monkeypatch, header):
    with pytest.raises(ValueError, match="at least two time samples"):
        analyze(tmp_path, monkeypatch, header, [])
