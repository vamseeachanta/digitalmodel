"""Run the indexed examples against public inputs and independent checks."""

import json
from pathlib import Path
from types import SimpleNamespace

import pytest

ROOT = Path(__file__).resolve().parents[2]


@pytest.mark.parametrize(
    "pre_tax, label", [(None, "pre-tax"), (0.0, "US federal onshore")]
)
def test_explorer_payback_sentinels(monkeypatch, pre_tax, label):
    from scripts.capabilities import build_field_economics_explorer as explorer

    # The optional annual provider reports +inf for no recovery. The
    # built-in provider uses None. Neither is a payment at year zero.
    years = iter([float("inf"), None, 0.0, 3.0])

    def evaluate(_):
        metrics = SimpleNamespace(
            npv_usd_mm=-1, payback_years=next(years), pre_tax_npv_usd_mm=pre_tax
        )
        return SimpleNamespace(metrics=metrics)

    monkeypatch.setattr(explorer, "evaluate_economics", evaluate)
    monkeypatch.setattr(explorer, "_CAPEX_MM", explorer._CAPEX_MM[:1])
    monkeypatch.setattr(explorer, "_PRICE", explorer._PRICE[:4])
    study = explorer.build_study()
    assert label in study["meta"]["field"]
    points = next(iter(study["series"].values()))
    assert [p["pb"] for p in points] == [None, None, 0, 3]
    json.dumps(study, allow_nan=False)


def test_explorer_oil_budget(monkeypatch):
    from scripts.capabilities import build_field_economics_explorer as explorer
    from digitalmodel.field_development import economics as ec

    monkeypatch.setattr(ec, "_resolve_fiscal_calculator", lambda inp: None)
    monkeypatch.setattr(ec, "_resolve_financial_adapter", lambda: ec._numpy_financial_metrics)
    study = explorer.build_study()
    # Hand DCF in million USD. The 60 MMbbl budget permits 36.5 then 23.5,
    # with abandonment in year 30 and the original 30/50/20 capital split.
    for capital, points in study["series"].items():
        capex = float(capital)
        for point in points:
            margin = point["p"] - 25
            expected = (-0.30 * capex + (36.5 * margin - 0.50 * capex) / 1.1
                        + (23.5 * margin - 0.20 * capex) / 1.1**2 - 500 / 1.1**30)
            assert point["npv"] == round(expected)
        assert study["breakeven"][capital] is None


def test_pilot_exits_unsuccessfully_on_case_failure(monkeypatch, tmp_path, capsys):
    from examples.parametrics import run_pilots

    def summary(status):
        case = SimpleNamespace(
            status=status,
            parameters={},
            case_id="example",
            max_utilisation=None,
            notes="missing citation",
        )
        return SimpleNamespace(study_name="test", results=[case])

    monkeypatch.setattr(run_pilots, "ansys_padeye_sweep", lambda _: summary("prepared"))
    monkeypatch.setattr(
        run_pilots, "orcawave_depth_sweep", lambda _: summary("prepared")
    )
    monkeypatch.setattr(
        run_pilots, "orcaflex_fowt_watch_circle_sweep", lambda: summary("failed")
    )
    monkeypatch.setattr("sys.argv", ["run_pilots.py", "--out", str(tmp_path)])
    with pytest.raises(SystemExit) as error:
        run_pilots.main()
    assert error.value.code != 0
    assert "missing citation" in capsys.readouterr().out


def test_generic_fender_references_resolve(monkeypatch):
    folder = ROOT / "examples/hydrodynamics/fender_design"
    monkeypatch.syspath_prepend(str(folder))
    monkeypatch.setenv("LLM_WIKI_PATH", str(ROOT))
    from fender_case import compute, load_case

    result = compute(load_case(folder / "generic_case.yaml"))
    assert result.citation_mode == "strict"
    assert len(result.methods) == 8
    for method in result.methods:
        assert method.citations
        assert dict(method.citation_status) == {
            c.code_id: "resolved" for c in method.citations
        }


def _notebook_cells(path, indexes):
    """Run the calculation cells in order without a Jupyter kernel."""
    import matplotlib.pyplot as plt

    notebook = ROOT / "examples/domains" / path
    cells = json.loads(notebook.read_text(encoding="utf-8"))["cells"]
    namespace = {}
    existing = set(plt.get_fignums())
    with plt.rc_context():
        try:
            for index in indexes:
                cell = cells[index]
                assert cell["cell_type"] == "code"
                exec(
                    compile("".join(cell["source"]), f"{path}#{index}", "exec"),
                    namespace,
                )
        finally:
            for number in set(plt.get_fignums()) - existing:
                plt.close(number)
    return namespace


def test_catenary_sweeps_and_target():
    import numpy as np

    ns = _notebook_cells("tutorials/02_catenary_deep_dive.ipynb", [1, 3, 5, 7, 9, 11])
    assert len(ns["sweeps"]) == 4
    for frame in ns["sweeps"].values():
        assert len(frame) == 20
        assert np.isfinite(frame).all().all()
    # Four independent spans cover 80% of their lengths and rise twice
    # by 50 m then fall twice by 30 m, including the reflected span.
    assert ns["x_total"][-1] == pytest.approx(0.8 * (300 + 200 + 500 + 200))
    assert ns["y_total"][-1] == pytest.approx(50 + 50 - 30 - 30)
    assert ns["results_opt"].horizontal_tension == pytest.approx(3.5e6)


def test_wind_sweep_with_fixed_current():
    ns = _notebook_cells("ocimf/ocimf_visualization_example.ipynb", [1, 3, 15, 19, 21])
    # Current cancels. At 60 degrees CXw = 0.9 cos(60) + 0.05 = 0.5.
    delta_kn = 0.5 * 1.225 * (35**2 - 5**2) * 60 * 10 * 0.5 / 1000
    assert ns["fx_values"][-1] - ns["fx_values"][0] == pytest.approx(delta_kn)


def test_hydro_heave_from_workflow_matrices(monkeypatch):
    monkeypatch.chdir(ROOT / "examples/domains/hydrodynamics")
    ns = _notebook_cells("hydrodynamics/hydro_coefficients_example.ipynb", [2, 4, 6])
    # Heave diagonal in examples/workflows/hydro-coefficients/data at
    # 0.5 and 1.5 rad/s. The midpoint is the mean of the two CSV entries.
    assert (ns["A33"], ns["B33"]) == (320, 30)
    assert ns["db"].get_added_mass(1.0, "Heave", "Heave") == (320 + 370) / 2
    assert ns["db"].get_damping(1.0, "Heave", "Heave") == (30 + 66) / 2


def test_coating_demand_ratios(monkeypatch):
    from scripts.generate_coating_comparison_report import create_comparison_data

    monkeypatch.chdir(ROOT)
    # Mean of the linear breakdown over 25 years, using only the input
    # coefficients. The common area and current density cancel in ratios.
    factors = {
        "Excellent": 0.003 + 12.5 * 0.001,
        "Good": 0.005 + 12.5 * 0.002,
        "Average": 0.010 + 12.5 * 0.004,
        "Poor": 0.015 + 12.5 * 0.006,
    }
    changes = create_comparison_data().set_index("coating_quality")[
        "current_change_pct"
    ]
    for name, factor in factors.items():
        expected = 100 * (factor / factors["Good"] - 1)
        # The engine rounds currents to milliamperes before taking the ratio.
        assert changes[name] == pytest.approx(expected, abs=0.01)
