from importlib import import_module

import pytest


wind_farm = import_module("digitalmodel.workflows.ai_workflows.case_studies.05_wind_farm")


def turbine(name, x, y):
    return wind_farm.WindTurbine(name, x, y, "Generic 5MW", 5.0, 90, 126)


def test_southwest_wind_wakes_only_the_northeast_turbine():
    designer = wind_farm.AIWindFarmDesigner()
    southwest = turbine("SW", 0, 0)
    northeast = turbine("NE", 400, 400)
    pair = [southwest, northeast]
    params = designer._parse_wind_farm_requirements("")

    assert designer._find_upstream_turbines(northeast, pair, 225) == [southwest]
    assert designer._find_upstream_turbines(southwest, pair, 225) == []
    assert designer._perform_wake_analysis(pair, params)["wake_loss_percent"] == pytest.approx(2.5)


def test_upstream_cone_crosses_north_and_keeps_distance_cutoff():
    designer = wind_farm.AIWindFarmDesigner()
    target = turbine("target", 0, 0)
    north_northeast = turbine("NNE", 100, 500)
    candidates = [
        target,
        north_northeast,
        turbine("east", 500, 0),
        turbine("south", 0, -500),
        turbine("at cutoff", 0, 1000),
        turbine("coincident", 0, 0),
    ]

    assert designer._find_upstream_turbines(target, candidates, 355) == [north_northeast]


def test_reported_mean_power_density_uses_net_annual_energy(monkeypatch):
    monkeypatch.setattr(wind_farm.time, "sleep", lambda seconds: None)
    designer = wind_farm.AIWindFarmDesigner()
    design = designer.design_wind_farm_from_description("")
    wake = design["wake_analysis"]
    # The case uses a 15 km by 10 km site and an 8,760-hour year.
    expected_mw_per_km2 = wake["net_aep_gwh"] * 1000 / (8760 * 150)

    assert wake["power_density"] == pytest.approx(expected_mw_per_km2)
    summary = designer.generate_documentation()["layout_summary"]
    assert summary["power_density"] == f"{expected_mw_per_km2:.1f} MW/km²"


MODEL = "upstream_neighbour_count_heuristic"


def make_design(monkeypatch, layout=None, params=None):
    monkeypatch.setattr(wind_farm.time, "sleep", lambda seconds: None)
    designer = wind_farm.AIWindFarmDesigner()
    if layout is not None:
        monkeypatch.setattr(designer, "_optimize_turbine_layout", lambda params: layout)
    if params is not None:
        monkeypatch.setattr(designer, "_parse_wind_farm_requirements", lambda description: params)
    design = designer.design_wind_farm_from_description("")
    return designer, design


def test_analysis_labels_existing_count_heuristic_and_conserves_energy():
    designer = wind_farm.AIWindFarmDesigner()
    params = designer._parse_wind_farm_requirements("")
    # North wind, five collinear turbines within the inherited 1,000 m cutoff.
    layout = [turbine(str(i), 0, i * 100) for i in range(5)]
    params["wind_conditions"]["primary_direction"] = 0
    result = designer._perform_wake_analysis(layout, params)
    # Counts 4, 3, 2, 1, 0 give capped fractions .15, .15, .10, .05, 0.
    expected_loss = (0.15 + 0.15 + 0.10 + 0.05) / 5
    gross_gwh = 5 * 5 * 8760 * 0.45 / 1000
    assert result["wake_model"] == MODEL
    assert result["wake_loss_percent"] == pytest.approx(expected_loss * 100)
    assert result["gross_aep_gwh"] == pytest.approx(gross_gwh)
    assert result["net_aep_gwh"] == pytest.approx(gross_gwh * (1 - expected_loss))
    assert result["power_density"] == pytest.approx(gross_gwh * 1000 * (1 - expected_loss) / 8760 / 150)


def test_zero_baseline_reports_no_improvement(monkeypatch):
    designer, design = make_design(monkeypatch, [turbine("alone", 0, 0)])
    result = designer.optimize_layout("Reduce wake losses")
    assert design["wake_analysis"]["wake_loss_percent"] == 0
    assert result["baseline_wake_loss_percent"] == 0
    assert result["new_wake_loss_percent"] == 0
    assert result["wake_loss_reduction"] == "0%"
    assert result["aep_increase_gwh"] == 0
    assert result["optimization_status"] == "no_improvement"
    assert result["reduction_basis"] == "zero_baseline"
    assert result["wake_model"] == MODEL


def test_optimization_recalculates_actual_layouts_and_preserves_inputs(monkeypatch):
    # The initial pair is 700*sqrt(2) < 1,000 m apart along the SW bearing.
    # Scaling x by 8/7 puts the pair at sqrt(800**2 + 700**2) > 1,000 m.
    layout = [turbine("SW", 0, 0), turbine("NE", 700, 700)]
    designer, design = make_design(monkeypatch, layout)
    design["wake_analysis"]["wake_loss_percent"] = 99  # Stale cache is not evidence.
    result = designer.optimize_layout("wake")
    gross_gwh = 2 * 5 * 8760 * 0.45 / 1000
    loss_fraction = 0.05 / 2
    assert result["baseline_wake_loss_percent"] == pytest.approx(loss_fraction * 100)
    assert result["new_wake_loss_percent"] == 0
    assert result["wake_loss_reduction"] == "100%"
    assert result["aep_increase_gwh"] == pytest.approx(gross_gwh * loss_fraction)
    assert result["optimization_status"] == "improved"
    assert result["turbine_repositioning"] == "1 turbines relocated"
    assert result["layout"][1].x == pytest.approx(800)
    assert design["layout"][1].x == 700
    assert result["baseline_analysis"]["net_aep_gwh"] + result["aep_increase_gwh"] == pytest.approx(result["optimized_analysis"]["net_aep_gwh"])


def test_optimization_uses_recorded_parameters(monkeypatch):
    params = wind_farm.AIWindFarmDesigner()._parse_wind_farm_requirements("")
    params["wind_conditions"]["primary_direction"] = 45
    designer, design = make_design(monkeypatch, [turbine("SW", 0, 0), turbine("NE", 700, 700)], params)
    assert design["design_params"] is params
    monkeypatch.setattr(designer, "_parse_wind_farm_requirements", lambda description: pytest.fail("Parameters must come from design history"))
    result = designer.optimize_layout("wake")
    assert result["baseline_wake_loss_percent"] == pytest.approx(2.5)
    assert result["aep_increase_gwh"] == pytest.approx(2 * 5 * 8760 * 0.45 / 1000 * 0.025)


def test_worsening_candidate_reports_signed_change(monkeypatch):
    # Initial bearing atan2(450, 850) < 30 degrees; stretched bearing exceeds 30.
    # The chosen wind bearing makes the initial point outside and the candidate inside.
    params = wind_farm.AIWindFarmDesigner()._parse_wind_farm_requirements("")
    params["wind_conditions"]["primary_direction"] = 60
    layout = [turbine("target", 0, 0), turbine("source", 450, 850)]
    designer, _ = make_design(monkeypatch, layout, params)
    result = designer.optimize_layout("wake")
    assert result["baseline_wake_loss_percent"] == 0
    assert result["new_wake_loss_percent"] == pytest.approx(2.5)
    assert result["aep_increase_gwh"] == pytest.approx(-2 * 5 * 8760 * 0.45 / 1000 * 0.025)
    assert result["optimization_status"] == "worsened"
    assert result["wake_loss_reduction"] == "0%"
    assert result["reduction_basis"] == "zero_baseline"


@pytest.mark.parametrize("x,y", [(15000 * 7 / 8, 0), (14000, 0), (0, 10000), (-1, 0)])
def test_candidate_outside_site_retains_baseline(monkeypatch, x, y):
    designer, design = make_design(monkeypatch, [turbine("edge", x, y)])
    result = designer.optimize_layout("wake")
    assert result["layout"] == design["layout"]
    assert result["candidate_disposition"] == "outside_site_baseline_retained"
    assert result["aep_increase_gwh"] == 0
    assert result["turbine_repositioning"] == "0 turbines relocated"


@pytest.mark.parametrize("value", [0, -1, float("nan"), float("inf"), -float("inf"), "", None])
@pytest.mark.parametrize("dimension", ["length", "width"])
def test_analysis_rejects_invalid_site_dimensions(dimension, value):
    designer = wind_farm.AIWindFarmDesigner()
    params = designer._parse_wind_farm_requirements("")
    params["site_dimensions"][dimension] = value
    with pytest.raises(ValueError, match=f"site_dimensions.*{dimension}"):
        designer._perform_wake_analysis([turbine("T", 0, 0)], params)


@pytest.mark.parametrize("field", ["x", "y"])
@pytest.mark.parametrize("value", [float("nan"), float("inf"), -float("inf"), "", None])
def test_analysis_rejects_nonfinite_coordinates(field, value):
    designer = wind_farm.AIWindFarmDesigner()
    params = designer._parse_wind_farm_requirements("")
    target = turbine("T", 0, 0)
    setattr(target, field, value)
    with pytest.raises(ValueError, match=f"turbines.*{field}"):
        designer._perform_wake_analysis([target], params)


@pytest.mark.parametrize("value", [float("nan"), float("inf"), -float("inf"), "", None])
def test_analysis_rejects_nonfinite_wind_direction(value):
    designer = wind_farm.AIWindFarmDesigner()
    params = designer._parse_wind_farm_requirements("")
    params["wind_conditions"]["primary_direction"] = value
    with pytest.raises(ValueError, match="primary_direction"):
        designer._perform_wake_analysis([turbine("T", 0, 0)], params)


def test_analysis_rejects_empty_layout():
    designer = wind_farm.AIWindFarmDesigner()
    with pytest.raises(ValueError, match="turbines"):
        designer._perform_wake_analysis([], designer._parse_wind_farm_requirements(""))


@pytest.mark.parametrize("direction", [0, -360, 360])
def test_analysis_allows_zero_and_negative_coordinates_and_wrapped_bearings(direction):
    designer = wind_farm.AIWindFarmDesigner()
    params = designer._parse_wind_farm_requirements("")
    params["wind_conditions"]["primary_direction"] = direction
    result = designer._perform_wake_analysis([turbine("S", -1, -500), turbine("N", -1, 0)], params)
    assert result["wake_loss_percent"] == pytest.approx(0.05 / 2 * 100)


@pytest.mark.parametrize("target", ["", " ", None, 0, -1, float("nan"), float("inf"), []])
def test_optimization_rejects_invalid_target(target, monkeypatch):
    monkeypatch.setattr(wind_farm.time, "sleep", lambda seconds: None)
    with pytest.raises(ValueError, match="optimization_target"):
        wind_farm.AIWindFarmDesigner().optimize_layout(target)


def test_wake_optimization_requires_a_design(monkeypatch):
    monkeypatch.setattr(wind_farm.time, "sleep", lambda seconds: None)
    with pytest.raises(ValueError, match="design_history"):
        wind_farm.AIWindFarmDesigner().optimize_layout("wake")


def test_optimization_revalidates_stored_layout(monkeypatch):
    designer, design = make_design(monkeypatch)
    design["layout"] = []
    with pytest.raises(ValueError, match="turbines"):
        designer.optimize_layout("wake")


def test_demo_displays_calculated_heuristic_results(monkeypatch, capsys):
    monkeypatch.setattr(wind_farm.time, "sleep", lambda seconds: None)
    optimization_results = []
    optimize_layout = wind_farm.AIWindFarmDesigner.optimize_layout

    def record_optimization(designer, target):
        optimization = optimize_layout(designer, target)
        optimization_results.append(optimization)
        return optimization

    monkeypatch.setattr(wind_farm.AIWindFarmDesigner, "optimize_layout", record_optimization)
    result = wind_farm.demonstrate_ai_native_wind_farm_design()
    output = capsys.readouterr().out
    assert MODEL in output
    assert "Wake Loss Reduction: 0%" in output
    assert "22%" not in output
    assert result["aep_optimization_value"] == 0
    # 86 turbines with one upstream neighbour x 0.05 / 100 turbines = 4.3%.
    # The other 14 turbines have no upstream neighbour, also after x scaling.
    assert len(optimization_results) == 1
    assert optimization_results[0]["baseline_wake_loss_percent"] == pytest.approx(4.3)
    assert optimization_results[0]["new_wake_loss_percent"] == pytest.approx(4.3)


@pytest.fixture(params=["improved", "worsened", "no_improvement"])
def demo_case(request, monkeypatch):
    monkeypatch.setattr(wind_farm.time, "sleep", lambda seconds: None)
    params = wind_farm.AIWindFarmDesigner()._parse_wind_farm_requirements("")
    if request.param == "improved":
        # sqrt(700**2 + 700**2) < 1000 < sqrt(800**2 + 700**2).
        layout = [turbine("SW", 0, 0), turbine("NE", 700, 700)]
        baseline_loss, candidate_loss = 0.05 / 2, 0
    elif request.param == "worsened":
        params["wind_conditions"]["primary_direction"] = 60
        layout = [turbine("target", 0, 0), turbine("source", 450, 850)]
        baseline_loss, candidate_loss = 0, 0.05 / 2
    else:
        layout = [turbine("alone", 0, 0)]
        baseline_loss = candidate_loss = 0
    monkeypatch.setattr(
        wind_farm.AIWindFarmDesigner, "_optimize_turbine_layout", lambda self, params: layout
    )
    monkeypatch.setattr(
        wind_farm.AIWindFarmDesigner, "_parse_wind_farm_requirements", lambda self, description: params
    )
    return layout, baseline_loss, candidate_loss


def test_demo_values_energy_gain_in_mwh(demo_case, capsys):
    layout, baseline_loss, candidate_loss = demo_case
    # The demonstration assumes identical 5 MW turbines and gross CF = 0.45.
    gross_gwh = len(layout) * 5 * 8760 * 0.45 / 1000
    expected_gain = gross_gwh * (baseline_loss - candidate_loss)
    # $65/MWh is the stated demonstration price, not an external standard.
    expected_value = expected_gain * 1000 * 65

    result = wind_farm.demonstrate_ai_native_wind_farm_design()
    output = capsys.readouterr().out

    assert result["aep_optimization_value"] == pytest.approx(expected_value)
    assert f"AEP Optimization Value: ${expected_value:,.0f}/year" in output
    assert f"25-Year AEP Value: ${expected_value * 25:,.0f}" in output
    expected_time_value = (200 - 4) * 150 * 8
    assert result["total_value_created"] == pytest.approx(expected_value + expected_time_value)


def test_demo_formats_signed_energy_change(demo_case, capsys):
    layout, baseline_loss, candidate_loss = demo_case
    expected_gain = len(layout) * 5 * 8760 * 0.45 / 1000 * (baseline_loss - candidate_loss)

    wind_farm.demonstrate_ai_native_wind_farm_design()
    output = capsys.readouterr().out

    assert f"AEP Optimization: {expected_gain:+g} GWh/year" in output
    assert "AEP Optimization: +-" not in output


def test_demo_achievements_use_computed_baseline(demo_case, capsys):
    layout, baseline_loss, _ = demo_case
    expected_cf = 0.45 * (1 - baseline_loss)
    expected_capacity_mw = len(layout) * 5

    wind_farm.demonstrate_ai_native_wind_farm_design()
    output = capsys.readouterr().out

    assert (
        f"{len(layout)}-turbine baseline layout with {baseline_loss * 100:.1f}% wake loss "
        "under the demonstration heuristic"
    ) in output
    assert (
        f"{expected_cf:.1%} net capacity factor with {expected_capacity_mw:g} MW total capacity"
    ) in output
    assert "Optimal 100-turbine layout" not in output
    assert "45% capacity factor achieved" not in output


def test_demo_default_achievements_use_net_capacity_factor(monkeypatch, capsys):
    monkeypatch.setattr(wind_farm.time, "sleep", lambda seconds: None)
    expected_loss = 86 * 0.05 / 100
    expected_cf = 0.45 * (1 - expected_loss)

    wind_farm.demonstrate_ai_native_wind_farm_design()
    output = capsys.readouterr().out

    assert f"{expected_cf:.1%} net capacity factor with 500 MW total capacity" in output
    assert "100-turbine baseline layout with 4.3% wake loss" in output


def test_demo_rejects_empty_layout_before_reporting(monkeypatch):
    monkeypatch.setattr(wind_farm.time, "sleep", lambda seconds: None)
    monkeypatch.setattr(
        wind_farm.AIWindFarmDesigner, "_optimize_turbine_layout", lambda self, params: []
    )
    with pytest.raises(ValueError, match="turbines"):
        wind_farm.demonstrate_ai_native_wind_farm_design()


@pytest.mark.parametrize("params", [{}, {"site_dimensions": {}}, {"site_dimensions": {"length": 1, "width": 1}, "wind_conditions": {}}])
def test_analysis_rejects_incomplete_parameters(params):
    with pytest.raises(ValueError, match="params|site_dimensions|primary_direction"):
        wind_farm.AIWindFarmDesigner()._perform_wake_analysis([turbine("T", 0, 0)], params)


@pytest.mark.parametrize("length,width", [(1e308, 1e308), (1e-200, 1e-200), (1e-160, 1e-157)])
def test_analysis_rejects_unrepresentable_area_or_density(length, width):
    designer = wind_farm.AIWindFarmDesigner()
    params = designer._parse_wind_farm_requirements("")
    params["site_dimensions"] = {"length": length, "width": width}
    with pytest.raises(ValueError, match="site_dimensions"):
        designer._perform_wake_analysis([turbine("T", 0, 0)], params)


def test_optimization_rejects_history_without_parameters(monkeypatch):
    designer, design = make_design(monkeypatch)
    # Legacy or externally supplied history cannot establish the calculation inputs.
    design.pop("design_params", None)
    with pytest.raises(ValueError, match="design_params"):
        designer.optimize_layout("wake")


def test_nonzero_baseline_worsening_reports_negative_reduction(monkeypatch):
    params = wind_farm.AIWindFarmDesigner()._parse_wind_farm_requirements("")
    params["wind_conditions"]["primary_direction"] = 60
    # A separate east-west pair is already inside the 30-degree cone before
    # and after scaling. The other pair enters it, doubling farm-average loss.
    layout = [turbine("A", 0, 0), turbine("B", 450, 850),
              turbine("C", 5000, 5000), turbine("D", 5400, 5001)]
    designer, _ = make_design(monkeypatch, layout, params)
    result = designer.optimize_layout("wake")
    assert result["baseline_wake_loss_percent"] == pytest.approx(0.05 / 4 * 100)
    assert result["new_wake_loss_percent"] == pytest.approx(0.10 / 4 * 100)
    assert result["wake_loss_reduction"] == "-100%"
    assert result["optimization_status"] == "worsened"
    assert result["reduction_basis"] == "relative_to_baseline"


def test_nonwake_optimization_branches_remain_unchanged(monkeypatch):
    monkeypatch.setattr(wind_farm.time, "sleep", lambda seconds: None)
    designer = wind_farm.AIWindFarmDesigner()
    assert designer.optimize_layout("cost")["cost_reduction_usd"] == 75_000_000
    assert designer.optimize_layout("access")["iterations_completed"] == 2


@pytest.mark.parametrize("description", ["", " ", None, 0, -1, float("nan"), float("inf"), []])
def test_description_remains_demo_input_and_records_used_parameters(monkeypatch, description):
    monkeypatch.setattr(wind_farm.time, "sleep", lambda seconds: None)
    designer = wind_farm.AIWindFarmDesigner()
    design = designer.design_wind_farm_from_description(description)
    assert design["design_params"]["site_dimensions"] == {"length": 15000, "width": 10000}
    assert design["wake_analysis"] == designer._perform_wake_analysis(design["layout"], design["design_params"])


@pytest.mark.parametrize("distance,expected_percent", [(0, 0), (999, 2.5), (1000, 0)])
def test_analysis_preserves_strict_distance_boundaries(distance, expected_percent):
    designer = wind_farm.AIWindFarmDesigner()
    params = designer._parse_wind_farm_requirements("")
    params["wind_conditions"]["primary_direction"] = 0
    result = designer._perform_wake_analysis([turbine("S", 0, 0), turbine("N", 0, distance)], params)
    assert result["wake_loss_percent"] == pytest.approx(expected_percent)


@pytest.mark.parametrize("direction,expected_percent", [(29.999, 2.5), (30, 0)])
def test_analysis_preserves_strict_cone_boundary(direction, expected_percent):
    designer = wind_farm.AIWindFarmDesigner()
    params = designer._parse_wind_farm_requirements("")
    params["wind_conditions"]["primary_direction"] = direction
    result = designer._perform_wake_analysis([turbine("S", 0, 0), turbine("N", 0, 500)], params)
    assert result["wake_loss_percent"] == pytest.approx(expected_percent)
