# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Synthetic native-shaped objects; no solver module is imported."""

from types import SimpleNamespace

import pytest

from digitalmodel.riser_results.native import NativeAdapter, final_touchdown


def test_final_grounded_tail_ignores_earlier_contact():
    assert final_touchdown([0, 10, 20, 30, 40], [5, 0, 5, 0, 0], 0) == (30, [10])
    with pytest.raises(ValueError, match="grounded tail"):
        final_touchdown([0, 10], [0, 2], 0)


def fake_binding():
    calls = []

    class Line:
        LineType = ["pipe"]
        NodeArclengths = [0, 10, 20, 30]
        stress_units = "kPa"

        def varDetails(self, *args, **kwargs):
            return [SimpleNamespace(VarName=name, VarUnits=self.stress_units)
                    for name in ("Max von Mises stress", "ZZ stress")]

        def RangeGraph(self, variable, period):
            calls.append(("RangeGraph", variable, period))
            return SimpleNamespace(X=[0, 10, 20, 30], Min=[1, 2, 3, 4], Max=[2, 3, 4, 5])

        def StaticResult(self, variable, extra):
            calls.append(("StaticResult", variable, extra))
            return 0 if variable == "Seabed clearance" and extra >= 20 else 1

        def TimeHistory(self, variable, period, objectExtra):
            calls.append(("TimeHistory", variable, objectExtra))
            if variable == "Seabed clearance":
                return [0, 0, 0] if objectExtra >= 20 else [1, 1, 1]
            return [1, 2, 1]

    line = Line()
    model = SimpleNamespace(
        general=SimpleNamespace(UnitsSystem="SI"),
        state=SimpleNamespace(name="SimulationStopped"),
        simulationTimeStatus=SimpleNamespace(CurrentTime=3750),
        SampleTimes=lambda period: [150, 1950, 3750],
    )
    objects = {"riser": line, "pipe": SimpleNamespace(StressOD=0.2731, StressID=0.2343)}

    class Model:
        def __getattr__(self, name):
            return getattr(model, name)

        def __getitem__(self, name):
            return objects[name]

    binding = SimpleNamespace(
        rtRangeGraph=1, rtTimeHistory=2,
        Model=lambda filename: Model(), DLLVersion=lambda: "synthetic",
        SpecifiedPeriod=lambda start, end: (start, end), pnStaticState="static",
        oeArcLength=lambda arc: arc,
        oeLine=lambda **kwargs: (kwargs["ArcLength"], kwargs["Theta"]),
    )
    options = {
        "line": "riser", "analysis_type": "dynamic", "period_s": [150, 3750],
        "fibres_deg": [0, 180], "contact_tolerance_m": 0,
        "variables": {"effective_tension": "Effective tension", "bending_moment": "Bend moment",
                      "von_mises_stress": "Max von Mises stress", "top_angle": "Declination",
                      "longitudinal_stress": "ZZ stress", "clearance": "Seabed clearance"},
    }
    return binding, options, objects, calls


def test_adapter_reads_graphs_fixed_fibres_and_static_values():
    binding, options, objects, calls = fake_binding()
    snapshot = NativeAdapter(binding).read("synthetic.sim", {}, options)
    assert snapshot["touchdown_arc_length"] == [20, 20, 20]
    assert snapshot["units"]["stress"] == "kPa"
    assert snapshot["stress_geometry"]["checked_wall_m"] == pytest.approx(0.0194)
    assert {(h["name"], h["arc_length"], h["fibre_deg"]) for h in snapshot["stress_histories"]} == {
        ("touchdown", 20, 0), ("touchdown", 20, 180),
        ("hang_off", 0, 0), ("hang_off", 0, 180),
    }
    assert ("TimeHistory", "ZZ stress", (20, 180)) in calls
    assert ("StaticResult", "Declination", 0) in calls


def test_native_unit_readback_rejects_unsupported_system():
    binding, options, _, _ = fake_binding()
    original = binding.Model
    model = original("synthetic.sim")
    model.general.UnitsSystem = "US"
    binding.Model = lambda filename: model
    with pytest.raises(ValueError, match="SI"):
        NativeAdapter(binding).read("synthetic.sim", {}, options)


def test_native_grid_mismatch_fails_without_interpolation():
    binding, options, objects, _ = fake_binding()
    original = objects["riser"].RangeGraph

    def graph(variable, period):
        result = original(variable, period)
        if variable == "Bend moment":
            result.X[1] = 11
        return result

    objects["riser"].RangeGraph = graph
    with pytest.raises(ValueError, match="grid"):
        NativeAdapter(binding).read("synthetic.sim", {}, options)


def test_static_read_returns_static_values_without_histories():
    binding, options, _, calls = fake_binding()
    options = {**options, "analysis_type": "static"}
    snapshot = NativeAdapter(binding).read("synthetic.sim", {}, options)
    assert snapshot["arc_length"] == [0, 10, 20, 30]
    assert snapshot["touchdown_arc_length"] == [20]  # clearance is zero from 20 m on
    assert snapshot["times_s"] == [] and snapshot["stress_histories"] == []
    assert snapshot["profiles"]["effective_tension"] == {"static": [1, 1, 1, 1], "min": None, "max": None}
    assert snapshot["top_angle"] == {"static": 1, "history": []}
    assert not any(call[0] == "TimeHistory" for call in calls)


def test_fully_grounded_line_has_no_touchdown():
    with pytest.raises(ValueError, match="entire line is grounded"):
        final_touchdown([0, 10, 20], [0, 0, 0], 0)


def test_unfinished_or_empty_results_are_rejected():
    binding, options, objects, _ = fake_binding()
    model = binding.Model("synthetic.sim")
    model.simulationTimeStatus.CurrentTime = 3000
    with pytest.raises(ValueError, match="stationary interval is incomplete"):
        NativeAdapter(binding).read("synthetic.sim", {}, options)
    model.state.name = "InStaticState"
    with pytest.raises(ValueError, match="completed result state"):
        NativeAdapter(binding).read("synthetic.sim", {}, options)
    objects["riser"].RangeGraph = lambda variable, period: SimpleNamespace(X=[], Min=[], Max=[])
    with pytest.raises(ValueError, match="arc grid is empty"):
        NativeAdapter(binding).read("synthetic.sim", {}, {**options, "analysis_type": "static"})


def test_stress_section_must_be_valid_and_uniform():
    binding, options, objects, _ = fake_binding()
    objects["pipe"].StressID = 0.2731
    with pytest.raises(ValueError, match="valid StressOD and StressID"):
        NativeAdapter(binding).read("synthetic.sim", {}, options)
    objects["pipe"].StressID = 0.2343
    objects["joint"] = SimpleNamespace(StressOD=0.2731, StressID=0.2300)
    objects["riser"].LineType = ["pipe", "joint"]
    with pytest.raises(ValueError, match="sections differ"):
        NativeAdapter(binding).read("synthetic.sim", {}, options)


def test_load_adapter_wraps_the_installed_binding(monkeypatch):
    import sys

    from digitalmodel.riser_results.native import load_adapter

    binding = SimpleNamespace()
    monkeypatch.setitem(sys.modules, "OrcFxAPI", binding)
    assert load_adapter().api is binding


@pytest.mark.parametrize("fault", ["name", "units"])
def test_native_stress_identity(fault):
    binding, options, objects, _ = fake_binding()
    if fault == "name":
        options["variables"]["von_mises_stress"] = "Effective tension"
    else:
        objects["riser"].stress_units = "kN"
    with pytest.raises(ValueError, match="stress"):
        NativeAdapter(binding).read("synthetic.sim", {}, options)


def test_contact_nodes_distinct_from_stress_stations():
    binding, options, objects, _ = fake_binding()
    line = objects["riser"]
    line.NodeArclengths = [0, 10, 20, 30, 40]
    line.RangeGraph = lambda *args: SimpleNamespace(
        X=[0, 5, 15, 25, 35, 40], Min=[1]*6, Max=[2]*6)

    def history(variable, period, objectExtra):
        if variable == "Seabed clearance":
            return [1 if objectExtra < 30 else 0] * 3
        return [1, 2, 1]

    line.TimeHistory = history
    result = NativeAdapter(binding).read("synthetic.sim", {}, options)
    assert result["touchdown_arc_length"] == [30] * 3
    assert {row["arc_length"] for row in result["stress_histories"]} == {0, 25, 35}
