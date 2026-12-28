# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Synthetic native-shaped objects; no solver module is imported."""

from types import SimpleNamespace
from unittest.mock import Mock, call

import numpy as np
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


def test_native_metadata_and_outer_fibre_requests():
    """Check the OrcFxAPI request arguments on a synthetic line with distinct grids."""
    binding, options, objects, calls = fake_binding()
    line = objects["riser"]
    line.NodeArclengths = np.array([0, 8, 16, 24, 30], dtype=float)
    line.varDetails = Mock(wraps=line.varDetails)
    binding.oeLine = SimpleNamespace  # retain the radial selector as well as arc and angle

    snapshot = NativeAdapter(binding).read("synthetic.sim", {}, options)

    probe = SimpleNamespace(ArcLength=0, RadialPos=1, Theta=0)
    assert line.varDetails.call_args_list == [
        call(binding.rtRangeGraph, objectExtra=None),
        call(binding.rtTimeHistory, objectExtra=probe),
    ]
    assert [arc for _, name, arc in calls if name == "Seabed clearance"] == [0, 8, 16, 24, 30]
    assert snapshot["touchdown_arc_length"] == [24, 24, 24]
    fibres = [extra for _, name, extra in calls if name == "ZZ stress"]
    assert {(f.ArcLength, f.Theta) for f in fibres} == {
        (arc, angle) for arc in (0, 20, 30) for angle in (0, 180)
    }
    # OrcFxAPI 12.0.0 treats a float as a radius and integer 1 as RadialPos.Outer.
    for extra in [line.varDetails.call_args.kwargs["objectExtra"], *fibres]:
        assert type(extra.RadialPos) is int and extra.RadialPos == 1
    assert "engineering qualification pending readback" in snapshot["data_basis"]


@pytest.mark.parametrize("mode", ["static", "dynamic"])
def test_retry_refuses_legacy_stress_grid_contact(tmp_path, mode):
    """The former adapter sampled clearance at 35 m and missed the 25 m stress."""
    from digitalmodel.riser_results import read_document
    from digitalmodel.riser_results.exporter import export_results
    import json

    binding, options, objects, _ = fake_binding()
    line = objects["riser"]
    grid = [0, 5, 15, 25, 35, 40]
    line.RangeGraph = lambda *args: SimpleNamespace(X=grid, Min=[1]*6, Max=[2]*6)

    def history(variable, period, objectExtra):
        if variable == "Seabed clearance":
            return [int(objectExtra < 30)] * 3
        if variable == "ZZ stress":
            return [0, 80_000 if objectExtra[0] == 25 else 40_000, 0]  # kPa
        return [1, 2, 1]

    def static(variable, arc):
        if variable == "Seabed clearance":
            return int(arc < 30)
        if variable == "Max von Mises stress":
            return 396_000 if arc == 25 else 150_000
        return 1

    line.TimeHistory, line.StaticResult = history, static
    case = {"case_id": "synthetic", "outside_diameter_mm": "273.100",
            "wall_thickness_mm": "25.600", "checked_wall_mm": "19.400",
            "fatigue_stationary_seconds": "3600", "fatigue_seas": "F03"}
    options.update(analysis_type=mode, load_condition="extreme", design_case_factor=1.2,
                   smys_MPa=450, load_case={"id": "test", "offset": 0, "wave": {}, "current": {}})
    if mode == "dynamic":
        options.update(scf=1.2, sea_state={"id": "F03", "Hs_m": 2, "Tp_s": 6,
                                          "direction_deg": 180, "occurrence": 0.015})
    sim, inp = tmp_path / "test.sim", tmp_path / "test.dat"
    sim.touch()
    inp.touch()
    adapter = NativeAdapter(binding)
    args = sim, inp, case, options
    line.NodeArclengths = grid
    # Legacy adapters sampled clearance on the stress grid and returned no nodes.
    legacy = adapter.read(sim, case, options)
    legacy.pop("contact_nodes")
    assert set(legacy["touchdown_arc_length"]) == {35}
    legacy_adapter = SimpleNamespace(read=lambda *args: legacy)
    with pytest.raises(ValueError, match="contact nodes"):
        export_results(*args, tmp_path / "fresh", legacy_adapter)
    assert not (tmp_path / "fresh").exists()

    # Explicitly coincident grids remain valid. Simulate an older saved file.
    old = export_results(*args, tmp_path / "old", adapter)
    strength = read_document(old[0])
    td = strength["touchdown"]
    assert td["arc_length_m"] == 35
    assert td["utilisation"] == pytest.approx(150 / 360)
    td.pop("contact_arc_m")
    td.pop("stress_range_arc_m", None)
    old[0].write_text(json.dumps(strength))
    retained = [path.read_bytes() for path in old]

    line.NodeArclengths = [0, 10, 20, 30, 40]
    with pytest.raises(ValueError, match="touchdown"):
        export_results(*args, tmp_path / "old", adapter)
    assert [path.read_bytes() for path in old] == retained
    fresh = export_results(*args, tmp_path / "fresh", adapter)
    assert export_results(*args, tmp_path / "fresh", adapter) == fresh
    td = read_document(fresh[0])["touchdown"]
    assert td["arc_length_m"] == 25
    assert td["utilisation"] == pytest.approx(396 / 360)
    if mode == "dynamic":
        assert td["dynamic_arc_min_m"] == td["dynamic_arc_max_m"] == 30
        assert td["stress_range_arc_m"] == 25
        assert td["stress_range_MPa"] == 80
        # One cycle/hour, 8760 * 0.015 hours/year, N = 2e6 * (80 / (1.2 * range))**3.
        assert read_document(old[1])["damage_per_year"] == pytest.approx(0.0000141912)
        assert read_document(fresh[1])["damage_per_year"] == pytest.approx(0.0001135296)
    else:
        assert td["contact_arc_m"] == 30


@pytest.mark.parametrize("variable", ["Seabed clearance", "Max von Mises stress"])
def test_static_read_refuses_boolean_measurements(variable):
    binding, options, objects, _ = fake_binding()
    line = objects["riser"]
    original = line.StaticResult
    line.StaticResult = lambda name, arc: (bool(original(name, arc)) if name == variable
                                           else original(name, arc))
    with pytest.raises(ValueError, match=variable):
        NativeAdapter(binding).read("synthetic.sim", {}, {**options, "analysis_type": "static"})
