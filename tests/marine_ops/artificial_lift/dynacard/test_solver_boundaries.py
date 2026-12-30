"""Force equilibrium, periodic stroke direction and diagnostic boundaries."""

import inspect
import json
import sys
from unittest.mock import Mock

import numpy as np
import pytest

from digitalmodel.marine_ops.artificial_lift.dynacard.benchmark import vision_classifier as vision
from digitalmodel.marine_ops.artificial_lift.dynacard.everitt_jennings import adapter, solver
from digitalmodel.marine_ops.artificial_lift.dynacard.everitt_jennings.damping import estimate_damping_coeff
from digitalmodel.marine_ops.artificial_lift.dynacard.models import CardData, DynacardAnalysisContext


def test_normal_force_in_decreasing_inclination():
    # Project weight on the direction of increasing inclination, then add T dφ/ds.
    force = solver._normal_force_per_length(2, 9.80665, np.pi / 6, -.0005, 0, 20000)
    assert force == pytest.approx(10 + 9.80665)


def march(rods, nodes, load, damping, start=0):
    x = np.roll(1 - np.cos(np.arange(100) * np.pi / 50), start)
    return solver.EverittJenningsSolver(n_nodes=nodes, smooth_window=0).solve(
        np.r_[x, x[0]], np.full(101, load), rods, 10, .04, .062, 1000, damping=damping,
    )


def test_short_terminal_taper():
    rods = solver.RodString([.025, .020], [995, 5])
    weight = (7850 - 1000) * 9.80665 * np.pi / 4 * (.025**2 * 995 + .020**2 * 5)
    card = march(rods, 100, weight + 10000, np.zeros(4))
    # Mean cyclic acceleration vanishes. Exclude the duplicate closing sample.
    for loads in (card.load, card.diagnostic_load, card.full_load[-1]):
        assert np.mean(loads[:-1]) == pytest.approx(10000, abs=.01)


def test_shortest_azimuth_change():
    survey = solver.Survey([0, 1000], np.radians([30, 30]), np.radians([359, 1]))
    np.testing.assert_allclose(survey.azimuth_gradient, np.radians(2) / 1000)


def test_periodic_damping():
    rods = solver.RodString([.02], [1000])
    first, second = [march(rods, 101, 31103.82, [.1, 1], i) for i in (0, 50)]
    assert first.load[25] == pytest.approx(9747.96, abs=.02)
    np.testing.assert_allclose(first.load[:-1], np.roll(second.load[:-1], 50), atol=1e-5)


@pytest.mark.parametrize("backend", [vision.ClaudeVisionClassifier, vision.GPT4VClassifier])
@pytest.mark.parametrize("label,confidence", [(" rod_parting ", .99), ("unknown", .99), ("NORMAL", 1.1)])
def test_live_response(monkeypatch, backend, label, confidence):
    raw = json.dumps({"prediction": label, "confidence": confidence})
    client = Mock()
    client.messages.create.return_value.content = [Mock(text=raw)]
    client.chat.completions.create.return_value.choices = [Mock(message=Mock(content=raw))]
    monkeypatch.setitem(sys.modules, "anthropic", Mock(Anthropic=Mock(return_value=client)))
    monkeypatch.setitem(sys.modules, "openai", Mock(OpenAI=Mock(return_value=client)))
    monkeypatch.setenv("ANTHROPIC_API_KEY", "fixture")
    monkeypatch.setenv("OPENAI_API_KEY", "fixture")
    monkeypatch.setattr(vision, "_render_card_to_png_b64", lambda _: "")
    if label.strip() == "rod_parting":
        assert backend().classify(None, "").prediction == "ROD_PARTING"
    else:
        with pytest.raises(ValueError):
            backend().classify(None, "")


def test_negative_coupling_clearance():
    with pytest.raises(ValueError, match="coupling"):
        estimate_damping_coeff(.02, .063, .04, .062, .01, 1000, 7850)


def test_reused_solver_clears_alarm():
    ctx = DynacardAnalysisContext(api14="SYNTHETIC", spm=8,
                                  rod_string=[dict(diameter=.875, length=4000)],
                                  pump=dict(diameter=1.75, depth=4000),
                                  surface_card=CardData(position=[0, 40, 80, 40, 0], load=[4000]*5))
    model = adapter.EverittJenningsContextSolver(ctx)
    model.solve()
    assert model.detect_buckling()
    ctx.surface_card.load = [10000]*5
    assert min(model.solve().downhole_card.load) > 2300
    assert not model.detect_buckling()


def test_tubing_nominal_id():
    # Tenaris Blue brochure p. 12, 2-7/8 in, 6.40 lb/ft.
    assert adapter.DEFAULT_TUBING_ID_IN == 2.441
    assert "nominal ID" in inspect.getsource(adapter).split("DEFAULT_TUBING_ID_IN =")[0]


def test_flat_pump_peak_survives_both_marches():
    from digitalmodel.marine_ops.artificial_lift.dynacard.card_generators import (
        get_generator, surface_card_from_pump_card,
    )

    pump = get_generator("NORMAL")(seed=7)
    ctx = DynacardAnalysisContext(api14="SYNTHETIC", spm=10, surface_card=pump,
                                  rod_string=[dict(diameter=1, length=5000)],
                                  pump=dict(diameter=1.75, depth=5000))
    ctx.surface_card = surface_card_from_pump_card(pump, ctx)
    recovered = adapter.EverittJenningsContextSolver(ctx).solve().downhole_card
    assert np.argmax(recovered.position) == np.argmax(pump.position)


def test_flat_bottom_uses_same_turn_for_filter_and_damping():
    x = 1 - np.cos(np.arange(100) * np.pi / 50)
    x[[99, 0, 1]] = 0
    rods = solver.RodString([.02], [1000])
    model = solver.EverittJenningsSolver(n_nodes=101, smooth_window=9)
    for shift in (0, 50):
        position = np.roll(x, shift)
        card = model.solve(np.r_[position, position[0]], np.full(101, 31103.82),
                           rods, 10, .04, .062, 1000, damping=[.1, 1])
        if shift == 0:
            reference = card.load[:-1]
        np.testing.assert_allclose(np.roll(card.load[:-1], -shift), reference, atol=1e-5)


def test_march_rejects_non_measurements_before_conversion():
    rods = solver.RodString([.02], [1000])
    for bad in (True, np.bool_(False), np.ma.masked, None, np.nan, np.timedelta64(1, "s"),
                np.datetime64("2020"), 1j, "1"):
        with pytest.raises((TypeError, ValueError), match="position"):
            solver.build_simulation([0, bad, 2, 1, 0], [10000]*5, rods, 10)
