"""network_system_curve refuses bad pipes, nodes and fluid when built (#7112, F10).

Before the fix the curve was built from an empty pipe list, a non-Pipe item, a
source or sink that no pipe connects, an unhashable node or ``fluid=None``; the
error came later from ``head()``, and for the last two as TypeError or
AttributeError instead of ValueError.
"""

import math

import pytest

from digitalmodel.process_piping.hydraulics import Pipe, network_system_curve

G = 9.80665


def _pipes():
    return [Pipe("A", "B", 1000.0, 0.3, friction_factor=0.02, name="P1"),
            Pipe("A", "B", 800.0, 0.2, friction_factor=0.025, minor_loss_k=2.0, name="P2")]


@pytest.mark.parametrize(
    ("pipes", "source", "sink", "kwargs", "match"),
    [
        ([], "A", "B", {}, "at least one pipe"),
        (["AB"], "A", "B", {}, "Pipe instances"),
        (None, "A", "Z", {}, "sink 'Z' is not a network node"),
        (None, "Z", "B", {}, "source 'Z' is not a network node"),
        (None, ["A"], "B", {}, "source .* is not a network node"),
        (None, "A", "B", {"fluid": None}, "fluid must be"),
        (None, "A", "B", {"method": "bogus"}, "method must be"),
    ],
)
def test_bad_curve_inputs_refused_when_built(pipes, source, sink, kwargs, match):
    with pytest.raises(ValueError, match=match):
        network_system_curve(_pipes() if pipes is None else pipes, source, sink, **kwargs)


def test_parallel_pair_head_equals_closed_form():
    """Two parallel fixed-f pipes: h = Q^2 / (sum 1/sqrt(r_i))^2 with r = 8(fL/D + K)/(g pi^2 D^4)."""
    def r(length, d, f, k):
        return 8.0 * (f * length / d + k) / (G * math.pi**2 * d**4)

    q = 0.12
    rp = (1 / math.sqrt(r(1000.0, 0.3, 0.02, 0.0)) + 1 / math.sqrt(r(800.0, 0.2, 0.025, 2.0))) ** -2
    curve = network_system_curve(_pipes(), "A", "B", static_head_m=15.0)
    assert curve.head(q) == pytest.approx(15.0 + rp * q**2, rel=1e-9)
    assert curve.head(q) == pytest.approx(20.301728144578185, rel=1e-12)


def test_report_records_the_live_f10_refusal():
    """The module report's F10 line is the message the code gives today."""
    import importlib.util
    import json
    from pathlib import Path

    builder = Path(__file__).resolve().parents[2] / "scripts/reports/build_process_piping_module_report.py"
    spec = importlib.util.spec_from_file_location("process_piping_report_f10", builder)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    results = module.kit.delivered(module.SPEC, module.build) / "results.json"
    recorded = json.loads(results.read_text(encoding="utf-8"))["network"]["f10_unknown_sink"]
    with pytest.raises(ValueError) as error:
        network_system_curve(_pipes(), "A", "99")
    assert recorded == f"ValueError: {error.value}"
