"""FPSO audit cases for inverse pretension, horizontal balance and chain lookup."""

import math
from pathlib import Path
from types import SimpleNamespace

import pytest
import yaml

from digitalmodel.marine_ops.marine_engineering.mooring_analysis.component_database import (
    ChainGrade, ChainProperties, LinkType,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_workflow import (
    FPSOMooringFullWorkflow,
)


# The namespace the workflow reads. A dotted path can resolve to the aliased package
# digitalmodel.marine_engineering when another test imported that first.
WORKFLOW_GLOBALS = FPSOMooringFullWorkflow._static_equilibrium.__globals__


@pytest.fixture
def chain():
    # Audit line properties. The placeholder MBL in kN is unused by force balance.
    return SimpleNamespace(weight_force_water=98.1, stiffness=1e6, mbl=1.0)


def test_item18_unreachable_pretension(chain):
    with pytest.raises(ValueError, match="pretension"):
        FPSOMooringFullWorkflow()._baseline_span(chain, 100, 200, 10e6)


def test_item18_bracket_without_target_rejected(chain, monkeypatch):
    workflow = FPSOMooringFullWorkflow()

    def discontinuous_tension(solver, length, span, depth, weight, source):
        return {"horizontal_tension_N": 500.0 if span < 100.0 else 1500.0}

    monkeypatch.setattr(workflow, "_solve_line", discontinuous_tension)
    with pytest.raises(ValueError, match="pretension"):
        workflow._baseline_span(chain, 100, 200, 1000)


def test_item18_nonfinite_bracket_endpoint_rejected(chain, monkeypatch):
    workflow = FPSOMooringFullWorkflow()

    def missing_lower_tension(solver, length, span, depth, weight, source):
        return {"horizontal_tension_N": math.nan if span < 100.0 else 1500.0}

    monkeypatch.setattr(workflow, "_solve_line", missing_lower_tension)
    with pytest.raises(ValueError, match="pretension"):
        workflow._baseline_span(chain, 100, 200, 1000)


@pytest.fixture
def three_lines(chain):
    return FPSOMooringFullWorkflow()._line_model(
        {"loa": 30.0},
        {"n_lines": 3, "line_length": 200.0, "water_depth": 100.0, "pretension": 1000.0},
        chain,
    )


def test_item19_oblique_load_balances_both_components(three_lines):
    heading = math.radians(20)
    fx, fy = 1000 * math.cos(heading), 1000 * math.sin(heading)
    equilibrium, lines = FPSOMooringFullWorkflow()._static_equilibrium(
        {"total_heading_deg": 20, "total_force_N": 1000}, three_lines
    )
    # Sum the returned line loads towards each anchor at the reported offset.
    for line in lines:
        angle = math.radians(line["heading_deg"])
        dx = three_lines["baseline_span"] * math.cos(angle) - equilibrium["offset_x_m"]
        dy = three_lines["baseline_span"] * math.sin(angle) - equilibrium["offset_y_m"]
        span = math.hypot(dx, dy)
        fx += line["horizontal_tension_N"] * dx / span
        fy += line["horizontal_tension_N"] * dy / span
    assert (fx, fy) == pytest.approx((0, 0), abs=0.01)


def test_item20_unresolved_giganewton_load(three_lines):
    with pytest.raises(ValueError, match="(?i)equilibrium"):
        FPSOMooringFullWorkflow()._static_equilibrium(
            {"total_heading_deg": 20, "total_force_N": 1e9}, three_lines
        )


EXAMPLE = Path(__file__).resolve().parents[3] / "examples/workflows/fpso-mooring-full/input.yml"


def _example_cfg(tmp_path):
    cfg = yaml.safe_load(EXAMPLE.read_text())
    summary, tensions = tmp_path / "summary.json", tmp_path / "tensions.csv"
    cfg["output"] = {"summary_json": str(summary), "line_tensions_csv": str(tensions)}
    return cfg, summary, tensions


def test_item21_example_requires_chain_record(tmp_path):
    # Without an explicit screening basis the lookup needs a database record.
    cfg, summary, tensions = _example_cfg(tmp_path)
    cfg["mooring"].pop("chain_source", None)
    with pytest.raises(ValueError, match="Chain database is empty"):
        FPSOMooringFullWorkflow().router(cfg)
    assert not summary.exists() and not tensions.exists()


def test_item21_example_empirical_screening_is_reported(tmp_path):
    # Design decision (#4278 item 18): the shipped example names its empirical screening basis.
    cfg, summary, tensions = _example_cfg(tmp_path)
    assert cfg["mooring"]["chain_source"] == "empirical_screening"
    result = FPSOMooringFullWorkflow().router(cfg)["fpso_mooring_full"]
    assert result["chain_source"] == "empirical screening, certification not specified"
    assert result["chain"]["certification"] == "not specified"
    assert summary.exists() and tensions.exists()


def test_item21_unknown_chain_source_rejected(tmp_path):
    cfg, _, _ = _example_cfg(tmp_path)
    cfg["mooring"]["chain_source"] = "catalogue"
    with pytest.raises(ValueError, match="chain_source"):
        FPSOMooringFullWorkflow().router(cfg)


def test_item21_formula_chain_has_no_claim_of_certification():
    chain = ChainProperties.from_excel_formula(120, ChainGrade.R4, LinkType.STUDLESS)
    assert chain.certification == "not specified"


def test_item21_formula_chain_properties_cite_sources(tmp_path, capsys):
    # #4363: each formula property now names its published source, so the
    # "placeholder" label is gone. The chain's certification is still not
    # specified, so the safety factor stays a screening result, not a pass or
    # fail. R4 120 mm MBL = 0.0274 x 120^2 x (44 - 0.08 x 120) = 13572.864 kN
    # (Ramnas brochure p. 8 lists 13573 kN).
    cfg, summary, _ = _example_cfg(tmp_path)
    result = FPSOMooringFullWorkflow().router(cfg)["fpso_mooring_full"]
    status = result["chain_property_status"]
    assert set(status) == {"mbl", "ea", "weight"}
    assert "placeholder" not in " ".join(status.values())
    assert status["mbl"].startswith("DNV-OS-E302 (Oct 2008) Ch.2 Sec.2 Table C1")
    assert status["ea"].startswith("Orcina OrcaFlex help \"Chain\"")
    assert status["weight"].startswith("Orcina OrcaFlex help \"Chain\"")
    assert "in air" in status["weight"]
    assert "1 - 1025/7850" in status["weight"]
    assert result["chain"]["weight_air"] == pytest.approx(286.56)
    assert result["chain"]["weight_water"] == pytest.approx(286.56 * 6825 / 7850)
    assert result["chain"]["mbl"] == pytest.approx(13572.864, abs=1e-6)
    verdict = result["summary"]["verdict"]
    assert verdict.startswith("screening result")
    assert "placeholder" not in verdict
    assert "not a pass or fail" in verdict
    saved = __import__("json").loads(summary.read_text(encoding="utf-8"))
    assert saved["summary"]["verdict"] == verdict


def test_item21_database_chain_has_no_placeholder_verdict(monkeypatch, tmp_path):
    cfg, _, _ = _example_cfg(tmp_path)
    cfg["mooring"].pop("chain_source")
    formula = ChainProperties.from_excel_formula(120, ChainGrade.R4, LinkType.STUDLESS)
    from digitalmodel.marine_ops.marine_engineering.mooring_analysis import component_database
    monkeypatch.setattr(component_database.ComponentDatabase, "get_chain",
                        lambda self, *args, **kwargs: formula)
    result = FPSOMooringFullWorkflow().router(cfg)["fpso_mooring_full"]
    assert "chain_property_status" not in result
    assert "verdict" not in result["summary"]


@pytest.mark.parametrize("diameter", [-120, 0, math.nan, math.inf, -math.inf])
@pytest.mark.parametrize("source", [None, "empirical_screening"])
def test_chain_diameter_must_be_finite_and_positive(diameter, source):
    mooring = {"chain_diameter": diameter}
    if source is not None:
        mooring["chain_source"] = source
    with pytest.raises(ValueError, match="chain_diameter must be finite and positive"):
        FPSOMooringFullWorkflow()._chain_properties(mooring)


@pytest.mark.parametrize("diameter", [True, "120"])
def test_screening_rejects_coerced_diameter(tmp_path, diameter):
    cfg, summary, tensions = _example_cfg(tmp_path)
    cfg["mooring"]["chain_diameter"] = diameter
    with pytest.raises(TypeError, match="chain_diameter"):
        FPSOMooringFullWorkflow().router(cfg)
    assert not summary.exists() and not tensions.exists()


@pytest.mark.parametrize("field", ["top_tension_N", "safety_factor"])
@pytest.mark.parametrize("bad", [math.nan, math.inf, True, 0, -1])
def test_screening_summary_cannot_hide_invalid_line(tmp_path, field, bad):
    cfg, _, _ = _example_cfg(tmp_path)
    workflow = FPSOMooringFullWorkflow()
    chain = workflow._chain_properties(cfg["mooring"])
    line = {"line_id": 1, "top_tension_N": 1e6, "safety_factor": chain.mbl / 1000}
    spectrum = dict(m0=1, Hs_check=4, Tz=10, peak_frequency=0.6)
    with pytest.raises((TypeError, ValueError), match=field):
        workflow._result(cfg, {}, spectrum, chain, {}, [line, {**line, "line_id": 2, field: bad}])


def test_pretension_readback_uses_relative_tolerance(chain, monkeypatch):
    workflow = FPSOMooringFullWorkflow()
    monkeypatch.setitem(WORKFLOW_GLOBALS, "baseline_bounds", lambda *args: (1.0, 1.0))
    monkeypatch.setattr(workflow, "_solve_line", lambda *args: {
        "horizontal_tension_N": 1e8 + 0.1,
    })
    assert workflow._baseline_span(chain, 100, 200, 1e8) == 1.0


@pytest.mark.parametrize("residual,accepted", [(0.1, True), (10.0, False), (math.nan, False)])
def test_equilibrium_relative_force_readback(three_lines, monkeypatch, residual, accepted):
    workflow = FPSOMooringFullWorkflow()
    monkeypatch.setattr(workflow, "_line_tensions", lambda *args: [])
    monkeypatch.setattr(workflow, "_restoring_force", lambda *args: [-1e8 + residual, 0])
    monkeypatch.setitem(WORKFLOW_GLOBALS, "least_squares", lambda *args, **kwargs: SimpleNamespace(
        x=__import__("numpy").zeros(2), success=True,
    ))
    forces = {"total_force_N": 1e8, "total_heading_deg": 0}
    if accepted:
        equilibrium, _ = workflow._static_equilibrium(forces, three_lines)
        assert equilibrium["residual_fx_N"] == pytest.approx(residual)
    else:
        with pytest.raises(ValueError, match="equilibrium"):
            workflow._static_equilibrium(forces, three_lines)


@pytest.mark.parametrize("failure_at", ["trial", "optimizer", "readback"])
def test_runtime_solver_error_has_equilibrium_context(three_lines, monkeypatch, failure_at):
    workflow = FPSOMooringFullWorkflow()

    def fail(*args, **kwargs):
        raise RuntimeError("solver iteration limit")

    if failure_at == "trial":
        monkeypatch.setattr(workflow, "_line_tensions", fail)
    elif failure_at == "optimizer":
        monkeypatch.setitem(WORKFLOW_GLOBALS, "least_squares", fail)
    else:
        monkeypatch.setitem(WORKFLOW_GLOBALS, "least_squares", lambda *args, **kwargs: SimpleNamespace(
            x=__import__("numpy").zeros(2), success=True,
        ))
        monkeypatch.setattr(workflow, "_line_tensions", fail)
    with pytest.raises(ValueError, match="equilibrium"):
        workflow._static_equilibrium(
            {"total_force_N": 1000, "total_heading_deg": 20}, three_lines
        )


@pytest.mark.parametrize("heading,expected", [
    (0, (7.8930961239, 0.0)),
    (20, (7.3632915500, 2.3760473405)),
    (-20, (7.3632915500, -2.3760473405)),
    (140, (-5.7393631325, 5.1887738675)),
])
@pytest.mark.parametrize("scale", [1.0, 1e6])
def test_independent_offset_pins(chain, heading, expected, scale):
    """Independent arc-length worksheet, with no workflow solver calls.

    Exact elastic catenary with the anchor on a flat frictionless seabed,
    NREL/TP-500-41958 (2007) Eqs. 2-38a,b with C_B = 0 (#4278 item 3). With V
    the fairlead vertical force, the rise
    H/w*(sqrt(1+(V/H)^2)-1) + V^2/(2*w*EA) = 100 m fixes V, and the span is
    (L - V/w) + H/w*asinh(V/H) + H*L/EA = 121.5891722146 m at H=1000 N
    (V = 10763.589 N < w*L, so 90.28 m of line rests on the bed). The former pins, 57.822 m
    and offsets near 14.9 m, used the free-hanging equations, whose anchor
    force U = V - w*L < 0 put the line below the seabed.
    For each displaced span, bisect that relation for H; a two-component root then
    balances H towards three anchors against the 1000 N applied load. These
    literals are its displacement roots.
    Scaling weight, EA and all forces equally preserves these offsets.
    """
    scaled = SimpleNamespace(
        weight_force_water=chain.weight_force_water * scale,
        stiffness=chain.stiffness * scale, mbl=chain.mbl * scale,
    )
    workflow = FPSOMooringFullWorkflow()
    model = workflow._line_model(
        {"loa": 30.0},
        {"n_lines": 3, "line_length": 200.0, "water_depth": 100.0,
         "pretension": 1000.0 * scale}, scaled,
    )
    assert model["baseline_span"] == pytest.approx(121.5891722146, abs=1e-7)
    equilibrium, _ = workflow._static_equilibrium(
        {"total_heading_deg": heading, "total_force_N": 1000.0 * scale}, model,
    )
    assert (equilibrium["offset_x_m"], equilibrium["offset_y_m"]) == pytest.approx(
        expected, abs=1e-6,
    )
    assert abs(equilibrium["residual_fx_N"]) <= max(0.01, 1e-8 * 1000 * scale)
    assert abs(equilibrium["residual_fy_N"]) <= max(0.01, 1e-8 * 1000 * scale)


def test_zero_load_equilibrium_retains_absolute_tolerance(three_lines):
    equilibrium, _ = FPSOMooringFullWorkflow()._static_equilibrium(
        {"total_heading_deg": 0, "total_force_N": 0}, three_lines,
    )
    assert equilibrium["offset_m"] == pytest.approx(0, abs=1e-6)
    assert abs(equilibrium["residual_fx_N"]) <= 0.01
    assert abs(equilibrium["residual_fy_N"]) <= 0.01


@pytest.mark.parametrize("force,heading", [(math.nan, 0), (math.inf, 0), (1, math.nan), (-1, 0)])
def test_invalid_applied_load_has_equilibrium_context(three_lines, force, heading):
    with pytest.raises(ValueError, match="equilibrium"):
        FPSOMooringFullWorkflow()._static_equilibrium(
            {"total_heading_deg": heading, "total_force_N": force}, three_lines,
        )


@pytest.mark.parametrize("status, basis", [
    ({"mbl": "placeholder, not a certified property"}, "placeholder, not a certified property"),
    (None, "component database record"),
])
def test_tensions_csv_states_the_strength_basis(tmp_path, status, basis):
    import csv

    from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_output import (
        write_outputs,
    )

    row = {"line_id": "L1", "heading_deg": 0.0, "horizontal_span_m": 1.0, "top_tension_N": 2.0,
           "horizontal_tension_N": 1.0, "anchor_tension_N": 1.0, "safety_factor": 3.0}
    result = {"line_tensions": [row], **({"chain_property_status": status} if status else {})}
    tensions = tmp_path / "tensions.csv"
    cfg = {"output": {"summary_json": str(tmp_path / "summary.json"),
                      "line_tensions_csv": str(tensions)}}
    write_outputs(cfg, result, tmp_path)
    with tensions.open(newline="", encoding="utf-8") as stream:
        (written,) = csv.DictReader(stream)
    assert (written["safety_factor"], written["mbl_basis"]) == ("3.0", basis)
