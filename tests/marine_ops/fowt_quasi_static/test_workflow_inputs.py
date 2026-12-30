"""Synthetic panel and line data with hand checks, independent of optional solvers."""
import json
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.marine_ops.fowt_quasi_static import mooring, report, workflow as wf


@pytest.mark.parametrize("factor", [0, -1, True, np.inf, np.nan])
def test_design_factor(monkeypatch, factor):
    monkeypatch.setattr(mooring, "forces", lambda *_: None)
    system = SimpleNamespace(lineList=[
        SimpleNamespace(TA=t, TB=t, fA=[1, 0, 0], LBot=0, reference_index=i)
        for i, t in enumerate([4e6, 12e6, 5e6])])
    basis = {"analysis": {"intact_tension_factor": {"value": factor}},
             "mooring": {"minimum_breaking_load": {"value": 10e6}}}

    def governing():
        return wf._design_tensions(system, np.zeros(6), [{"maximum": 0}] * 2, basis, False)[2]

    with pytest.raises((ValueError, TypeError), match="factor"):
        governing()
    basis["analysis"]["intact_tension_factor"]["value"] = 1
    assert governing()["line"] == 2
    assert governing()["utilisation"] == 1.2


def panels(omega=(0.05, 1, 2)):
    excitation = np.zeros((len(omega), 3, 6))
    excitation[:, :, ::2] = 1
    excitation[:, 1, 2] = 2
    return dict(omega=np.array(omega), added=np.tile(np.eye(6), (len(omega), 1, 1)),
                radiation=np.zeros((len(omega), 6, 6)), excitation=excitation)


@pytest.fixture
def resonance(tmp_path, monkeypatch):
    basis = {"system": {"adopted_reading": "at_cg"}, "published": {"displacement": {"value": 1}},
             "analysis": {"additional_damping": {"value": .08}, "headings": {"value": [0, 30, 60]}}}
    for name in ("fine", "coarse"):
        data = panels()
        data["added"][:, 0, 0] = 0  # unit surge mass and stiffness
        np.savez(tmp_path / f"{name}.npz", **data)
        (tmp_path / f"{name}-hydrostatics.json").write_text(json.dumps(
            {"volume": 1, "stiffness": np.diag([1., 10., 1., 10., 1., 10.]).tolist()}))
    for name in ("verify_retained_panels", "mooring_system", "load_cases", "_case_inertia_sensitivity",
                 "_hydrostatic_validation", "analytical_volume"):
        monkeypatch.setattr(wf, name, lambda *_: None)
    monkeypatch.setattr(wf, "load_basis", lambda _: basis)
    monkeypatch.setattr(wf, "aggregate", lambda *_: dict(mass=1, cg=np.zeros(3)))
    monkeypatch.setattr(wf, "stiffness", lambda *_: np.zeros((6, 6)))
    monkeypatch.setattr(wf, "natural_periods", lambda *_: np.ones(6))
    monkeypatch.setattr(wf, "mass_matrix", lambda _, reading, *args: np.eye(6) * (1 if reading == "at_cg" else 2))
    # Inspect the resonance sample before plot thinning (the damped peak shifts).
    monkeypatch.setattr(wf, "_plot_indices", lambda rao: np.arange(len(rao)))
    return basis


def test_projection_at_configured_damping(tmp_path, resonance):
    result = wf.summarise(tmp_path, tmp_path)
    # Reflection leaves a diagonal mass unchanged. At omega=1, |H| = 1/(2*zeta).
    assert result["projection_sensitivity"]["surge_peak_difference_percent"] == pytest.approx(0)
    assert result["rao_amplitude"][result["omega"].index(1)][0][0] == pytest.approx(6.25)


@pytest.mark.parametrize("headings", [[0, 90], [0, 30, 60, 90]])
def test_heading_envelope(monkeypatch, headings):
    monkeypatch.setattr(wf, "_case", lambda *args, **kw: {"governing": {"line": 1}, "index": args[3]})
    cases = wf.load_cases({"analysis": {"headings": {"value": headings}}}, {}, {})
    assert [case["index"] for case in cases] == [i for i in range(len(headings)) for _ in range(4)]


def test_peak_heading():
    assert wf.convergence(panels(), panels(), [0, 45, 90])[2]["heading"] == 45


def test_unmatched_frequencies():
    with pytest.raises(ValueError, match="frequenc"):
        wf.convergence(panels([.5, .75, 1]), panels([.5, 1]))


@pytest.mark.parametrize("source,target", [([.5, 1], [.6, 1.2, .9]), ([.5, 1, .75, 1.25], [.75]),
                                           ([.5, np.nan, 1], [.75]), ([.5, 1], [np.nan])])
def test_interpolation_domain(source, target):
    with pytest.raises(ValueError):
        wf.interpolate_hydrodynamics(panels(source), np.array(target))


@pytest.mark.parametrize("key", ["added", "radiation", "excitation"])
def test_missing_endpoint(key):
    data = panels([.5, 1])
    data[key] = np.ma.array(data[key])
    data[key][1, 0, 0] = np.ma.masked
    with pytest.raises(ValueError, match="masked"):
        wf.interpolate_hydrodynamics(data, np.array([.75]))


def test_reaction_mass():
    def vertical(mass):
        return wf.constraint_reaction(np.zeros(6), mass, np.zeros(3), 20000, np.zeros(3), 1025, 9.81)[0]
    with pytest.raises(ValueError, match="mass"):
        vertical(-20e6)
    assert vertical(20e6) == pytest.approx(-4.905e6)


def test_report_identifies_exported_response(tmp_path, resonance):
    result = wf.summarise(tmp_path, tmp_path)
    for phase in (False, True):
        caption = report._plots(result, phase=phase).split("class='caption'>")[1]
        assert "8 % additional damping" in caption
        assert "centre of gravity" in caption
    method = report._methodology(result)
    assert "8 % critical damping" in method
    assert "centre of gravity" in method and "tower-top reading is adopted" not in method
    assert "At 8 % additional damping" in report._sensitivity(result)


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.ma.masked, None, np.nan,
                                 np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
                                 1+0j, "bad", -0.01])
def test_invalid_response_damping(tmp_path, resonance, bad):
    resonance["analysis"]["additional_damping"]["value"] = bad
    with pytest.raises((ValueError, TypeError), match="additional_damping"):
        wf.summarise(tmp_path, tmp_path)
