"""Synthetic motion and sampling checks for operating decisions."""
from dataclasses import replace
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.motion_forecast import (
    AnalyticRAO, GridRAO, WaveComponent, WaveForecast, reconstruct_motion,
)
from digitalmodel.motion_forecast.conventions import RAOSource
from digitalmodel.motion_forecast.criteria import load_criteria
from digitalmodel.motion_forecast.cummins import cummins_forecast
from digitalmodel.motion_forecast.decision import rolling_decision
from digitalmodel.motion_forecast.irf import reconstruct_motion_irf
from digitalmodel.motion_forecast.measured import MeasuredMotion
from digitalmodel.motion_forecast.models import DOF_NAMES, MotionForecast
from digitalmodel.motion_forecast.reconcile import measured_status


def measured(**fields):
    t = np.arange(3.)
    return MeasuredMotion(t, {name: fields.get(name, t * 0) for name in DOF_NAMES})


def test_velocity_units():
    with pytest.raises(ValueError, match="unit"):
        replace(load_criteria()["crane_lift"], caution=35, limit=50, unit="cm/s")


def test_helideck_offset():
    data = measured(pitch=np.arange(3.))
    status = measured_status(data, load_criteria()["helideck_landing"], offset=(35, 0, 0))
    assert status.current_value == pytest.approx(35 * np.pi / 180)
    assert status.display == "NO-GO"


def test_sensor_dropout():
    data = measured(heave=np.ma.array([0., 0., 0.], mask=[False, False, True]))
    assert measured_status(data, load_criteria()["helideck_landing"]).display == "NO-GO"


def irf(dofs):
    waves = WaveForecast([WaveComponent(np.pi / 4, 1, -np.pi / 2)], horizon=40)
    return reconstruct_motion_irf(waves, AnalyticRAO({"heave": lambda w, h: 1}),
                                  dt=.2, tau_max=10, omega_max=5*np.pi, n_omega=501, dofs=dofs)


def test_future_irf_origin():
    motion = irf(("heave",))
    assert motion.t[0] == 10
    with pytest.raises(ValueError, match="origin"):
        rolling_decision(motion, load_criteria()["helideck_landing"])


def test_declared_phase_lag(tmp_path):
    # Orcina vessel type conventions, crest reference: 0.8*cos(90°-30°).
    source = Path(__file__).parent / "fixtures/orcaflex_rao_min.yml"
    path = tmp_path / "lag.yml"
    path.write_text(source.read_text().replace("RAOPhaseConvention: leads", "RAOPhaseConvention: lags"))
    grid = GridRAO.from_file(str(path), RAOSource.ORCAFLEX)
    waves = WaveForecast([WaveComponent(2*np.pi/10, 1, 0)], horizon=10)
    assert reconstruct_motion(waves, grid, dt=.5).dof["heave"][5] == pytest.approx(.4)


def test_aliasing_at_nyquist():
    # With dt=2, every sample of sin(pi*t/2) vanishes.
    waves = WaveForecast([WaveComponent(np.pi/2, 1, -np.pi/2)], horizon=10)
    with pytest.raises(ValueError, match="Nyquist"):
        cummins_forecast(waves, AnalyticRAO({"heave": lambda w, h: 1e6}), "heave",
                         mass=1e6, a_inf=0, stiffness=1e6*(np.pi/4)**2, kernel=np.zeros(6), dt=2)


def test_unordered_forecast():
    t = np.array([0., 2., 1.])
    motion = MotionForecast(t, dict(roll=2*np.sin(np.pi*t/4), pitch=t*0), origin_time=0, horizon=2)
    criterion = replace(load_criteria()["helideck_landing"], governing="helideck_inclination",
                        limit=1, unit="deg")
    with pytest.raises(ValueError, match="increasing"):
        rolling_decision(motion, criterion)


def test_duplicate_irf_dof():
    with pytest.raises(ValueError, match="distinct"):
        irf(("heave", "heave"))


def _orcaflex(tmp_path, *, conv="leads", units="degrees", ref="crest", phase="30.0"):
    text = (Path(__file__).parent / "fixtures/orcaflex_rao_min.yml").read_text()
    text = (text.replace("RAOPhaseConvention: leads", f"RAOPhaseConvention: {conv}")
            .replace("RAOPhaseUnitsConvention: degrees", f"RAOPhaseUnitsConvention: {units}")
            .replace("RAOPhaseRelativeToConvention: crest", f"RAOPhaseRelativeToConvention: {ref}")
            .replace("0.80, 30.0,", f"0.80, {phase},"))
    path = tmp_path / "rao.yml"
    path.write_text(text)
    grid = GridRAO.from_file(str(path), RAOSource.ORCAFLEX)
    waves = WaveForecast([WaveComponent(2*np.pi/10, 1, 0)], horizon=10)
    return reconstruct_motion(waves, grid, dt=.5)


def test_radian_phase_lag(tmp_path):
    # A 90 deg lag, crest reference: heave 0.8*sin(wt); 0.518626 m/s by the
    # three-point endpoint at t=0, over the 0.40 m/s limit (second reader R2-1).
    helideck = load_criteria()["helideck_landing"]
    radians = rolling_decision(_orcaflex(tmp_path, conv="lags", units="radians",
                                         phase="1.5707963267948966"), helideck)
    degrees = rolling_decision(_orcaflex(tmp_path, conv="lags", phase="90.0"), helideck)
    assert radians.current_value == pytest.approx(degrees.current_value)
    assert radians.current_value == pytest.approx(0.518626, abs=1e-6)
    assert radians.display == "NO-GO"


def test_trough_phase_reference(tmp_path):
    # Trough reference: crest lead = -90 + 180 = 90 deg; 0.8*cos(90+90 deg) = -0.8 m at 2.5 s.
    motion = _orcaflex(tmp_path, conv="lags", ref="trough", phase="90.0")
    assert motion.dof["heave"][5] == pytest.approx(-.8)


@pytest.mark.parametrize("change", [dict(ref="zero up-crossing"), dict(ref="zero down-crossing"),
                                    dict(units="grads"), dict(ref="null"), dict(units="null")])
def test_unsupported_phase_settings(tmp_path, change):
    with pytest.raises(ValueError, match="RAOPhase"):
        _orcaflex(tmp_path, **change)


def test_phase_sign_needs_all_settings():
    from digitalmodel.motion_forecast.conventions import normalize_phase_deg
    with pytest.raises(ValueError, match="RAOPhaseUnitsConvention"):
        normalize_phase_deg([90.0], RAOSource.ORCAFLEX, phase_convention="lags",
                            phase_reference="crest")
    with pytest.raises(ValueError, match="RAO phase"):
        normalize_phase_deg([np.nan], RAOSource.ORCAFLEX, phase_convention="lags",
                            phase_units="degrees", phase_reference="crest")


def _reduced(dofs, rotation):
    waves = WaveForecast([WaveComponent(2*np.pi/10, 1, 0)], horizon=10)
    rao = AnalyticRAO({"heave": lambda w, h: 0.5, rotation: lambda w, h: 2j})
    return reconstruct_motion(waves, rao, dt=.5, dofs=dofs)


@pytest.mark.parametrize("dofs, rotation, offset", [
    (("heave", "pitch"), "pitch", (35, 0, 0)),
    (("heave", "roll"), "roll", (0, np.int32(-35), 0)),
])
def test_reduced_forecast_offset(dofs, rotation, offset):
    # Only the rotation with a nonzero lever arm is read (second reader R2-2).
    helideck = load_criteria()["helideck_landing"]
    reduced = rolling_decision(_reduced(dofs, rotation), helideck, offset=offset)
    motion = _reduced(dofs, rotation)
    other = ({"roll", "pitch"} - {rotation}).pop()
    full = MotionForecast(motion.t, {**motion.dof, other: motion.t * 0},
                          origin_time=motion.origin_time, horizon=motion.horizon)
    assert reduced.current_value == pytest.approx(
        rolling_decision(full, helideck, offset=offset).current_value)
    # Analytic speed at zero is 70*pi/180*w = 0.767636 m/s. The sampled
    # endpoint uses (-3*z(0) + 4*z(dt) - z(2*dt)) / (2*dt) with dt = 0.5 s.
    phase = np.arange(3) * 0.5 * 2 * np.pi / 10
    z = 0.5 * np.cos(phase) + np.deg2rad(70) * np.sin(phase)
    assert reduced.current_value == pytest.approx(-3 * z[0] + 4 * z[1] - z[2])
    assert reduced.display == "NO-GO"


@pytest.mark.parametrize("offset", [(np.nan, 0, 0), (True, 0, 0), (None, 0, 0),
                                    (1j, 0, 0), (np.timedelta64(1), 0, 0), ("35", 0, 0),
                                    (35, 0), "350"])
def test_offset_domain(offset):
    motion = _reduced(("heave", "pitch"), "pitch")
    with pytest.raises((TypeError, ValueError)):
        rolling_decision(motion, load_criteria()["helideck_landing"], offset=offset)


@pytest.mark.parametrize("rotation,offset", [
    ("PitchPositiveBow", (np.int32(35), 0, 0)),
    ("RollPositiveStarboard", (0, np.int32(-35), 0)),
])
def test_orcaflex_directions_at_helideck(tmp_path, rotation, offset):
    # Orcina vessel type directions are independent. At the forward or
    # starboard point the two motions in this case add to -A sin(omega t).
    data = yaml.safe_load((Path(__file__).parent / "fixtures/orcaflex_rao_min.yml").read_text())
    vessel = data["VesselTypes"][0]
    row = vessel["Draughts"][0]["DisplacementRAOs"]["RAOs"][0]["RAOPeriodOrFrequency"][0]
    waves = WaveForecast([WaveComponent(2*np.pi/10, 1, 0)], horizon=10)
    path = tmp_path / "directions.yml"
    amplitude = 0.8 + 35 * np.deg2rad(1.5)
    speed = amplitude * (4 * np.sin(np.pi/10) - np.sin(np.pi/5))
    for heave, angle in [("up", "up"), ("up", "down"), ("down", "down"), ("down", "up")]:
        vessel["HeavePositive"] = heave
        vessel[rotation] = angle
        row[6] = 90 if heave == "up" else -90
        row[7:11] = [0, 0, 0, 0]
        start = 9 if rotation == "PitchPositiveBow" else 7
        row[start:start+2] = [1.5, 90 if angle == "up" else -90]
        path.write_text(yaml.safe_dump(data))
        grid = GridRAO.from_file(str(path), RAOSource.ORCAFLEX)
        motion = reconstruct_motion(waves, grid, dt=0.5)
        status = rolling_decision(motion, load_criteria()["helideck_landing"], offset=offset)
        assert status.current_value == pytest.approx(speed)
        assert status.display == "NO-GO"
        assert motion.dof["heave"][5] == pytest.approx(-0.8)


@pytest.mark.parametrize("key", ["HeavePositive", "PitchPositiveBow", "RollPositiveStarboard"])
def test_orcaflex_needs_explicit_directions(tmp_path, key):
    data = yaml.safe_load((Path(__file__).parent / "fixtures/orcaflex_rao_min.yml").read_text())
    vessel = data["VesselTypes"][0]
    path = tmp_path / "unknown.yml"
    for bad in ("", "sideways", True, None, np.nan):
        if bad == "":
            del vessel[key]
        else:
            vessel[key] = bad
        path.write_text(yaml.safe_dump(data))
        with pytest.raises(ValueError, match=key):
            GridRAO.from_file(str(path), RAOSource.ORCAFLEX)


@pytest.mark.parametrize("bad", [True, "0.8", None, float("nan")])
def test_orcaflex_invalid_amplitude_column(tmp_path, bad):
    data = yaml.safe_load((Path(__file__).parent / "fixtures/orcaflex_rao_min.yml").read_text())
    for heading in data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]["RAOs"]:
        for row in heading["RAOPeriodOrFrequency"]:
            row[5] = bad
    path = tmp_path / "bad-heave.yml"
    path.write_text(yaml.safe_dump(data))
    with pytest.raises((TypeError, ValueError)):
        GridRAO.from_file(str(path), RAOSource.ORCAFLEX)


@pytest.mark.parametrize("key,value", [
    ("RAOResponseUnits", "radians"), ("RAOWaveUnit", "steepness"),
    ("RAODirection", True), ("RAOPeriodOrFrequency", True),
])
def test_orcaflex_rejects_unsupported_grid_input(tmp_path, key, value):
    data = yaml.safe_load((Path(__file__).parent / "fixtures/orcaflex_rao_min.yml").read_text())
    vessel = data["VesselTypes"][0]
    heading = vessel["Draughts"][0]["DisplacementRAOs"]["RAOs"][0]
    if key == "RAODirection":
        heading[key] = value
    elif key == "RAOPeriodOrFrequency":
        heading[key][0][0] = value
    else:
        vessel[key] = value
    path = tmp_path / "unsupported.yml"
    path.write_text(yaml.safe_dump(data))
    with pytest.raises((TypeError, ValueError)):
        GridRAO.from_file(str(path), RAOSource.ORCAFLEX)


def test_orcaflex_missing_row_cannot_authorize_landing(tmp_path):
    data = yaml.safe_load((Path(__file__).parent / "fixtures/orcaflex_rao_min.yml").read_text())
    tables = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]["RAOs"]
    for table in tables:
        table["RAOPeriodOrFrequency"][0][6] = 90
    path = tmp_path / "landing.yml"
    path.write_text(yaml.safe_dump(data))
    grid = GridRAO.from_file(str(path), RAOSource.ORCAFLEX)
    waves = WaveForecast([WaveComponent(np.pi / 5, 2, 0, 45)], horizon=10)
    motion = reconstruct_motion(waves, grid, dt=0.5)
    status = rolling_decision(motion, load_criteria()["helideck_landing"], offset=(35, 0, 0))
    # A 2 m wave at the midpoint gives the sum of the two in-phase transfers.
    amplitude = 0.80 + 0.85 - 35 * np.deg2rad(1.5)
    endpoint_speed = amplitude * (4 * np.sin(np.pi / 10) - np.sin(np.pi / 5))
    assert status.current_value == pytest.approx(endpoint_speed)
    assert status.display == "NO-GO"

    rows = tables[1]["RAOPeriodOrFrequency"]
    rows[0][1:] = [0] * 12
    path.write_text(yaml.safe_dump(data))
    zero = GridRAO.from_file(str(path), RAOSource.ORCAFLEX)
    assert zero.H("heave", np.pi / 5, 90) == 0
    rows.pop(0)  # Keep the 5 s row at 90 degrees.
    path.write_text(yaml.safe_dump(data))
    with pytest.raises(ValueError, match="Missing RAO.*90 deg"):
        GridRAO.from_file(str(path), RAOSource.ORCAFLEX)


@pytest.mark.parametrize("missing", ["table", "rows", "direction", "all tables"])
def test_orcaflex_missing_heading_table(tmp_path, missing):
    data = yaml.safe_load((Path(__file__).parent / "fixtures/orcaflex_rao_min.yml").read_text())
    raw = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]
    if missing == "table":
        del raw["RAOs"][1]["RAOPeriodOrFrequency"]
    elif missing == "rows":
        raw["RAOs"][1]["RAOPeriodOrFrequency"] = []
    elif missing == "direction":
        raw["Headings"] = [0, 90]
        raw["RAOs"].pop()
    else:
        raw.update(Headings=[0, 90], Periods=[5, 10])
        del raw["RAOs"]
    path = tmp_path / "incomplete.yml"
    path.write_text(yaml.safe_dump(data))
    with pytest.raises(ValueError, match="Missing RAO"):
        GridRAO.from_file(str(path), RAOSource.ORCAFLEX)


def test_orcaflex_repeated_row_cannot_fill_a_gap(tmp_path):
    data = yaml.safe_load((Path(__file__).parent / "fixtures/orcaflex_rao_min.yml").read_text())
    rows = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]["RAOs"][1]["RAOPeriodOrFrequency"]
    rows[0] = rows[1].copy()
    path = tmp_path / "duplicate.yml"
    path.write_text(yaml.safe_dump(data))
    with pytest.raises(ValueError, match="Duplicate RAO"):
        GridRAO.from_file(str(path), RAOSource.ORCAFLEX)


def test_orcaflex_grid_handles_typed_cells_before_indexing(monkeypatch):
    path = Path(__file__).parent / "fixtures/orcaflex_rao_min.yml"
    data = yaml.safe_load(path.read_text())
    raw = data["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]
    table = raw["RAOs"][0]
    row = table["RAOPeriodOrFrequency"][0]
    raw.update(Headings=[np.int32(0), 90], Periods=[np.int32(10), 5])
    monkeypatch.setattr(yaml, "safe_load_all", lambda stream: [data])
    for record, key in [(raw["Headings"], 0), (raw["Periods"], 0),
                        (table, "RAODirection"), (row, 0), (row, 5), (row, 6)]:
        original = record[key]
        record[key] = np.int32(original)
        assert GridRAO.from_file(str(path), RAOSource.ORCAFLEX).freqs.size == 2
        for bad in (False, np.bool_(False), np.ma.masked, np.nan, None, 1j, "bad", "0",
                    timedelta(seconds=1), datetime.min, np.timedelta64(0, "s"), np.datetime64("NaT")):
            record[key] = bad
            with pytest.raises((TypeError, ValueError)):
                GridRAO.from_file(str(path), RAOSource.ORCAFLEX)
        record[key] = original
