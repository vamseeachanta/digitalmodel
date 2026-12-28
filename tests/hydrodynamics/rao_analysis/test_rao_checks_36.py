"""#36: the five RAOAnalysis checks run on OrcaFlex vessel-type displacement RAOs."""

import copy
import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction.long_wave_limits import expected_rao, wavenumber
from digitalmodel.hydrodynamics.rao_analysis import RAOAnalysis
from digitalmodel.hydrodynamics.rao_analysis import rao_checks as rc

HEADER = (
    "RAOPeriodOrFrequency, RAOSurgeAmp, RAOSurgePhase, RAOSwayAmp, RAOSwayPhase, "
    "RAOHeaveAmp, RAOHeavePhase, RAORollAmp, RAORollPhase, RAOPitchAmp, RAOPitchPhase, "
    "RAOYawAmp, RAOYawPhase"
)
DIRECTIONS = (0, 45, 90, 135, 180, 270)
PERIODS = (5.0, 10.0, 40.0, 60.0, 100.0)  # 5 s and 10 s fail the 10-length screen at 50 m
LENGTH = 50.0
A05 = (Path(__file__).resolve().parents[3] / "docs/domains/orcaflex/library/model_library"
       / "a05_catenary_with_semisub/monolithic/A05 Catenary with semisub.yml")


def _following_row(period, heading, depth=math.inf, shift_deg=0.0):
    """One OrcaFlex row (degrees, lags) of a body that follows the long-wave surface."""
    omega = 2 * math.pi / period
    row = [period]
    for dof in rc.DOFS:
        if dof == "yaw":
            row += [0.0, 0.0]
            continue
        amp = expected_rao(dof, omega, heading, depth)
        if dof in ("roll", "pitch"):
            amp = math.degrees(amp)
        lag = rc.expected_phase_lag(dof, heading)
        row += [amp, 0.0 if lag is None else (lag + shift_deg) % 360.0]
    return row


def _crest_delay_deg(period, heading, ahead_m):
    """Lag of the crest at a point ``ahead_m`` along +x of the phase origin (deep water)."""
    k = wavenumber(2 * math.pi / period, math.inf)
    return math.degrees(k * ahead_m * math.cos(math.radians(heading)))


def _vessel(depth=math.inf, **conventions):
    vt = {
        "Name": "Test vessel",
        "LengthUnits": "m",
        "RAOResponseUnits": "degrees",
        "RAOWaveUnit": "amplitude",
        "WavesReferredToBy": "period (s)",
        "RAOPhaseConvention": "lags",
        "RAOPhaseUnitsConvention": "degrees",
        "RAOPhaseRelativeToConvention": "crest",
        "SurgePositive": "forward",
        "SwayPositive": "port",
        "HeavePositive": "up",
        "RollPositiveStarboard": "down",
        "PitchPositiveBow": "down",
        "YawPositiveBow": "port",
        "Draughts": [{
            "Name": "Draught1",
            "DisplacementRAOs": {
                "RAOOrigin": [0, 0, 0],
                "PhaseOrigin": [None, None, 0],
                "RAOs": [
                    {"RAODirection": d, HEADER: [_following_row(t, d, depth) for t in PERIODS]}
                    for d in DIRECTIONS
                ],
            },
        }],
    }
    vt.update(conventions)
    return vt


def _rows(vt, direction):
    for entry in vt["Draughts"][0]["DisplacementRAOs"]["RAOs"]:
        if entry["RAODirection"] == direction:
            return entry[HEADER]
    raise KeyError(direction)


def test_wave_following_body_is_not_implausible():
    amps = rc.check_amplitudes(_vessel(), body_length_m=LENGTH, tolerance=0.05)
    assert amps["verdict"] == "not_implausible"
    assert amps["long_wave_periods"] == 3  # 40, 60 and 100 s
    assert amps["compared"] == 3 * len(DIRECTIONS) * 5
    phases = rc.check_phases(_vessel(), body_length_m=LENGTH, phase_tolerance_deg=10.0)
    assert phases["verdict"] == "not_implausible"
    # motions with a heading component >= 0.5: 3 at 0, 90, 180, 270 deg; 5 at 45 and 135 deg
    assert phases["compared"] == 3 * (4 * 3 + 2 * 5)
    assert phases["phase_origin_offset_assumed"] is True


def test_short_periods_are_not_compared():
    vt = _vessel()
    _rows(vt, 0)[0][5] = 9.0  # heave 9 m/m at 5 s, wavelength 39 m < 10 x 50 m
    assert rc.check_amplitudes(vt, body_length_m=LENGTH, tolerance=0.05)["verdict"] == "not_implausible"


def test_heave_ten_percent_high_is_implausible():
    vt = _vessel()
    _rows(vt, 0)[3][5] = 1.10  # 60 s
    result = rc.check_amplitudes(vt, body_length_m=LENGTH, tolerance=0.05)
    assert result["verdict"] == "implausible"
    (failure,) = result["failures"]
    assert (failure["dof"], failure["direction_deg"], failure["period_s"]) == ("heave", 0.0, 60.0)
    assert failure["observed"] == pytest.approx(1.10)
    assert failure["expected"] == 1.0
    # the same row passes at a 10 % tolerance
    assert rc.check_amplitudes(vt, body_length_m=LENGTH, tolerance=0.10)["verdict"] == "not_implausible"


def test_pitch_amplitude_is_compared_with_the_wave_slope():
    vt = _vessel()
    k = wavenumber(2 * math.pi / 40.0, math.inf)
    assert _rows(vt, 180)[2][9] == pytest.approx(math.degrees(k))  # deg/m in the file
    _rows(vt, 180)[2][9] *= 0.5
    (failure,) = rc.check_amplitudes(vt, body_length_m=LENGTH, tolerance=0.05)["failures"]
    assert failure["dof"] == "pitch" and failure["unit"] == "rad/m"
    assert failure["expected"] == pytest.approx(k)  # k = w^2/g = 0.002516 rad/m at 40 s, deep water
    assert failure["expected"] == pytest.approx(0.0025160, rel=1e-4)


def test_residual_motion_off_the_heading_uses_the_floor():
    vt = _vessel()
    _rows(vt, 0)[2][3] = 0.01  # sway 0.01 m/m in following seas: floor 0.05/4 x 1 = 0.0125
    assert rc.check_amplitudes(vt, body_length_m=LENGTH, tolerance=0.05)["verdict"] == "not_implausible"
    _rows(vt, 0)[2][3] = 0.02
    (failure,) = rc.check_amplitudes(vt, body_length_m=LENGTH, tolerance=0.05)["failures"]
    assert (failure["dof"], failure["basis"]) == ("sway", "floor")


def test_reversed_pitch_sign_is_a_phase_failure():
    vt = _vessel()
    _rows(vt, 0)[4][10] = 90.0  # pitch lag 90 deg at 100 s; a body following the slope lags 270 deg
    result = rc.check_phases(vt, body_length_m=LENGTH, phase_tolerance_deg=10.0)
    (failure,) = result["failures"]
    assert (failure["dof"], failure["direction_deg"], failure["period_s"]) == ("pitch", 0.0, 100.0)
    assert failure["expected_lag_deg"] == 270.0
    assert abs(failure["error_deg"]) == pytest.approx(180.0)


@pytest.mark.parametrize(
    ("dof", "heading", "lag"),
    [
        ("heave", 0, 0.0), ("heave", 90, 0.0),
        ("surge", 0, 90.0), ("surge", 180, 270.0), ("surge", 90, None),
        ("sway", 90, 90.0), ("sway", 270, 270.0),
        ("roll", 90, 90.0), ("roll", 270, 270.0),
        ("pitch", 0, 270.0), ("pitch", 180, 90.0),
    ],
)
def test_expected_long_wave_phase_lags(dof, heading, lag):
    assert rc.expected_phase_lag(dof, heading) == lag


def test_leads_radians_and_frequency_axes_give_the_same_values():
    base = rc.check_amplitudes(_vessel(), body_length_m=LENGTH, tolerance=0.05)["results"]
    for axis, convert in (("frequency (rad/s)", lambda t: 2 * math.pi / t),
                          ("frequency (Hz)", lambda t: 1 / t)):
        vt = _vessel(WavesReferredToBy=axis, RAOResponseUnits="radians",
                     RAOPhaseConvention="leads", RAOPhaseUnitsConvention="radians")
        for entry in vt["Draughts"][0]["DisplacementRAOs"]["RAOs"]:
            for row in entry[HEADER]:
                row[0] = convert(row[0])
                for i in range(6):
                    if i >= 3:  # rotations: deg -> rad
                        row[1 + 2 * i] = math.radians(row[1 + 2 * i])
                    row[2 + 2 * i] = -math.radians(row[2 + 2 * i])  # lag deg -> lead rad
        amps = rc.check_amplitudes(vt, body_length_m=LENGTH, tolerance=0.05)
        assert amps["verdict"] == "not_implausible"
        assert [r["observed"] for r in amps["results"]] == pytest.approx(
            [r["observed"] for r in base])
        assert [r["period_s"] for r in amps["results"]] == pytest.approx(
            [r["period_s"] for r in base])
        assert rc.check_phases(vt, body_length_m=LENGTH,
                               phase_tolerance_deg=10.0)["verdict"] == "not_implausible"


def test_finite_depth_surge_follows_coth_kh():
    vt = _vessel(depth=200.0)
    surge_40s = _rows(vt, 0)[2][1]
    omega = 2 * math.pi / 40.0
    k = wavenumber(omega, 200.0)
    assert surge_40s == pytest.approx(1 / math.tanh(k * 200.0))
    assert surge_40s == pytest.approx(1.5394, rel=1e-4)  # kh = 0.7746 by bisection
    assert rc.check_amplitudes(vt, body_length_m=LENGTH, tolerance=0.05,
                               water_depth_m=200.0)["verdict"] == "not_implausible"
    deep = rc.check_amplitudes(vt, body_length_m=LENGTH, tolerance=0.05)
    assert deep["verdict"] == "implausible"
    # finite depth also raises k, so the slope-driven roll and pitch differ; heave does not
    assert {f["dof"] for f in deep["failures"]} == {"surge", "sway", "roll", "pitch"}


def test_phase_origin_offset_shifts_the_expected_lag():
    vt = _vessel()
    vt["Draughts"][0]["DisplacementRAOs"]["PhaseOrigin"] = [-100.0, 0.0, 0.0]
    places = rc.check_locations(vt)
    assert places["rao_origin_m"] == [0.0, 0.0, 0.0]
    assert places["phase_origin_given"] == [True, True, True]
    # 100 m ahead of the phase origin, the crest arrives k x 100 m later in following seas:
    # 14.4 deg at 40 s, outside a 10 deg tolerance when ignored.
    result = rc.check_phases(vt, body_length_m=LENGTH, phase_tolerance_deg=10.0)
    assert result["verdict"] == "implausible"
    assert result["phase_origin_offset_assumed"] is False
    first = next(f for f in result["failures"] if f["direction_deg"] == 0.0 and f["period_s"] == 40.0)
    assert first["expected_lag_deg"] - rc.expected_phase_lag(first["dof"], 0) == pytest.approx(
        math.degrees(wavenumber(2 * math.pi / 40.0, math.inf) * 100.0))
    assert first["expected_lag_deg"] % 360 == pytest.approx(
        (rc.expected_phase_lag(first["dof"], 0) + 14.41) % 360, abs=0.01)
    for entry in vt["Draughts"][0]["DisplacementRAOs"]["RAOs"]:
        d = entry["RAODirection"]
        entry[HEADER] = [_following_row(t, d, shift_deg=_crest_delay_deg(t, d, 100.0))
                         for t in PERIODS]
    assert rc.check_phases(vt, body_length_m=LENGTH,
                           phase_tolerance_deg=10.0)["verdict"] == "not_implausible"


def test_units_are_refused_when_missing_or_not_converted():
    vt = _vessel()
    del vt["RAOPhaseConvention"]
    with pytest.raises(ValueError, match="missing convention keys: RAOPhaseConvention"):
        rc.check_units(vt)
    with pytest.raises(ValueError, match="RAOWaveUnit='steepness'"):
        rc.check_units(_vessel(RAOWaveUnit="steepness"))
    assert rc.check_units(_vessel())["RAOPhaseConvention"] == "lags"


def test_reversed_positive_directions_shift_the_phase_by_180_deg():
    """Codex review on #5501: aft-positive surge or bow-up pitch must not read as a sign error."""
    vt = _vessel(SurgePositive="aft", PitchPositiveBow="up")
    for entry in vt["Draughts"][0]["DisplacementRAOs"]["RAOs"]:
        for row in entry[HEADER]:
            row[2] = (row[2] + 180.0) % 360.0    # surge phase in the aft-positive file
            row[10] = (row[10] + 180.0) % 360.0  # pitch phase in the bow-up file
    assert _rows(vt, 0)[2][2] == pytest.approx(270.0)  # following seas, 40 s
    result = rc.check_phases(vt, body_length_m=LENGTH, phase_tolerance_deg=10.0)
    assert result["verdict"] == "not_implausible"
    row = rc.check_definitions(vt)["rows"][2]
    assert (row["surge_lag_deg"], row["pitch_lag_deg"]) == pytest.approx((90.0, 270.0))
    # the same file read as forward-positive is 180 deg out
    vt["SurgePositive"] = "forward"
    failures = rc.check_phases(vt, body_length_m=LENGTH, phase_tolerance_deg=10.0)["failures"]
    assert {f["dof"] for f in failures} == {"surge"}
    assert all(abs(f["error_deg"]) == pytest.approx(180.0) for f in failures)


def test_positive_direction_keys_are_required():
    vt = _vessel()
    del vt["SurgePositive"]
    with pytest.raises(ValueError, match="missing convention keys: SurgePositive"):
        rc.check_units(vt)
    with pytest.raises(ValueError, match="SwayPositive='aft'"):
        rc.check_units(_vessel(SwayPositive="aft"))


def test_judge_screen_never_counts_as_a_comparison():
    """Codex review on #5501: no caller gravity, so both wavelength screens agree."""
    with pytest.raises(TypeError):
        rc.check_amplitudes(_vessel(), body_length_m=LENGTH, tolerance=0.05, gravity=20.0)
    # at exactly the screen boundary neither screen compares the row
    vt = _vessel()
    k = wavenumber(2 * math.pi / 40.0, math.inf)
    at_boundary = 2 * math.pi / k / 10.0
    result = rc.check_amplitudes(vt, body_length_m=at_boundary, tolerance=0.05)
    assert result["long_wave_periods"] == 2 and result["compared"] == 2 * len(DIRECTIONS) * 5


def test_table_definition_problems_are_all_listed():
    vt = _vessel()
    raos = vt["Draughts"][0]["DisplacementRAOs"]["RAOs"]
    raos[0][HEADER][1] = raos[0][HEADER][1][:12]           # 12 values
    raos[0][HEADER][2][0] = 5.0                            # period 5 s twice
    raos[1][HEADER][3][5] = -1.0                           # negative heave amplitude
    raos.append(copy.deepcopy(raos[2]))                    # direction 90 twice
    raos.append({"RAODirection": 300, "RAOPeriodOrFrequency, RAOSurgeAmp": [[10, 1]]})
    with pytest.raises(ValueError) as excinfo:
        rc.check_definitions(vt)
    text = str(excinfo.value)
    for part in ("expected 13 values", "period 5 s is given twice",
                 "heave amplitude -1.0", "direction 90 deg is given twice",
                 "direction 300 deg: columns"):
        assert part in text


def test_infinite_period_is_read_and_not_compared():
    vt = _vessel()
    _rows(vt, 0).append(["Infinity", 2, 90, 0, 0, 1, 0, 0, 0, 0, 270, 0, 0])
    table = rc.check_definitions(vt)
    assert math.isinf(table["rows"][len(PERIODS)]["period_s"])
    assert rc.check_amplitudes(vt, body_length_m=LENGTH, tolerance=0.05)["verdict"] == "not_implausible"


def test_inputs_are_refused():
    vt = _vessel()
    for kwargs in ({"body_length_m": 0.0, "tolerance": 0.05},
                   {"body_length_m": LENGTH, "tolerance": math.nan},
                   {"body_length_m": LENGTH, "tolerance": 0.05, "water_depth_m": -1.0}):
        with pytest.raises(ValueError):
            rc.check_amplitudes(vt, **kwargs)
    with pytest.raises(ValueError, match="minimum_heading_factor"):
        rc.check_phases(vt, body_length_m=LENGTH, phase_tolerance_deg=10.0,
                        minimum_heading_factor=0.0)
    two = copy.deepcopy(vt)
    two["Draughts"].append(dict(two["Draughts"][0], Name="Draught2"))
    with pytest.raises(ValueError, match="name one"):
        rc.check_definitions(two)
    assert rc.check_definitions(two, "Draught2")["draught"] == "Draught2"
    vt["Draughts"][0]["DisplacementRAOs"]["RAOOrigin"] = [0, 0]
    with pytest.raises(ValueError, match="RAOOrigin"):
        rc.check_locations(vt)


def test_no_long_wave_period_is_not_applicable():
    # 100 s is 15,608 m long in deep water, under 10 x 2,000 m
    result = rc.check_amplitudes(_vessel(), body_length_m=2000.0, tolerance=0.05)
    assert result["verdict"] == "not_applicable" and result["compared"] == 0


def test_rao_analysis_methods_run_the_checks():
    analysis = RAOAnalysis()
    vt = _vessel()
    assert analysis.check_units(vt)["RAOWaveUnit"] == "amplitude"
    assert analysis.check_definitions(vt)["draught"] == "Draught1"
    assert analysis.check_locations(vt)["phase_origin_m"] == [None, None, 0.0]
    assert analysis.check_amplitudes(vt, body_length_m=LENGTH,
                                     tolerance=0.05)["verdict"] == "not_implausible"
    assert analysis.check_phases(vt, body_length_m=LENGTH,
                                 phase_tolerance_deg=10.0)["verdict"] == "not_implausible"


def test_orcina_a05_semisub_example():
    """Orcina's A05 example (leads, degrees): its 45 deg entries do not follow long waves."""
    model = yaml.safe_load(A05.read_text(encoding="utf-8"))
    vt = dict(model["VesselTypes"][0], LengthUnits=model["General"]["LengthUnits"])
    amps = rc.check_amplitudes(vt, body_length_m=87.0, tolerance=0.05)
    by_key = {(r["dof"], r["direction_deg"], r["period_s"]): r for r in amps["results"]}
    assert amps["long_wave_periods"] == 7  # 24 to 30 s; 23 s is 826 m, under 10 x 87 m
    surge = by_key[("surge", 45.0, 30.0)]
    assert surge["observed"] == pytest.approx(0.856)
    assert surge["expected"] == pytest.approx(math.sqrt(0.5))
    assert surge["verdict"] == "implausible"
    assert by_key[("surge", 0.0, 30.0)]["verdict"] == "not_implausible"
    assert by_key[("heave", 90.0, 30.0)]["verdict"] == "not_implausible"
    phases = rc.check_phases(vt, body_length_m=87.0, phase_tolerance_deg=10.0)
    by_key = {(r["dof"], r["direction_deg"], r["period_s"]): r for r in phases["results"]}
    # 0 deg pitch and 90 deg roll lag as the slope does; the 45 deg roll copies the pitch phase
    assert by_key[("pitch", 0.0, 30.0)]["error_deg"] == pytest.approx(5.27)
    assert by_key[("roll", 90.0, 30.0)]["error_deg"] == pytest.approx(6.27)
    assert by_key[("roll", 45.0, 30.0)]["verdict"] == "implausible"
    assert by_key[("roll", 45.0, 30.0)]["observed_lag_deg"] == pytest.approx(
        by_key[("pitch", 45.0, 30.0)]["observed_lag_deg"])


def test_rotations_and_origins_use_model_length_units():
    vt = _vessel(LengthUnits="ft")
    disp = vt["Draughts"][0]["DisplacementRAOs"]
    disp.update(RAOOrigin=[10, 0, 0], PhaseOrigin=[5, 0, 0])
    row = _following_row(40, 45)
    row[7] = row[9] = 0.101935795
    disp["RAOs"] = [{"RAODirection": 45, HEADER: [row]}]
    result = rc.check_amplitudes(vt, body_length_m=50, tolerance=0.05)
    # International foot = 0.3048 m. Convert degrees per foot to radians per metre.
    assert [f["dof"] for f in result["failures"]] == ["roll", "pitch"]
    for failure in result["failures"]:
        assert failure["observed"] == pytest.approx(0.005836992)
    locations = rc.check_locations(vt)
    assert locations["rao_origin_m"][0] == pytest.approx(3.048)
    assert locations["phase_origin_m"][0] == pytest.approx(1.524)
    del vt["LengthUnits"]
    for check in (rc.check_units, rc.check_definitions, rc.check_locations):
        with pytest.raises(ValueError, match="LengthUnits"):
            check(vt)


def test_named_draught_must_be_unique():
    vt = _vessel()
    vt["Draughts"].append(copy.deepcopy(vt["Draughts"][0]))
    vt["Draughts"][1]["DisplacementRAOs"]["RAOs"][0][HEADER][2][5] = 1.2
    with pytest.raises(ValueError, match="Draught1"):
        rc.check_amplitudes(vt, draught="Draught1", body_length_m=50, tolerance=0.05)


def test_duplicate_heading_after_rotation():
    vt = _vessel()
    raos = vt["Draughts"][0]["DisplacementRAOs"]["RAOs"]
    raos.append({"RAODirection": 360, HEADER: [_following_row(40, 0)]})
    raos[0][HEADER][2][5], raos[-1][HEADER][0][5] = 0.95, 1.05
    with pytest.raises(ValueError, match="direction 0 deg is given twice"):
        rc.check_definitions(vt)


def test_boolean_heave_is_not_a_measurement():
    vt = _vessel()
    _rows(vt, 45)[2][5] = np.bool_(True)
    with pytest.raises(ValueError, match="number"):
        rc.check_amplitudes(vt, body_length_m=50, tolerance=0.05)


@pytest.mark.parametrize("first, second", [(-127.98, 232.02), (0, 360 - 5e-13)])
def test_conflicting_decimal_headings_are_repeated(first, second):
    vt = _vessel()
    raos = vt["Draughts"][0]["DisplacementRAOs"]["RAOs"]
    raos.clear()
    for heading, heave in ((first, 0.96), (second, 1.04)):
        row = _following_row(40, heading)
        row[5] = heave
        raos.append({"RAODirection": heading, HEADER: [row]})
    with pytest.raises(ValueError, match="direction .* given twice"):
        rc.check_amplitudes(vt, body_length_m=LENGTH, tolerance=0.05)


def test_distinct_wrap_headings_and_missing_measurements():
    vt = _vessel()
    raos = vt["Draughts"][0]["DisplacementRAOs"]["RAOs"]
    raos[0]["RAODirection"] = np.int32(0)
    raos.append({"RAODirection": 359.999, HEADER: [_following_row(40, 359.999)]})
    assert {r["direction_deg"] for r in rc.check_definitions(vt)["rows"]} == {*DIRECTIONS, 359.999}
    for entry in raos:
        for row in entry[HEADER]:
            row[5] = None
    with pytest.raises(ValueError, match="not a number"):
        rc.check_definitions(vt)
