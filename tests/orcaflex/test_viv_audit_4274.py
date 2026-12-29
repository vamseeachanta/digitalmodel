"""Independent beam and response regressions for audit items 2, 3, 12 and 13."""
import csv
import importlib.util
import json
import math
from pathlib import Path

import pytest

from digitalmodel.orcaflex.viv_screening import (
    BeamProperties, BoundaryCondition, VIVScreeningInput,
    estimate_response_amplitude, strouhal_number, viv_screening,
)
from digitalmodel.orcaflex.viv_screening_workflow import VIVParametricScreeningWorkflow


# Explicit case data equal to the illustrative model defaults: the adapter
# requires every physical input to be declared (#3283 V09).
DECLARED_INPUT = {"outer_diameter": 0.273, "current_speed": 0.8,
                  "kinematic_viscosity": 1.19e-6, "mass_ratio": 1.5, "damping_ratio": 0.01}
DECLARED_BEAM = {"length": 100.0, "outer_diameter": 0.273, "inner_diameter": 0.203,
                 "youngs_modulus": 207e9, "mass_per_length": 120.0,
                 "effective_tension": 0.0, "boundary": "pinned_pinned"}


def declared(params):
    """Fill undeclared physical inputs with explicit values for the adapter."""
    return {**params,
            "input": {**DECLARED_INPUT, **(params.get("input") or {})},
            "beam": {**DECLARED_BEAM, **(params.get("beam") or {})}}


@pytest.mark.parametrize("load_ratio", [1.0, 1.01, 4.0])
def test_euler_load_cannot_pass_screen(load_ratio):
    # y=sin(pi*x/L): EI*y''''+P*y''=0 gives Pcr=pi^2*EI/L^2.
    ei = 207e9 * math.pi * (0.5**4 - 0.4**4) / 64
    pcr = math.pi**2 * ei / 100**2
    assert pcr / 1000 == pytest.approx(370.055317, rel=1e-6)
    beam = BeamProperties(outer_diameter=.5, inner_diameter=.4,
                          effective_tension=-load_ratio * pcr)
    result = viv_screening(VIVScreeningInput(), beam, n_modes=4)
    assert result.screening_pass is False
    assert result.disposition == "unstable"
    assert result.modes_checked == 0
    assert result.details == []
    with pytest.raises(ValueError, match="effective_tension"):
        beam.natural_frequency(2)


def test_rounded_euler_load_cannot_pass_screen():
    # The default beam's critical load rounds to either side of pi^2*EI/L^2.
    critical = math.pi**2 * BeamProperties().bending_stiffness / BeamProperties().length**2
    for tension in (-38674.16587444713, -math.nextafter(critical, 0.0), -critical):
        result = viv_screening(VIVScreeningInput(current_speed=0.01),
                               BeamProperties(effective_tension=tension))
        assert (result.disposition, result.screening_pass) == ("unstable", False)


@pytest.mark.parametrize("name", ["C-lockin", "C-mid", "C-nolockin"])
def test_publication_replay_matches_workflow(tmp_path, name):
    path = Path(__file__).resolve().parents[2] / "scripts/pilots/viv_pilot.py"
    spec = importlib.util.spec_from_file_location("viv_pilot_replay", path)
    pilot = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(pilot)
    case = pilot.CASES[name]
    cfg = {"basename": "viv_parametric_screening", "Analysis": {"result_folder": str(tmp_path)},
           "viv_parametric_screening": declared({**case, "n_modes": pilot.N_MODES})}
    out = VIVParametricScreeningWorkflow().router(cfg)["viv_parametric_screening"]
    _, a_d, fatigue_proxy, _ = pilot.compute_case(case)
    assert (out["a_d_ratio"], out["fatigue_proxy"]) == (a_d, fatigue_proxy)


def test_just_below_euler_load_matches_beam_column():
    ei = 207e9 * math.pi * (.5**4 - .4**4) / 64
    pcr = math.pi**2 * ei / 100**2
    beam = BeamProperties(outer_diameter=.5, inner_diameter=.4,
                          effective_tension=-.99 * pcr)
    expected = math.pi / (2 * 100**2) * math.sqrt(ei / 120) * math.sqrt(.01)
    assert beam.natural_frequency() == pytest.approx(expected)


@pytest.mark.parametrize("boundary,mode,bracket,equation", [
    (BoundaryCondition.FIXED_FREE, 1, (1, 2), lambda b: math.cosh(b)*math.cos(b)+1),
    (BoundaryCondition.FIXED_FREE, 2, (4, 5), lambda b: math.cosh(b)*math.cos(b)+1),
    (BoundaryCondition.FIXED_FIXED, 2, (7, 8), lambda b: math.cosh(b)*math.cos(b)-1),
    (BoundaryCondition.FIXED_PINNED, 3, (10, 11), lambda b: math.tan(b)-math.tanh(b)),
])
def test_modal_root_from_boundary_determinant(boundary, mode, bracket, equation):
    # Independent secant solve of the dimensional beam boundary determinant.
    # EI*y''''=m*omega^2*y, f=beta^2*sqrt(EI/m)/(2*pi*L^2).
    a, b = bracket
    for _ in range(30):
        fa, fb = equation(a), equation(b)
        if abs(fb) < 1e-9:
            break
        a, b = b, b - fb * (b-a) / (fb-fa)
    assert abs(equation(b)) < 1e-8
    ei = 207e9 * math.pi * (.273**4 - .203**4) / 64
    expected = b**2 * math.sqrt(ei / 120) / (2 * math.pi * 100**2)
    assert BeamProperties(boundary=boundary).natural_frequency(mode) == pytest.approx(expected, rel=1e-10)


@pytest.mark.parametrize("boundary", list(BoundaryCondition)[1:])
@pytest.mark.parametrize("tension", [-1., 1.])
def test_nonpinned_axial_correction_is_unqualified(boundary, tension):
    with pytest.raises(ValueError, match="effective_tension"):
        BeamProperties(boundary=boundary, effective_tension=tension).natural_frequency()


def test_every_mode_drives_response_summary(tmp_path):
    # Independently set U so pinned modes have Vr=72/n^2: 72 and 18 are above the 3 to 16 band.
    ei = 207e9 * math.pi * (.273**4 - .203**4) / 64
    f1 = math.pi / (2 * 100**2) * math.sqrt(ei / 120)
    vin = VIVScreeningInput(current_speed=72 * f1 * .273)
    result = viv_screening(vin, BeamProperties(), n_modes=4)
    assert [r['reduced_velocity'] for r in result.details] == [72, 18, 8, 4.5]
    assert result.critical_mode == 4
    # Inherited response law: exp(-.15*Ks)*(1-((Vr-6)/2)^2), Ks = pi^2 m* zeta.
    amplitude = math.exp(-.15 * math.pi**2 * 1.5 * .01) * (1 - ((4.5-6)/2)**2)
    assert result.details[3]['a_d_ratio'] == pytest.approx(amplitude, rel=1e-12)
    cfg = {'basename': 'viv_parametric_screening',
           'Analysis': {'result_folder': str(tmp_path)},
           'viv_parametric_screening': declared({'input': {'current_speed': vin.current_speed}, 'n_modes': 4})}
    out = VIVParametricScreeningWorkflow().router(cfg)['viv_parametric_screening']
    assert out['critical_mode'] == 4
    assert out['a_d_ratio'] == pytest.approx(amplitude, rel=1e-12)
    fs = .2 * vin.current_speed / .273
    assert out['fatigue_proxy'] == pytest.approx(fs * amplitude**3, rel=1e-12)
    payload = json.loads((tmp_path/'results.json').read_text())
    assert payload['screening']['a_d_ratio'] == pytest.approx(amplitude, rel=1e-12)


def test_unstable_workflow_has_no_response_proxy(tmp_path):
    ei = 207e9 * math.pi * (.5**4 - .4**4) / 64
    cfg = {'basename': 'viv_parametric_screening', 'Analysis': {'result_folder': str(tmp_path)},
           'viv_parametric_screening': declared({'beam': {'outer_diameter': .5, 'inner_diameter': .4,
                                    'effective_tension': -1.01 * math.pi**2 * ei / 100**2}})}
    out = VIVParametricScreeningWorkflow().router(cfg)['viv_parametric_screening']
    assert out['screening_pass'] is False
    assert out['disposition'] == 'unstable'
    assert out['lock_in'] is False
    assert out['a_d_ratio'] is out['fatigue_proxy'] is None
    payload = json.loads((tmp_path/'results.json').read_text())
    assert payload['beam']['natural_frequency_1_Hz'] is None
    assert payload['meta']['n_modes'] == 0
    with (tmp_path/'cases.csv').open() as stream:
        reader = csv.DictReader(stream)
        assert 'mode' in reader.fieldnames
        assert list(reader) == []


@pytest.mark.parametrize('reynolds', [0, -1, 100, 299.999, math.nan, math.inf, -math.inf, '', None])
def test_unqualified_strouhal_rejected(reynolds):
    with pytest.raises(ValueError, match='reynolds'):
        strouhal_number(reynolds)


def test_low_re_benchmark_is_not_a_general_correlation():
    # README benchmark: St=.1655, reference .164 at Re=100. f=St*U/D.
    assert .1655 * 1 / .5 == pytest.approx(.331)
    assert abs(.1655 / .164 - 1) < .01
    with pytest.raises(ValueError, match='reynolds'):
        strouhal_number(100)
    assert strouhal_number(300) == .2


@pytest.mark.parametrize('mode', [0, -1, math.nan, math.inf, '', None, True, 1.5])
def test_frequency_rejects_invalid_mode(mode):
    with pytest.raises(ValueError, match='mode'):
        BeamProperties().natural_frequency(mode)


@pytest.mark.parametrize('natural_freq', [0, -1, math.nan, math.inf, -math.inf, '', None])
def test_reduced_velocity_rejects_invalid_frequency(natural_freq):
    with pytest.raises(ValueError, match='natural_freq'):
        VIVScreeningInput().check_reduced_velocity(natural_freq)


@pytest.mark.parametrize('name', ['reduced_velocity', 'outer_diameter', 'stability_parameter'])
@pytest.mark.parametrize('value', [-1, math.nan, math.inf, -math.inf, '', None])
def test_response_rejects_invalid_inputs(name, value):
    args = dict(reduced_velocity=6., outer_diameter=.5, stability_parameter=.1)
    args[name] = value
    with pytest.raises(ValueError, match=name):
        estimate_response_amplitude(**args)


def test_response_zero_and_band_edges():
    assert estimate_response_amplitude(0, .5, 0) == 0
    assert estimate_response_amplitude(4, .5, 0) == 0
    assert estimate_response_amplitude(8, .5, 0) == 0
    assert estimate_response_amplitude(6, .5, 0) == 1
    with pytest.raises(ValueError, match='outer_diameter'):
        estimate_response_amplitude(6, 0, 0)


@pytest.mark.parametrize('field', ['length', 'outer_diameter', 'inner_diameter', 'youngs_modulus', 'mass_per_length', 'effective_tension'])
@pytest.mark.parametrize('value', [math.nan, math.inf, -math.inf, '', None])
def test_beam_rejects_nonfinite_or_empty_fields(field, value):
    with pytest.raises(ValueError, match=field):
        BeamProperties(**{field: value}).natural_frequency()


@pytest.mark.parametrize('inner', [.273, .3])
def test_beam_rejects_nonpositive_inertia(inner):
    with pytest.raises(ValueError, match='inner_diameter'):
        BeamProperties(inner_diameter=inner).natural_frequency()


@pytest.mark.parametrize('field', ['outer_diameter', 'current_speed', 'kinematic_viscosity', 'mass_ratio', 'damping_ratio'])
@pytest.mark.parametrize('value', [math.nan, math.inf, -math.inf, '', None])
def test_screen_input_rejects_nonfinite_or_empty(field, value):
    with pytest.raises(ValueError, match=field):
        VIVScreeningInput(**{field: value})


@pytest.mark.parametrize('field', ['length', 'outer_diameter', 'youngs_modulus', 'mass_per_length'])
@pytest.mark.parametrize('value', [0, -1])
def test_beam_rejects_nonpositive_properties(field, value):
    with pytest.raises(ValueError, match=field):
        BeamProperties(**{field: value})


def test_solid_beam_and_pinned_tension_closed_form():
    beam = BeamProperties(inner_diameter=0, effective_tension=1000)
    ei = 207e9 * math.pi * .273**4 / 64
    k = 2 * math.pi / 100
    expected = math.sqrt((ei*k**4 + 1000*k**2)/120) / (2*math.pi)
    assert beam.natural_frequency(2) == pytest.approx(expected)
    with pytest.raises(ValueError, match='inner_diameter'):
        BeamProperties(inner_diameter=-.1)


@pytest.mark.parametrize('mode', [6, 20, 300])
@pytest.mark.parametrize('boundary', [BoundaryCondition.FIXED_FREE, BoundaryCondition.FIXED_FIXED, BoundaryCondition.FIXED_PINNED])
def test_higher_mode_satisfies_characteristic_equation(boundary, mode):
    beam = BeamProperties(boundary=boundary)
    ei = 207e9 * math.pi * (.273**4-.203**4)/64
    f = beam.natural_frequency(mode)
    beta = math.sqrt(f*2*math.pi*100**2/math.sqrt(ei/120))
    if boundary == BoundaryCondition.FIXED_PINNED:
        residual = math.sin(beta)-math.cos(beta)*math.tanh(beta)
        assert mode*math.pi < beta < (mode+.5)*math.pi
    else:
        decay = math.exp(-beta)
        residual = math.cos(beta) + (1 if boundary == BoundaryCondition.FIXED_FREE else -1)*2*decay/(1+decay**2)
        offset = -1 if boundary == BoundaryCondition.FIXED_FREE else 0
        assert (mode+offset)*math.pi < beta < (mode+offset+1)*math.pi
    assert residual == pytest.approx(0, abs=1e-11)


@pytest.mark.parametrize('speed', [0, 100 * 1.19e-6 / .273])
def test_workflow_retains_unqualified_current_with_disposition(tmp_path, speed):
    cfg = {'basename': 'viv_parametric_screening', 'Analysis': {'result_folder': str(tmp_path)},
           'viv_parametric_screening': declared({'input': {'current_speed': speed}})}
    result = VIVParametricScreeningWorkflow().router(cfg)['viv_parametric_screening']
    assert result['screening_pass'] is True
    assert result['fatigue_proxy'] == (0. if speed == 0 else None)
    assert (tmp_path/'results.json').is_file()
    assert (tmp_path/'cases.csv').is_file()


def test_engine_route_matches_updated_snapshot():
    # Per-mode A/D and an explicit stability disposition change serialized bytes.
    # This snapshot checks serialization; the beam and response oracles above
    # independently check the governing physics instead of blessing a hash.
    from pathlib import Path
    from digitalmodel.workflow_api import run_workflow

    env = run_workflow('viv-parametric-screening', verify_reproducible=True)
    assert env.status == 'ok', env.warnings
    assert env.determinism['reproducible'] is True
    root = Path(__file__).resolve().parents[2]
    golden = json.loads((root/'tests/workflow_api/goldens/viv_parametric_screening.json').read_text())
    assert env.determinism['result_hash'] == golden['result_hash']
    actual = {item['basename']: item['sha256'] for item in env.result['outputs']}
    expected = {item['basename']: item['sha256'] for item in golden['result']['outputs']}
    assert actual == expected


def test_zero_current_screen_preserves_base_pass():
    vin = VIVScreeningInput(**{**DECLARED_INPUT, "current_speed": 0})
    result = viv_screening(vin, BeamProperties(**DECLARED_BEAM), n_modes=3)
    assert result.screening_pass is True
    assert result.critical_mode is None
    for row in result.details:
        assert row['vortex_shedding_freq_Hz'] == 0.
        assert row['reduced_velocity'] == 0.
        assert not row['cross_flow_lock_in'] and not row['in_line_lock_in']


def test_zero_current_bypasses_strouhal_lookup(monkeypatch):
    # Import the module explicitly because the package also exports this function.
    import importlib
    module = importlib.import_module('digitalmodel.orcaflex.viv_screening')
    def unavailable(*args):
        pytest.fail('zero current must not request Strouhal')
    monkeypatch.setattr(module, 'strouhal_number', unavailable)
    vin = VIVScreeningInput(**{**DECLARED_INPUT, "current_speed": 0}, lock_in_vr_range=(0, 8))
    assert vin.vortex_shedding_frequency == 0.
    assert viv_screening(vin, BeamProperties(**DECLARED_BEAM), n_modes=3).screening_pass is True


@pytest.mark.parametrize('speed', [.001, 100 * 1.19e-6 / .273])
def test_low_re_preserves_vr_lock_in_with_flagged_null(speed):
    # A synthetic long pinned span places the first mode at Vr=6.
    target_fn = speed / (6 * .273)
    beam = BeamProperties(length=100 * math.sqrt(BeamProperties().natural_frequency() / target_fn))
    vin = VIVScreeningInput(current_speed=speed)
    control = VIVScreeningInput(current_speed=speed, kinematic_viscosity=1e-9)
    result = viv_screening(vin, beam, n_modes=3)
    qualified = viv_screening(control, beam, n_modes=3)
    assert not result.screening_pass
    assert result.critical_mode == qualified.critical_mode == 1
    for row, reference in zip(result.details, qualified.details):
        for key in ('reduced_velocity', 'cross_flow_lock_in', 'in_line_lock_in', 'a_d_ratio'):
            assert row[key] == reference[key]
        assert row['vortex_shedding_freq_Hz'] is None
        assert row['strouhal_number'] is None
        assert row['strouhal_qualified'] is False
        assert '300' in row['strouhal_reason']
    assert vin.vortex_shedding_frequency is None


@pytest.mark.parametrize('speed', [0, .001])
def test_zero_or_low_re_workflow_serializes_disposition(tmp_path, speed):
    cfg = {'basename': 'viv_parametric_screening', 'Analysis': {'result_folder': str(tmp_path)},
           'viv_parametric_screening': declared({'input': {'current_speed': speed}, 'n_modes': 3})}
    summary = VIVParametricScreeningWorkflow().router(cfg)['viv_parametric_screening']
    payload = json.loads((tmp_path/'results.json').read_text())
    expected = 0. if speed == 0 else None
    assert summary['fatigue_proxy'] == expected
    assert payload['screening']['fatigue_proxy'] == expected
    assert payload['input']['vortex_shedding_freq_Hz'] == expected
    assert payload['input']['strouhal_number'] is None
    assert payload['input']['strouhal_qualified'] is False
    assert payload['input']['strouhal_reason']
    with (tmp_path/'cases.csv').open() as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == 3
    assert all(row['strouhal_qualified'] == 'False' for row in rows)
    assert all(row['vortex_shedding_freq_Hz'] == ('0.0' if speed == 0 else '') for row in rows)


@pytest.mark.parametrize('speed', [0, .001])
def test_instability_precedes_zero_or_low_re_screen(tmp_path, speed):
    beam = BeamProperties(effective_tension=-1e9)
    result = viv_screening(VIVScreeningInput(current_speed=speed), beam, n_modes=3)
    assert result.disposition == 'unstable'
    assert result.screening_pass is False
    assert result.details == []
    cfg = {'basename': 'viv_parametric_screening', 'Analysis': {'result_folder': str(tmp_path)},
           'viv_parametric_screening': declared({'input': {'current_speed': speed},
                                        'beam': {'effective_tension': -1e9}, 'n_modes': 3})}
    summary = VIVParametricScreeningWorkflow().router(cfg)['viv_parametric_screening']
    assert summary['disposition'] == 'unstable'
    assert summary['a_d_ratio'] is None
    assert summary['fatigue_proxy'] is None


@pytest.mark.parametrize('speed', [0., .001])
def test_workflow_input_properties_do_not_raise_for_unqualified_re(speed):
    vin = VIVScreeningInput(current_speed=speed)
    assert vin.reynolds_number < 300
    assert vin.st is None
    assert vin.vortex_shedding_frequency == (0. if speed == 0 else None)
    assert math.isfinite(vin.stability_parameter)
