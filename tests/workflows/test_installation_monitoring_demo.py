"""A simulated replay must preserve the forecast information boundary."""
import numpy as np
import pytest

from digitalmodel.workflows.installation_monitoring_demo import (
    add_wave_preview, build_frames, resolve_channels, validate_metadata,
)


def traces():
    time = np.arange(1201) * .5
    return {'time': time, 'wave': np.sin(time), 'load': 10 + np.sin(time / 2)}


def channels():
    return [{'id': 'wave', 'label': 'Wave', 'units': 'm', 'assumed_limit': None},
            {'id': 'load', 'label': 'Load', 'units': 'kN', 'assumed_limit': 30}]


def test_future_changes_truth_and_error_but_never_prediction():
    before = traces()
    after = {k: v.copy() for k, v in before.items()}
    after['load'][721:] += 100
    a = build_frames(before, channels(), origins=(360,))[0]
    b = build_frames(after, channels(), origins=(360,))[0]
    assert a['channels'][1]['forecast'] == b['channels'][1]['forecast']
    assert a['channels'][1]['truth'] != b['channels'][1]['truth']
    assert a['channels'][1]['metrics'] != b['channels'][1]['metrics']
    assert max(a['channels'][1]['history']['times']) == 360
    assert min(a['channels'][1]['forecast']['times']) > 360
    assert max(a['channels'][1]['forecast']['times']) == 480


def test_missing_or_invalid_demo_evidence_rejected():
    with pytest.raises(ValueError):
        build_frames(traces(), channels(), origins=(500,))
    invalid = channels()
    invalid[1]['id'] = 'missing'
    with pytest.raises(ValueError):
        build_frames(traces(), invalid)


def test_no_learned_confidence_or_live_validation_claim():
    frame = build_frames(traces(), channels(), origins=(360,))[0]
    assert frame['forecast_horizon_s'] == 120
    assert frame['operational_validation'] == 'NOT ESTABLISHED'
    assert 'confidence' not in frame['channels'][0]
    assert set(frame['channels'][0]['metrics']) == {'autoregression', 'persistence', 'history_mean'}


def test_plot_limit_is_derived_from_same_criterion_as_envelope():
    criteria = {'force_conversion': {'kN_per_Te': 10}, 'checks': [
        {'id': 'rope', 'kind': 'maximum_tension', 'channels': ['load'],
         'limit': 3, 'value_units': 'Te'}]}
    config = [{'id': 'load', 'units': 'kN', 'criterion_id': 'rope'}]
    assert resolve_channels(criteria, config)[0]['assumed_limit'] == 30
    config[0]['assumed_limit'] = 25
    with pytest.raises(ValueError, match='limit'):
        resolve_channels(criteria, config)
    config[0].pop('assumed_limit')
    config[0]['id'] = 'wrong_end'
    with pytest.raises(ValueError, match='mapping'):
        resolve_channels(criteria, config)


def test_metadata_digest_and_fixed_channel_identity_are_verified():
    import hashlib
    import json
    metadata = {'channels': {'load': {'object': 'rope', 'variable': 'Effective tension',
                                    'position': 'End B', 'units': 'kN'}}}
    raw = json.dumps(metadata).encode()
    case = {'metadata_sha256': hashlib.sha256(raw).hexdigest(),
            'channels': metadata['channels']}
    validate_metadata(case, raw, metadata)
    with pytest.raises(ValueError, match='digest'):
        validate_metadata(case, raw + b' ', metadata)
    changed = json.loads(raw)
    changed['channels']['load']['position'] = 'End A'
    changed_raw = json.dumps(changed).encode()
    case['metadata_sha256'] = hashlib.sha256(changed_raw).hexdigest()
    with pytest.raises(ValueError, match='identity'):
        validate_metadata(case, changed_raw, changed)


def test_random_wave_preview_is_labelled_input_and_future_loads_do_not_fit():
    from copy import deepcopy
    a = traces()
    a['wave_elevation'] = a.pop('wave')
    spec = channels()
    spec[0]['id'] = 'wave_elevation'
    frames = build_frames(a, spec, origins=(360,))
    first = add_wave_preview(deepcopy(frames), a)
    changed = {k: v.copy() for k, v in a.items()}
    changed['load'][721:] += 100
    second = add_wave_preview(deepcopy(frames), changed)
    assert first[0]['channels'][1]['wave_preview'] == second[0]['channels'][1]['wave_preview']
    wave = first[0]['channels'][0]
    assert wave['wave_preview']['values'] == a['wave_elevation'][721:961].tolist()
    assert wave['wave_preview_metrics'] is None
    assert wave['preview_fit_status'] == 'supplied_simulated_wave_input'
    assert first[0]['channels'][1]['wave_preview_metrics'] != second[0]['channels'][1]['wave_preview_metrics']


def _profile_evidence(tmp_path):
    import hashlib
    import json
    arrays = traces()
    arrays['wave_elevation'] = arrays.pop('wave')
    arrays['profile_005'] = arrays.pop('load')
    directory = tmp_path / 'installation_traces'
    directory.mkdir()
    np.savez(directory / 'traces.npz', **arrays)
    metadata = {'trace_sha256': hashlib.sha256((directory / 'traces.npz').read_bytes()).hexdigest(),
                'channels': {'wave_elevation': {'object': 'Environment', 'variable': 'Elevation',
                                              'units': 'm'},
                             'profile_005': {'object': 'TopRigging', 'variable': 'Effective tension',
                                             'position': 'End B', 'units': 'kN'}}}
    raw = json.dumps(metadata).encode()
    (directory / 'metadata.json').write_bytes(raw)
    case = {'index': 0, 'hs_m': 1., 'tp_s': 8., 'status': 'VERIFIED', 'run_dir': str(tmp_path),
            'trace_sha256': metadata['trace_sha256'], 'metadata_sha256': hashlib.sha256(raw).hexdigest(),
            'channels': metadata['channels']}
    specs = [{'id': 'wave_elevation', 'label': 'Wave', 'units': 'm', 'assumed_limit': None},
             {'id': 'profile_005', 'label': 'Top rigging End B', 'units': 'kN', 'assumed_limit': 30}]
    return {'cases': [case]}, specs


def test_profile_scenario_causal_only_omits_preview(tmp_path, monkeypatch):
    from digitalmodel.workflows import installation_monitoring_demo as module
    summary, specs = _profile_evidence(tmp_path)
    def forbidden(*args):
        pytest.fail('Causal-only scenario must not construct supplied-future-wave predictions')
    monkeypatch.setattr(module, 'add_wave_preview', forbidden)
    result = module._scenario(summary, {'hs_m': 1., 'tp_s': 8.}, specs, include_wave_preview=False)
    assert len(result['frames']) == 5
    for frame in result['frames']:
        for channel in frame['channels']:
            assert 'wave_preview' not in channel
            assert set(channel['metrics']) == {'autoregression', 'persistence', 'history_mean'}
            assert channel['history']['times'][-1] == frame['now_s']
            assert channel['forecast']['times'][-1] == frame['now_s'] + 120


def test_payload_title_and_preview_defaults(monkeypatch):
    from digitalmodel.workflows import installation_monitoring_demo as module
    from digitalmodel.workflows import installation_assumed_envelope as envelopes
    monkeypatch.setattr(envelopes, 'build_envelope', lambda *args: {'cells': [], 'boundaries': []})
    monkeypatch.setattr(module, 'resolve_channels', lambda *args: [])
    calls = []
    def scenario(*args, include_wave_preview):
        calls.append(include_wave_preview)
        return {}
    monkeypatch.setattr(module, '_scenario', scenario)
    config = {'channels': [], 'default_mode': 'history_only', 'scenarios': [{}],
              'limitations': [], 'snapshot': {}}
    old = module.prepare_payload({}, {'checks': []}, config)
    assert old['title'].startswith('Jumper installation')
    # Both report editions reject preview payloads, so an unset flag must not build one.
    assert calls == [False]
    config.update(title='Mudmat installation', include_wave_preview=False)
    new = module.prepare_payload({}, {'checks': []}, config)
    assert new['title'] == 'Mudmat installation'
    assert new['demo']['default_mode'] == 'history_only'
    assert calls == [False, False]
    config['include_wave_preview'] = True
    module.prepare_payload({}, {'checks': []}, config)
    assert calls == [False, False, True]
    config.pop('include_wave_preview')
    config['default_mode'] = 'wave_preview'
    with pytest.raises(ValueError, match='preview'):
        module.prepare_payload({}, {'checks': []}, config)
    config.update(default_mode='history_only', include_wave_preview='false')
    with pytest.raises(ValueError, match='boolean'):
        module.prepare_payload({}, {'checks': []}, config)


def test_scenario_default_omits_wave_preview(tmp_path, monkeypatch):
    from digitalmodel.workflows import installation_monitoring_demo as module
    summary, specs = _profile_evidence(tmp_path)
    monkeypatch.setattr(module, 'add_wave_preview',
                        lambda *args: pytest.fail('Default scenario must not build a wave preview'))
    result = module._scenario(summary, {'hs_m': 1., 'tp_s': 8.}, specs)
    assert all('wave_preview' not in c for f in result['frames'] for c in f['channels'])


def test_profile_scenario_preserves_metadata_identity_gate(tmp_path):
    from digitalmodel.workflows import installation_monitoring_demo as module
    summary, specs = _profile_evidence(tmp_path)
    summary['cases'][0]['channels']['profile_005']['position'] = 'End A'
    with pytest.raises(ValueError, match='identity'):
        module._scenario(summary, {'hs_m': 1., 'tp_s': 8.}, specs, include_wave_preview=False)


def test_exceedance_probability_only_on_limit_channels_and_causal():
    config = {'quantile': 0.95, 'alert_probability': 0.2}
    before = traces()
    after = {k: v.copy() for k, v in before.items()}
    after['load'][721:] += 100
    a = build_frames(before, channels(), origins=(360,), exceedance=config)[0]
    b = build_frames(after, channels(), origins=(360,), exceedance=config)[0]
    assert 'exceedance' not in a['channels'][0]
    ea, eb = a['channels'][1]['exceedance'], b['channels'][1]['exceedance']
    assert ea['limit'] == 30 and ea['status'] == 'calibrated'
    for key in ('window_probability', 'alert', 'upper_band', 'calibration_windows'):
        assert ea[key] == eb[key]
    assert ea['observed_exceedance'] is False and eb['observed_exceedance'] is True
    assert ea['scoring'] == 'withheld truth used only for post-hoc scoring'


def test_exceedance_omitted_without_configuration():
    frame = build_frames(traces(), channels(), origins=(360,))[0]
    assert all('exceedance' not in channel for channel in frame['channels'])


def test_two_minute_load_replay_at_assumed_limit():
    arrays = {'time': np.arange(481, dtype=np.int32), 'load': np.full(481, 0.1 + 0.2)}
    spec = [{'id': 'load', 'assumed_limit': 0.3, 'units': 'kN'}]
    frame, = build_frames(arrays, spec, origins=(360,), exceedance={})
    channel, = frame['channels']
    assert channel['forecast']['times'][-1] == 480
    assert channel['exceedance']['outcome'] == 'correct_negative'
