"""Audit regressions; analytical values are derived in envelope-basis.md."""
from dataclasses import replace
import importlib
import json

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.output_schemas import RAOSet
from digitalmodel.marine_ops.operation_envelope import (
    MotionLimit, OPERATIONS, operation_envelope,
)
from tests.marine_ops.test_operation_envelope import _rao_set


def full_rao():
    rao = _rao_set()
    for name in ('surge', 'sway', 'heave', 'roll', 'pitch', 'yaw'):
        component = getattr(rao, name)
        component.frequencies.values = np.array([0.001, 0.1, 0.5, 1., 5., 15.])
    return rao


@pytest.mark.parametrize('dof,unit', [('Heave', 'm'), ('heave', 'cm'), ('heave', 'rad'), ('roll', 'm')])
def test_invalid_criterion(dof, unit):
    with pytest.raises(ValueError):
        op = replace(OPERATIONS['transit'], limits=(MotionLimit(dof, 3., unit),))
        operation_envelope(full_rao(), op, tp_range_s=[12.])


@pytest.mark.parametrize('kwargs', [
    {'headings': []}, {'headings': [np.nan]}, {'gamma': 0.}, {'gamma': .9},
    {'gamma': np.nan}, {'hs_ref': 0.}, {'hs_ref': -1.}, {'hs_ref': np.inf},
    {'tp_range_s': []}, {'tp_range_s': [0.]}, {'tp_range_s': [-4.]},
    {'tp_range_s': [np.nan]}, {'hs_cap_m': 0.}, {'hs_cap_m': np.inf},
])
def test_invalid_calculation_inputs(kwargs):
    with pytest.raises(ValueError):
        operation_envelope(full_rao(), 'transit', **kwargs)


@pytest.mark.parametrize('alpha', [0., -.9, 1.1, np.nan, np.inf])
def test_invalid_alpha(alpha):
    with pytest.raises(ValueError):
        operation_envelope(full_rao(), replace(OPERATIONS['transit'], alpha=alpha))


@pytest.mark.parametrize('value', [0., -1., np.nan, np.inf])
def test_invalid_limit(value):
    with pytest.raises(ValueError):
        op = replace(OPERATIONS['transit'], limits=(MotionLimit('heave', value, 'm'),))
        operation_envelope(full_rao(), op)


def test_empty_criteria_and_missing_required_component():
    with pytest.raises(ValueError):
        operation_envelope(full_rao(), replace(OPERATIONS['transit'], limits=()))
    rao = full_rao()
    rao.heave = None
    with pytest.raises(ValueError):
        operation_envelope(rao, 'transit')


@pytest.mark.parametrize('field', ['magnitude', 'frequency', 'heading'])
def test_nonfinite_rao_is_not_silently_dropped(field):
    rao = full_rao()
    rao.heave.magnitude[:, 2] = 2.
    if field == 'magnitude':
        rao.heave.magnitude[0, 2] = np.nan
    elif field == 'frequency':
        rao.heave.frequencies.values[0] = np.nan
    else:
        rao.heave.headings.values = rao.heave.headings.values.copy()
        rao.heave.headings.values[2] = np.nan
    with pytest.raises(ValueError):
        operation_envelope(rao, 'transit', tp_range_s=[12.])


@pytest.mark.parametrize('shape', [(5, 6), (6,), (5, 5)])
def test_bad_or_ambiguous_shape(shape):
    rao = full_rao()
    rao.heave.magnitude = np.ones(shape)
    if shape == (5, 5):
        rao.heave.frequencies.values = rao.heave.frequencies.values[:5]
    with pytest.raises(ValueError):
        operation_envelope(rao, 'transit', tp_range_s=[12.])


def test_declared_units_survive_roundtrip_and_are_rejected():
    rao = full_rao()
    data = rao.to_dict()
    data['raos']['roll']['unit'] = 'rad/m'
    data['raos']['roll']['magnitude'] = (np.ones((6, 5)) * np.pi / 18).tolist()
    restored = RAOSet.from_dict(data)
    assert restored.roll.unit == 'rad/m'
    with pytest.raises(ValueError, match='unit'):
        operation_envelope(restored, 'transit', tp_range_s=[12.])
    rao.heave.frequencies.unit = 'Hz'
    with pytest.raises(ValueError, match='unit'):
        operation_envelope(rao, 'transit', tp_range_s=[12.])


def test_inadequate_band_is_rejected():
    rao = full_rao()
    rao.heave.frequencies.values = np.linspace(.2, 1.2, 6)
    result = operation_envelope(rao, 'transit', tp_range_s=[4.])
    point = result.points[0]
    assert point.status == 'insufficient_coverage'
    assert not point.evaluated and point.hs_limit_m is None
    assert point.extrapolated_energy_fraction > .01
    # Strict consumers still reject inadequate coverage; the grid itself survives.
    with pytest.raises(ValueError, match='coverage'):
        result.require_evaluated()


def test_full_band_retains_hand_value_and_records_energy():
    point = operation_envelope(full_rao(), 'transit', tp_range_s=[12.]).points[0]
    assert point.hs_limit_m == pytest.approx(5.4, rel=1e-3)
    assert point.evaluated
    assert point.status == 'evaluated'
    assert point.extrapolated_energy_fraction == 0.
    assert .99 <= point.captured_variance_fraction <= 1.


def test_circular_heading_and_incomplete_heading_domain():
    rao = full_rao()
    for name in ('surge', 'sway', 'heave', 'roll', 'pitch', 'yaw'):
        component = getattr(rao, name)
        component.headings.values = np.arange(0., 360., 45.)
        component.magnitude = np.full((6, 8), 1. if name == 'heave' else 0.)
        component.phase = np.zeros((6, 8))
    point = operation_envelope(rao, 'transit', headings=[350.], tp_range_s=[12.]).points[0]
    assert point.governing_heading_deg == 0.
    with pytest.raises(ValueError, match='heading'):
        operation_envelope(full_rao(), 'transit', headings=[270.], tp_range_s=[12.])


def test_zero_or_nonfinite_spectrum_is_rejected(monkeypatch):
    module = importlib.import_module('digitalmodel.marine_ops.operation_envelope')
    for bad in (0., np.nan):
        monkeypatch.setattr(module.WaveSpectra, 'jonswap',
                            lambda *a, **k: (np.linspace(.01, 15., 4097), np.full(4097, bad)))
        with pytest.raises(ValueError, match='spectrum'):
            operation_envelope(full_rao(), 'transit', tp_range_s=[12.])


def test_nonfinite_response_moment_rejected():
    module = importlib.import_module('digitalmodel.marine_ops.operation_envelope')
    with pytest.raises(ValueError, match='moment'):
        module._significant_response(np.array([np.nan, 1.]), np.array([1., 2.]), np.ones(2))


def test_short_period_low_pass_hand_integral():
    # Eq. B3: F(wp)=exp(-1.25). Eq. B2: H=5.4/sqrt(F(wp)/F(8wp)).
    rao = full_rao()
    wp = np.pi / 2
    frequencies = np.array([.001, .1, wp, wp + 1e-6, 5., 15.])
    for name in ('surge', 'sway', 'heave', 'roll', 'pitch', 'yaw'):
        component = getattr(rao, name)
        component.frequencies.values = frequencies.copy()
        component.magnitude[:] = 0.
    rao.heave.magnitude[:3, :] = 1.
    point = operation_envelope(rao, 'transit', gamma=1., tp_range_s=[4.]).points[0]
    assert point.hs_limit_m == pytest.approx(10.0873, rel=1e-2)
    assert point.captured_variance_fraction == pytest.approx(.99969487, abs=1e-5)


def test_forecast_sidecar_and_catalogue_units():
    limits = [limit for operation in OPERATIONS.values() for limit in operation.limits]
    assert len(limits) == 12
    assert all(limit.unit == ('m' if limit.dof in ('surge', 'sway', 'heave') else 'deg')
               for limit in limits)
    result = operation_envelope(full_rao(), 'transit', tp_range_s=[12.])
    data = result.to_dict()
    assert data['criterion_type'] == 'forecast_limit'
    assert data['alpha_source']['status'] == 'unverified_screening'
    assert data['alpha_source']['table_reference'] is None
    assert data['citation_sidecar']['limits_status'] == 'unverified_screening'
    assert data['citation_sidecar']['equations'] == ['B1', 'B2', 'B3', 'B4', 'B5']
    assert data['points'][0]['hs_forecast_limit_m'] == pytest.approx(5.4)


def test_consumers_reject_unevaluated_point(monkeypatch, tmp_path):
    module = importlib.import_module('digitalmodel.marine_ops.operation_envelope')
    from digitalmodel.installation.installation_pamphlet import calculations
    result = module.EnvelopeResult('synthetic', 'transit', .9,
                                  [module.EnvelopePoint(12., 20., 'none', float('nan'))])
    with pytest.raises(ValueError, match='evaluated'):
        result.to_dict()
    with pytest.raises(ValueError, match='evaluated'):
        result.hs_limit_at(12.)
    with pytest.raises(ValueError, match='evaluated'):
        module.plot_envelopes({'transit': result}, tmp_path / 'invalid.png')
    monkeypatch.setattr(calculations, '_build_rao_set', lambda *a: (full_rao(), False))
    monkeypatch.setattr(module, 'operation_envelope', lambda *a, **k: result)
    with pytest.raises(ValueError, match='evaluated'):
        calculations.compute_envelopes('synthetic', ['transit'], [12.])


def _non_real_inputs():
    """Every scalar and grid input of operation_envelope(), issue #2768 item S15."""
    import datetime
    masked = np.ma.masked_array([12., 14.], mask=[False, True])
    scalars = [True, np.bool_(True), None, '1', 1 + 0j, datetime.timedelta(1),
               datetime.datetime(2026, 1, 1), np.datetime64('2026-01-01')]
    grids = [[True], [np.bool_(True)], [None], ['12'], [12 + 0j], masked,
             np.array([12], dtype='timedelta64[s]'), [datetime.timedelta(1)]]
    cases = [(name, {key: bad}) for name, key in (('Hs_ref', 'hs_ref'), ('gamma', 'gamma'),
                                                 ('Hs cap', 'hs_cap_m')) for bad in scalars]
    cases += [(name, {key: bad}) for name, key in (('Tp', 'tp_range_s'), ('headings', 'headings'))
              for bad in grids]
    cases += [('alpha', {'alpha': bad}) for bad in scalars]
    cases += [('motion limit', {'limit': bad}) for bad in scalars]
    cases += [(field, {field: bad}) for field in ('RAO magnitude', 'frequencies')
              for bad in ('text', 'bool', 'complex', 'masked')]
    return cases


@pytest.mark.parametrize('name, case', _non_real_inputs())
def test_non_real_inputs_are_refused_by_name(name, case):
    rao, operation, kwargs = full_rao(), OPERATIONS['transit'], dict(case)
    if 'alpha' in kwargs:
        operation = replace(operation, alpha=kwargs.pop('alpha'))
    if 'limit' in kwargs:
        operation = replace(operation, limits=(MotionLimit('heave', kwargs.pop('limit'), 'm'),))
    for field, attribute in (('RAO magnitude', 'magnitude'), ('frequencies', 'values')):
        kind = kwargs.pop(field, None)
        if kind is not None:
            owner = rao.heave if attribute == 'magnitude' else rao.heave.frequencies
            good = np.asarray(getattr(owner, attribute), dtype=float)
            setattr(owner, attribute, {'text': good.astype(str), 'bool': good > 0,
                                       'complex': good + 0j,
                                       'masked': np.ma.masked_array(good, mask=good == good.flat[0])}[kind])
    with pytest.raises((TypeError, ValueError), match=name):
        operation_envelope(rao, operation, tp_range_s=kwargs.pop('tp_range_s', [12.]), **kwargs)


def test_numpy_integer_inputs_keep_the_hand_value():
    """Unit heave gain: transit 0.9 x 3.0 / (1/2) = 5.4 m for any integer dtype."""
    op = replace(OPERATIONS['transit'], limits=(MotionLimit('heave', np.int32(3), 'm'),))
    result = operation_envelope(full_rao(), op, tp_range_s=np.array([12], dtype=np.int32),
                                headings=np.array([0, 90], dtype=np.int64),
                                hs_ref=np.int64(2), gamma=np.int32(3), hs_cap_m=np.int32(20))
    assert result.points[0].hs_limit_m == pytest.approx(5.4, rel=1e-3)


@pytest.mark.parametrize('kind', ['decimal', 'fraction', '0d', 'int32'])
def test_exact_numeric_scalars_keep_the_hand_value_and_serialise(kind):
    """Review N4/N5: every scalar slot keeps the validated float.

    Unit heave gain, Tp 12 s: alpha 0.5 and heave limit 2 give
    0.5 x 2 / (1/2) = 2.0 m; Hs_ref, gamma and the cap do not move it.
    """
    from decimal import Decimal
    from fractions import Fraction

    make = {'decimal': Decimal, 'fraction': Fraction,
            '0d': lambda v: np.array(float(v)), 'int32': None}[kind]
    if make is None:
        alpha, limit, hs_ref, gamma, cap = np.float32(.5), np.int32(2), np.int32(1), np.int32(3), np.int32(20)
    else:
        alpha, limit, hs_ref, gamma, cap = (make(v) for v in ('0.5', '2', '1', '3.3', '20'))
    op = replace(OPERATIONS['transit'], alpha=alpha, limits=(MotionLimit('heave', limit, 'm'),))
    result = operation_envelope(full_rao(), op, tp_range_s=[12.], hs_ref=hs_ref,
                                gamma=gamma, hs_cap_m=cap)
    assert result.points[0].hs_limit_m == pytest.approx(2.0, rel=1e-3)
    data = json.loads(json.dumps(result.to_dict(), allow_nan=False))
    assert data['alpha'] == 0.5
    assert data['citation_sidecar']['motion_limits'][0]['max_significant'] == 2.0


def test_empty_result_is_refused_by_every_reader(tmp_path):
    """Item S02: a directly built result with no points is not a valid envelope."""
    module = importlib.import_module('digitalmodel.marine_ops.operation_envelope')
    empty = module.EnvelopeResult('synthetic', 'transit', .9)
    for read in (empty.to_dict, empty.require_evaluated, lambda: empty.hs_limit_at(12.),
                 lambda: module.plot_envelopes({'transit': empty}, tmp_path / 'empty.png')):
        with pytest.raises(ValueError, match='unevaluated'):
            read()


def test_one_shot_limits_are_checked_and_applied_once():
    """B2 gives 2 × 0.9 × 3 = 5.4 m, even for a single pass over the criteria."""
    op = OPERATIONS['transit']
    result = operation_envelope(full_rao(), replace(op, limits=iter(op.limits)), tp_range_s=[12.])
    assert result.hs_limit_at(12.) == pytest.approx(5.4)
    for limits in [iter(()), iter([MotionLimit('heave', -1., 'm')])]:
        with pytest.raises(ValueError, match='limit'):
            operation_envelope(full_rao(), replace(op, limits=limits), tp_range_s=[12.])


def test_large_heading_keeps_the_nearest_column():
    """B5 gives 7 × 10^18 mod 360 = 160°, 20° from 180° within the 22.5° tolerance."""
    rao = full_rao()
    rao.heave.magnitude[:, -1] = 2.
    point = operation_envelope(rao, 'transit', headings=[7e18], tp_range_s=[12.]).points[0]
    assert point.governing_heading_deg == 180.
    assert point.hs_limit_m == pytest.approx(2.7)


@pytest.mark.parametrize('bad', [np.nan, True])
def test_heading_column_refuses_invalid_target_and_grid(bad):
    from digitalmodel.marine_ops.envelope_numerics import heading_column

    with pytest.raises((TypeError, ValueError), match='heading'):
        heading_column([0., 45.], bad)
    with pytest.raises((TypeError, ValueError), match='heading'):
        heading_column([0., bad], 0.)


def test_heading_column_includes_half_step():
    from digitalmodel.marine_ops.envelope_numerics import heading_column

    assert heading_column([0., 45.], 67.5) == 1
    with pytest.raises(ValueError, match='heading'):
        heading_column([0., 45.], 67.500001)
