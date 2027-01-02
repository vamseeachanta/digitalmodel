"""Limit checks on the existing isolated-patch wrapper, not damage acceptance."""
import importlib.util
from pathlib import Path

import numpy as np
import pytest

path = Path(__file__).parents[2] / 'scripts/studies/ship_plate_local_loss_diagnostic.py'
spec = importlib.util.spec_from_file_location('local_diagnostic', path)
study = importlib.util.module_from_spec(spec)
spec.loader.exec_module(study)


def test_full_patch_matches_uniform_at_every_saved_loss():
    row = study.compute(1200., 600., 100.)
    for point in row['curve']:
        assert point['isolated_patch_utilization'] == pytest.approx(point['whole_field_uniform_comparison_utilization'])
        assert point['isolated_patch_critical_MPa'] == pytest.approx(point['whole_field_uniform_comparison_critical_MPa'])


def test_isolated_patch_matches_its_critical_stress():
    row = study.compute(600., 300., 50.)
    zero = row['curve'][0]
    assert zero['metal_loss_mm'] == 0
    assert zero['isolated_patch_utilization'] < zero['parent_nominal_utilization']
    for point in row['curve']:
        assert point['isolated_patch_utilization'] == pytest.approx(
            50 * 1.15 / point['isolated_patch_critical_MPa']
        )
    assert row['acceptance_status'] == 'inapplicable_unvalidated_local_patch'
    assert row['minimum_remaining_thickness_mm'] is None
    assert not {'passes', 'level', 'max_acceptable_loss_mm', 'model_note'} & set(zero)


def test_elastic_zero_loss_narrow_patch(monkeypatch):
    # At 2 mm both fields are elastic. Halving both spans quadruples critical stress.
    monkeypatch.setattr(study, 'PARENT', study.PlateGeometry(1200., 600., 2.))
    monkeypatch.setattr(study, 'LOSSES', (0.,))
    point = study.compute(600., 300., 50.)['curve'][0]
    assert point['isolated_patch_utilization'] == pytest.approx(
        point['parent_nominal_utilization'] / 4
    )


def test_diagnostic_numeric_inputs():
    args = [np.int32(600), np.int32(300), np.int32(50)]
    assert study.compute(*args) == study.compute(600., 300., 50.)
    for i in range(len(args)):
        for bad in (True, np.bool_(False), np.ma.masked, np.nan, np.inf, None,
                    np.timedelta64(1), np.datetime64('2026'), 1j, 'bad',
                    np.array([np.nan, np.nan])):
            with pytest.raises(ValueError):
                study.compute(*args[:i], bad, *args[i + 1:])


@pytest.mark.parametrize('length,breadth,stress', [(0,300,50), (1300,300,50),
    (600,700,50), (600,float('nan'),50), (600,300,-1), (True,300,50)])
def test_invalid_diagnostic_geometry_and_load_rejected(length,breadth,stress):
    with pytest.raises(ValueError):
        study.compute(length,breadth,stress)
