"""The lazy-wave catenary configuration refuses NaN and infinite input (#6248)."""

import math
from dataclasses import asdict

import numpy as np
import pytest

from digitalmodel.marine_ops.marine_analysis.catenary.lazy_wave import (
    LazyWaveConfiguration,
    LazyWaveConfigurationError,
    derive_hangoff_bend_radius,
)

BAD = [math.nan, math.inf, -math.inf]

LAZY_WAVE = dict(
    hangoff_angle=15.0,
    hangoff_below_msl=50.0,
    hog_bend_above_seabed=300.0,
    sag_bend_elevation=150.0,
    weight_without_buoyancy=1000.0,
    weight_with_buoyancy=-500.0,
    vertical_distance=500.0,
)


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("field", sorted(LAZY_WAVE) + ["hangoff_bend_radius"])
def test_lazy_wave_configuration_refuses_non_finite(field, bad):
    with pytest.raises(LazyWaveConfigurationError):
        LazyWaveConfiguration(**{**LAZY_WAVE, field: bad})


def test_derive_hangoff_bend_radius_refuses_nan_span():
    with pytest.raises(LazyWaveConfigurationError):
        derive_hangoff_bend_radius(vertical_span=math.nan, hangoff_angle=15.0)


def test_lazy_wave_accepts_numpy_integers():
    config = LazyWaveConfiguration(**{k: np.int32(v) for k, v in LAZY_WAVE.items()})
    reference = LazyWaveConfiguration(**LAZY_WAVE)
    assert asdict(config) == pytest.approx(asdict(reference))
