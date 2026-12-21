"""Crane significant motion is a single amplitude, 2*sqrt(m0) (#4275 item 43)."""

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.crane_tip_motion import (
    crane_tip_significant_motion,
)


def test_docstring_does_not_call_two_sigma_a_double_amplitude():
    doc = " ".join(crane_tip_significant_motion.__doc__.split())
    assert "returns 2*sqrt(m0) as the significant single-amplitude motion" in doc
    assert "2*sqrt(m0) as the significant double-amplitude" not in doc
    assert "double amplitude is 4*sqrt(m0)" in doc


def test_returned_value_remains_single_amplitude():
    omega = np.linspace(0.2, 3.0, 4000)
    rao = np.ones_like(omega)
    hs = 2.0
    value = crane_tip_significant_motion(rao, hs, 8.0, omega, spectrum_type="pm")
    # Unit RAO over a band holding nearly all the PM energy: 2*sqrt(m0) ~ Hs/2.
    assert value == pytest.approx(hs / 2.0, rel=0.02)
