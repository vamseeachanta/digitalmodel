"""Pinned worked case and input contract for the free-span natural frequency (#5050).

``SpanNaturalFrequency(PipeSpanInput).compute()`` is a candidate for a port to
the aceengineer.com MCP server. These tests fix the call signature, the worked
case quoted in the issue, and the rejection of out-of-range input with a
ValueError that names the input.

Comparator classes (``.claude/rules`` reproducibility rule):

* ``closed-form``: the Euler-Bernoulli pinned-pinned beam,
  f1 = (pi / (2 L^2)) * sqrt(EI / m_e), evaluated in this file from the pipe
  section and densities, without calling the module. With e/D = 1.544 >= 0.8
  the module's added-mass coefficient is 1.0 and the sag, axial-force and
  boundary-condition corrections are all unity, so the module must reduce to
  this beam. The module tabulates C1 = 9.87 for pi^2 (9.8696), a relative
  difference of 3.3e-5; the tolerance of 1e-4 was fixed before the run on that
  basis.
* ``archived-run``: the issue's printed values (computed at main cec5c1d9),
  checked to the precision printed in the issue. This is a regression guard,
  not evidence of correctness.
"""
from __future__ import annotations

import dataclasses
import inspect
import math

import pytest

from digitalmodel.subsea.pipeline.free_span.models import (
    BoundaryConditionF105,
    NaturalFrequencyResult,
    PipeSpanInput,
)
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import (
    SpanNaturalFrequency,
)

# Worked case of issue #5050; other inputs at their defaults
# (E 207 GPa, steel 7850 kg/m3, seawater 1025 kg/m3, zero axial force).
OD_M = 0.3239
WT_M = 0.0159
SPAN_M = 30.0
CONTENT_KGM3 = 800.0
GAP_M = 0.5


def _worked_input(**overrides) -> PipeSpanInput:
    values = dict(
        od_m=OD_M,
        wt_m=WT_M,
        span_length_m=SPAN_M,
        content_density_kgm3=CONTENT_KGM3,
        seabed_gap_m=GAP_M,
        bc=BoundaryConditionF105.PINNED_PINNED,
    )
    values.update(overrides)
    return PipeSpanInput(**values)


def _closed_form() -> tuple[float, float, float]:
    """EI [N m2], m_e [kg/m] and f1 [Hz] of a pinned-pinned Euler-Bernoulli beam."""
    e_modulus_pa = 207e9
    rho_steel, rho_water = 7850.0, 1025.0
    d_in = OD_M - 2.0 * WT_M
    ei = e_modulus_pa * math.pi / 64.0 * (OD_M**4 - d_in**4)
    m_steel = rho_steel * math.pi / 4.0 * (OD_M**2 - d_in**2)
    m_content = CONTENT_KGM3 * math.pi / 4.0 * d_in**2
    m_added = 1.0 * rho_water * math.pi / 4.0 * OD_M**2  # Ca = 1.0 for e/D >= 0.8
    m_e = m_steel + m_content + m_added
    f1 = math.pi / (2.0 * SPAN_M**2) * math.sqrt(ei / m_e)
    return ei, m_e, f1


class TestWorkedCase:
    def test_gap_ratio_is_outside_seabed_proximity(self):
        assert GAP_M / OD_M >= 0.8

    def test_matches_closed_form_pinned_pinned_beam(self):
        ei, m_e, f1 = _closed_form()
        result = SpanNaturalFrequency(_worked_input()).compute()
        assert result.EI_Nm2 == pytest.approx(ei, rel=1e-12)
        assert result.m_effective_kgm == pytest.approx(m_e, rel=1e-12)
        assert result.fn_IL_hz == pytest.approx(f1, rel=1e-4)
        assert result.fn_CF_hz == pytest.approx(f1, rel=1e-4)

    def test_matches_issue_printed_values(self):
        result = SpanNaturalFrequency(_worked_input()).compute()
        assert isinstance(result, NaturalFrequencyResult)
        assert result.fn_IL_hz == pytest.approx(0.66757, abs=5e-6)
        assert result.fn_CF_hz == pytest.approx(0.66757, abs=5e-6)
        assert result.m_effective_kgm == pytest.approx(258.839, abs=5e-4)
        assert result.EI_Nm2 == pytest.approx(3.78648e7, abs=5e1)

    def test_il_equals_cf_without_sag(self):
        result = SpanNaturalFrequency(_worked_input()).compute()
        assert result.fn_IL_hz == result.fn_CF_hz


class TestSignature:
    """Names and defaults the MCP port relies on."""

    def test_input_field_names_and_defaults(self):
        fields = {f.name: f for f in dataclasses.fields(PipeSpanInput)}
        for name in ("od_m", "wt_m", "span_length_m"):
            assert fields[name].default is dataclasses.MISSING
        defaults = {
            "e_modulus_pa": 207e9,
            "steel_density_kgm3": 7850.0,
            "content_density_kgm3": 900.0,
            "water_density_kgm3": 1025.0,
            "seabed_gap_m": 0.5,
            "bc": BoundaryConditionF105.PINNED_PINNED,
            "effective_axial_force_N": 0.0,
        }
        for name, value in defaults.items():
            assert fields[name].default == value, name

    def test_boundary_condition_values(self):
        assert {bc.value for bc in BoundaryConditionF105} == {
            "pinned-pinned",
            "fixed-pinned",
            "fixed-fixed",
        }

    def test_constructor_and_result_fields(self):
        assert list(inspect.signature(SpanNaturalFrequency).parameters) == ["inp"]
        assert [f.name for f in dataclasses.fields(NaturalFrequencyResult)] == [
            "fn_IL_hz",
            "fn_CF_hz",
            "m_effective_kgm",
            "EI_Nm2",
        ]


class TestOutOfRangeInput:
    @pytest.mark.parametrize(
        "name",
        ["od_m", "wt_m", "span_length_m", "e_modulus_pa",
         "steel_density_kgm3", "water_density_kgm3"],
    )
    @pytest.mark.parametrize("value", [0.0, -1.0, math.nan, math.inf])
    def test_non_positive_or_non_finite_rejected(self, name, value):
        with pytest.raises(ValueError, match=name):
            SpanNaturalFrequency(_worked_input(**{name: value}))

    @pytest.mark.parametrize("name", ["content_density_kgm3", "seabed_gap_m"])
    @pytest.mark.parametrize("value", [-1.0, math.nan, math.inf])
    def test_negative_or_non_finite_rejected(self, name, value):
        with pytest.raises(ValueError, match=name):
            SpanNaturalFrequency(_worked_input(**{name: value}))

    @pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf])
    def test_non_finite_axial_force_rejected(self, value):
        with pytest.raises(ValueError, match="effective_axial_force_N"):
            SpanNaturalFrequency(_worked_input(effective_axial_force_N=value))

    def test_wall_thickness_at_half_diameter_rejected(self):
        with pytest.raises(ValueError, match="wt_m"):
            SpanNaturalFrequency(_worked_input(wt_m=OD_M / 2.0))

    def test_boundary_condition_string_rejected(self):
        with pytest.raises(ValueError, match="bc"):
            SpanNaturalFrequency(_worked_input(bc="pinned-pinned"))

    def test_axial_force_at_euler_limit_reported(self):
        calc = SpanNaturalFrequency(_worked_input())
        p_cr = calc.critical_compressive_load_N
        unstable = SpanNaturalFrequency(_worked_input(effective_axial_force_N=-p_cr))
        assert not unstable.is_axially_stable
        with pytest.raises(ValueError, match="effective_axial_force_N"):
            unstable.require_axial_stability()
