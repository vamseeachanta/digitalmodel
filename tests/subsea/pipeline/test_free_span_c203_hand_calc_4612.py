"""Free-span fatigue damage against DNV-RP-C203 hand calculations (#5554, workspace-hub #4612).

Comparator class: ``closed-form``. Each expected value is worked by hand from
the published curve parameters, not captured from the code.

Source: DNV-RP-C203 Fatigue Design of Offshore Steel Structures (October 2011),
curve F, both with m1 = 3 and m2 = 5:

* Table 2-1 (in air):             log a1 = 11.855 for N <= 1e7; log a2 = 15.091
* Table 2-2 (seawater with CP):   log a1 = 11.455 for N <= 1e6; log a2 = 15.091

Damage per DNV-RP-F105 Eq. (7.3-1) for one constant stress range:
D_year = f_n x T_year / N(S), with T_year = 3.15576e7 s (365.25 days).

The existing tests in ``test_free_span_f105.py`` check the second (m = 5)
segment in seawater with CP. These tests check the first (m = 3) segment in
both environments, and that the two tabulated segments meet at the knee.
"""

from __future__ import annotations

import math
from dataclasses import replace

import pytest

from digitalmodel.subsea.pipeline.free_span.models import (
    BoundaryConditionF105,
    EnvironmentType,
    PipeSpanInput,
)
from digitalmodel.subsea.pipeline.free_span.span_fatigue_damage import (
    SpanFatigueDamage,
)

SECONDS_PER_YEAR = 3.15576e7
FN_HZ = 0.5
CYCLES_PER_YEAR = FN_HZ * SECONDS_PER_YEAR  # 1.57788e7

# DNV-RP-C203 (2011) curve F, Tables 2-1 and 2-2.
LOG_A1_AIR = 11.855
LOG_A1_CP = 11.455
LOG_A2 = 15.091


@pytest.fixture
def span_cp() -> PipeSpanInput:
    """Span input with curve F in seawater with CP; geometry does not enter D."""
    return PipeSpanInput(
        od_m=0.2731,
        wt_m=0.0127,
        span_length_m=34.0,
        e_modulus_pa=207e9,
        steel_density_kgm3=7850.0,
        content_density_kgm3=900.0,
        water_density_kgm3=1025.0,
        current_velocity_ms=0.8,
        wave_velocity_ms=0.0,
        seabed_gap_m=0.5,
        bc=BoundaryConditionF105.PINNED_PINNED,
        sag_m=0.0,
        structural_damping=0.005,
        hydrodynamic_damping=0.010,
        sn_curve_class="F",
        environment=EnvironmentType.SEAWATER_CP,
        gamma_on_IL=1.1,
        gamma_on_CF=1.3,
        gamma_k=1.15,
    )


def test_air_first_segment_damage_matches_hand_calculation(span_cp):
    """Curve F in air at S = 80 MPa, f_n = 0.5 Hz.

    Knee stress = (10^11.855 / 1e7)^(1/3) = 10^(4.855/3) = 41.53 MPa, so
    80 MPa lies on the first segment.
    N = 10^11.855 / 80^3 = 7.16143e11 / 512,000 = 1.39872e6 cycles.
    D = 1.57788e7 / 1.39872e6 = 11.281 per year; life = 0.08865 years.
    """
    span_air = replace(span_cp, environment=EnvironmentType.IN_AIR)
    fat = SpanFatigueDamage(span_air, FN_HZ, 80.0)

    assert fat.allowable_cycles(80.0) == pytest.approx(1.39872e6, rel=1e-5)
    assert fat.damage_per_year() == pytest.approx(11.281, rel=1e-4)
    assert fat.fatigue_life_years() == pytest.approx(0.08865, rel=1e-3)
    # The second-segment formula would give 10^15.091 / 80^5 = 3.75e5 cycles.
    assert fat.allowable_cycles(80.0) != pytest.approx(10**LOG_A2 / 80.0**5, rel=1e-2)


def test_cp_first_segment_damage_matches_hand_calculation(span_cp):
    """Curve F in seawater with CP at S = 100 MPa, f_n = 0.5 Hz.

    Knee stress = (10^11.455 / 1e6)^(1/3) = 10^(5.455/3) = 65.82 MPa, so
    100 MPa lies on the first segment.
    N = 10^11.455 / 100^3 = 2.85102e11 / 1e6 = 2.85102e5 cycles.
    D = 1.57788e7 / 2.85102e5 = 55.344 per year; life = 0.018069 years.
    """
    fat = SpanFatigueDamage(span_cp, FN_HZ, 100.0)

    assert fat.allowable_cycles(100.0) == pytest.approx(2.85102e5, rel=1e-5)
    assert fat.damage_per_year() == pytest.approx(55.344, rel=1e-4)
    assert fat.fatigue_life_years() == pytest.approx(0.018069, rel=1e-3)


def test_cp_first_segment_is_harsher_than_air_by_the_table_offset(span_cp):
    """At the same first-segment stress the CP curve gives 10^(11.855 - 11.455)
    = 10^0.4 = 2.512 times the in-air damage (Tables 2-1 and 2-2)."""
    span_air = replace(span_cp, environment=EnvironmentType.IN_AIR)
    d_cp = SpanFatigueDamage(span_cp, FN_HZ, 100.0).damage_per_year()
    d_air = SpanFatigueDamage(span_air, FN_HZ, 100.0).damage_per_year()

    assert d_cp / d_air == pytest.approx(10 ** (LOG_A1_AIR - LOG_A1_CP), rel=1e-9)


@pytest.mark.parametrize(
    "environment, log_a1, n_knee",
    [
        (EnvironmentType.IN_AIR, LOG_A1_AIR, 1e7),
        (EnvironmentType.SEAWATER_CP, LOG_A1_CP, 1e6),
    ],
)
def test_tabulated_segments_meet_at_the_knee(span_cp, environment, log_a1, n_knee):
    """Continuity invariant: at the knee stress, the second segment
    10^15.091 / S^5 returns the knee cycle count. The tables round log a to
    three decimals, which moves N by up to about 0.2 %; the tolerance of 0.5 %
    was set before the run."""
    s_knee = (10**log_a1 / n_knee) ** (1.0 / 3.0)
    n_second_segment = 10**LOG_A2 / s_knee**5
    assert n_second_segment == pytest.approx(n_knee, rel=5e-3)

    # Just above the knee the code uses the first segment; just below (CP
    # only, since air cuts off at its limit) it uses the second.
    fat = SpanFatigueDamage(replace(span_cp, environment=environment), FN_HZ, 1.0)
    above = s_knee * 1.001
    assert fat.allowable_cycles(above) == pytest.approx(10**log_a1 / above**3, rel=1e-12)
    if environment is EnvironmentType.SEAWATER_CP:
        below = s_knee * 0.999
        assert fat.allowable_cycles(below) == pytest.approx(
            10**LOG_A2 / below**5, rel=1e-12
        )
    else:
        assert math.isinf(fat.allowable_cycles(s_knee * 0.999))
