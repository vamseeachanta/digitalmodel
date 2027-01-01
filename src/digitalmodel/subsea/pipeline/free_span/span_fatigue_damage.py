"""
DNV RP F105 Section 7.3 + DNV-RP-C203 — Fatigue damage accumulation.

Uses the bilinear S-N curve from ``_bilinear_sn``, whose parameters come from
``digitalmodel.fatigue.c203_sn_tables``: DNV-RP-C203 (2011) Tables 2-1 (in air,
knee at 1e7 cycles) and 2-2 (seawater with CP, knee at 1e6 cycles), 14 classes
(#2165). The C203 table and F105 clause locations are assumed pending
verification against the cited editions.

DNV-RP-C203 F class, for example:
    in air:           log a1 = 11.855, m1 = 3.0; log a2 = 15.091, m2 = 5.0
    seawater with CP: log a1 = 11.455, m1 = 3.0; the same second segment
    fatigue limit at 1e7 cycles: 41.52 MPa (the same in both tables)

Each environment uses its own curve and nothing else (#2165, PR #2195 review
r1 finding 3):

* seawater with CP: the full bilinear curve, m2 = 5 below the 1e6 knee, with
  no cut-off; damage below the in-air limit is counted.
* in air: screening convention for the single constant-amplitude VIV stress
  range: below the air curve's own tabulated fatigue limit (41.52 MPa for F,
  equal to its 1e7 knee stress) the damage is taken as zero. The cut-off is
  the curve's own ``fatigue_limit`` and is never carried to another
  environment.

Palmgren-Miner rule (F105 Eq 7.3-1):
    D_annual = f_n × T_year / N(Δσ)
    where N(Δσ) from the bilinear S-N curve

Fatigue life = 1 / D_annual  [years]
"""

from __future__ import annotations

import math

from digitalmodel.common import validate

from .models import EnvironmentType, PipeSpanInput

# seconds per year (365.25 days)
_SECONDS_PER_YEAR: float = 3.15576e7


class SpanFatigueDamage:
    """Palmgren-Miner fatigue damage per DNV RP F105 Sec 7.3 + DNV-RP-C203.

    Parameters
    ----------
    inp         PipeSpanInput (carries sn_curve_class and environment)
    fn          Governing natural frequency [Hz] (use CF fn for VIV fatigue)
    stress_mpa  Stress range Δσ per cycle [MPa] (= 2 × peak for fully-reversed VIV)
    """

    def __init__(
        self,
        inp: PipeSpanInput,
        fn: float,
        stress_mpa: float,
    ) -> None:
        self._inp = inp
        self._fn = validate.non_negative("frequency", fn)
        self._stress_mpa = validate.non_negative("stress range", stress_mpa)
        self._curve = self._load_sn_curve()
        # Screening cut-off: the selected curve's own fatigue limit (in air
        # the tabulated limit; seawater with CP has none).
        self._fatigue_limit_mpa = self._curve.fatigue_limit

    @property
    def screening_cut_off_mpa(self) -> float:
        """Stress range at or below which the damage is taken as zero [MPa].

        The selected curve's own fatigue limit: the tabulated in-air limit for
        the air curve, 0.0 for seawater with CP (no cut-off).
        """
        return self._fatigue_limit_mpa

    # ------------------------------------------------------------------
    # S-N curve loading
    # ------------------------------------------------------------------

    def _load_sn_curve(self):
        """Load the DNV-RP-C203 S-N curve of the selected environment.

        With ``sn_detail_thickness_mm`` set, the curve carries the DNV-RP-C203
        (2011) Eq. (2.4.3) thickness effect S*(t/t_ref)**k for t > t_ref
        (#4274 item 30).
        """
        from ._bilinear_sn import _class_thickness_exponent, get_sn_curve
        from digitalmodel.fatigue.c203_sn_tables import T_REF_WELDED_MM

        thickness = getattr(self._inp, "sn_detail_thickness_mm", None)
        exponent = getattr(self._inp, "sn_thickness_exponent", None)
        if thickness is not None and (
            isinstance(thickness, bool)
            or not isinstance(thickness, (int, float))
            or not math.isfinite(thickness)
            or thickness <= 0.0
        ):
            raise ValueError("sn_detail_thickness_mm must be finite and positive")
        if exponent is not None and (
            isinstance(exponent, bool)
            or not isinstance(exponent, (int, float))
            or not math.isfinite(exponent)
            or exponent < 0.0
        ):
            raise ValueError("sn_thickness_exponent must be finite and nonnegative")

        env = self._inp.environment
        curve = get_sn_curve(
            curve_class=self._inp.sn_curve_class,
            environment=env.value if isinstance(env, EnvironmentType) else env,
            thickness_mm=thickness,
            thickness_ref_mm=T_REF_WELDED_MM,
            thickness_exponent=exponent,
        )
        self._thickness_factor = 1.0
        if thickness is not None and thickness > T_REF_WELDED_MM:
            k = exponent if exponent is not None else _class_thickness_exponent(
                self._inp.sn_curve_class.upper()
            )
            self._thickness_factor = (thickness / T_REF_WELDED_MM) ** k
        self._thickness_correction_applied = thickness is not None
        return curve

    @property
    def thickness_factor(self) -> float:
        """Stress multiplier (t/t_ref)**k of Eq. (2.4.3); 1.0 when not applied."""
        return self._thickness_factor

    @property
    def thickness_correction_applied(self) -> bool:
        """True when a detail thickness was supplied and Eq. (2.4.3) evaluated."""
        return self._thickness_correction_applied

    # ------------------------------------------------------------------
    # Allowable cycles N(S)
    # ------------------------------------------------------------------

    def allowable_cycles(self, stress_mpa: float) -> float:
        """Allowable cycles N from the S-N curve.

        The environment correction is already baked into the curve selection
        (separate "air" and "seawater_cp" parameter sets in DNV-RP-C203).

        Returns ``math.inf`` when *stress_mpa* is at or below the screening
        cut-off of the selected curve (in air only).
        """
        stress = validate.non_negative("stress range", stress_mpa)
        if stress <= self._fatigue_limit_mpa:
            return math.inf
        return validate.positive("allowable cycles", self._curve.get_allowable_cycles(stress))

    # ------------------------------------------------------------------
    # Annual damage and life
    # ------------------------------------------------------------------

    def damage_per_year(self) -> float:
        """Annual Miner fatigue damage  D = f_n × T_year / N(Δσ).

        Returns 0.0 at or below the screening cut-off (in air only).
        """
        N = self.allowable_cycles(self._stress_mpa)
        if N == math.inf:
            return 0.0
        cycles_per_year = self._fn * _SECONDS_PER_YEAR
        return cycles_per_year / N

    def fatigue_life_years(self) -> float:
        """Fatigue life = 1 / D_annual  [years].

        Returns math.inf when the annual damage is zero.
        """
        D = self.damage_per_year()
        if D <= 0.0:
            return math.inf
        return 1.0 / D
