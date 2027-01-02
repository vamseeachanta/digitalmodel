# ABOUTME: SwabSurge — tripping-induced swab/surge pressures (Burkhardt clinging constant)
# ABOUTME: Reference: Burkhardt (1961) JPT; API RP 13D. Reuses the Bingham annular friction model.

"""
SwabSurge
=========

Swab and surge pressures induced by moving pipe during tripping, and the
maximum safe tripping speed that keeps bottom-hole pressure inside the
pore/fracture (kick/loss) window.

Physics
-------
Moving pipe drags and displaces mud, producing a frictional pressure change in
the annulus:

    * **Surging** (running in) raises bottom-hole pressure  -> loss / fracture risk.
    * **Swabbing** (pulling out) lowers bottom-hole pressure -> influx / kick risk.

The mud's effective annular velocity from pipe motion uses Burkhardt's mud
**clinging constant** ``Kc`` plus the pipe displacement::

    closed pipe:  V_e = Vp * (Kc + Dod^2 / (Dh^2 - Dod^2))
    open pipe:    V_e = Vp * (Kc + (Dod^2 - Did^2) / (Dh^2 - Dod^2 + Did^2))

``V_e`` is fed into the same Bingham-Plastic annular friction model as
:class:`digitalmodel.well.drilling.hydraulics.WellboreHydraulics`::

    dp = [ PV * V_e / (59850 * D_eq^2) + YP / (200 * D_eq) ] * TVD      [psi]

and converted to an equivalent mud-weight swing ``dEMW = dp / (0.052 * TVD)``.

Flow regime (#9683)
-------------------
The friction law above is laminar. :meth:`SwabSurge.flow_regime` reports the
annular Reynolds number at a trip speed and the critical trip speed, using
the Newtonian-equivalent (apparent) viscosity that makes a Newtonian slot
flow give the same gradient as the Bingham law above::

    mu_a = PV + (59850 / 200) * YP * D_eq / V_e          [cp, V_e in ft/min]
    Re   = rho * V_e * D_eq / mu_a                        (SI, D_eq = Dh - Dod)

The critical Reynolds number defaults to 2100, the Newtonian laminar limit
that ``well.completion.pump_down.friction`` already uses. It is an assumption,
not a value from a drilling standard; a Hedstrom-number critical value for
Bingham fluids is not established here. Above the critical trip speed the
laminar pressure under-predicts swab and surge, so
:meth:`SwabSurge.max_safe_trip_speed` also returns limits capped at that speed
(``*_screened_ft_min``). No turbulent friction model is provided.

Closed-form screening tool (API RP 13D class). The separate transient_pressure
method adds a Joukowsky acoustic magnitude screen using an explicit wave speed
and measured column length. It does not solve wave propagation or change the
steady pressure, equivalent mud-weight or safe-trip-speed results.

Units: diameters in inches, depth in feet, mud weight in ppg, PV in cp,
YP in lbf/100 ft^2, trip speed in ft/min, pressure in psi.
"""

from __future__ import annotations

import math

import numpy as np

from digitalmodel.common.validate import finite

__all__ = ["SwabSurgeResult", "TripSpeedLimit", "SwabSurge", "DEFAULT_CRITICAL_REYNOLDS"]

# Friction constants (identical to WellboreHydraulics; SI-derived field units).
_K_VISCOUS = 59850.0  # gap D_eq/2 in 12*mu*v/h^2 (#5434); was 239400
_K_YIELD = 200.0
_PSI_PER_PPG_FT = 0.052

# Reynolds number in field units: rho [ppg], V [ft/min], D [in], mu [cp].
# Exact factors: 1 lb = 0.45359237 kg, 1 US gal = 3.785411784e-3 m^3,
# 1 ft = 0.3048 m, 1 in = 0.0254 m, 1 cp = 1e-3 Pa s (NIST SP 811, 2008, App. B.8).
_KG_M3_PER_PPG = 0.45359237 / 3.785411784e-3
_RE_FIELD = _KG_M3_PER_PPG * (0.3048 / 60.0) * 0.0254 / 1e-3  # about 15.46

#: Laminar-limit Reynolds number assumed for the regime check (#9683). It is
#: the Newtonian value used in ``well.completion.pump_down.friction``, not a
#: drilling-standard criterion for Bingham fluids.
DEFAULT_CRITICAL_REYNOLDS = 2100.0


def _check_critical_reynolds(value: object) -> float:
    value = finite("critical_reynolds", value)
    if value <= 0.0:
        raise ValueError(f"critical_reynolds must be > 0, got {value}")
    return float(value)


def _check_clinging_constant(value: object) -> float:
    """Return Burkhardt's Kc as a float in [0, 1], or raise ValueError.

    Kc is the fraction of pipe speed carried by mud clinging to the pipe, so
    it is accepted only as a finite real number with 0 <= Kc <= 1. Booleans,
    None, strings and other non-numeric types are refused (#6344).
    """
    if isinstance(value, (bool, np.bool_)) or not isinstance(
        value, (int, float, np.integer, np.floating)
    ):
        raise ValueError(
            f"clinging_constant must be a real number, got {type(value).__name__}"
        )
    kc = float(value)
    if not math.isfinite(kc) or not 0.0 <= kc <= 1.0:
        raise ValueError(f"clinging_constant must be finite and in [0, 1], got {kc}")
    return kc


class SwabSurgeResult:
    """Swab/surge result at one tripping speed."""

    def __init__(
        self,
        *,
        trip_speed_ft_min: float,
        effective_velocity_ft_min: float,
        pressure_psi: float,
        surge_emw_ppg: float,
        swab_emw_ppg: float,
    ) -> None:
        self.trip_speed_ft_min = trip_speed_ft_min
        self.effective_velocity_ft_min = effective_velocity_ft_min
        self.pressure_psi = pressure_psi
        self.surge_emw_ppg = surge_emw_ppg  # running in (BHP up)
        self.swab_emw_ppg = swab_emw_ppg  # pulling out (BHP down)

    def as_dict(self) -> dict[str, float]:
        return {
            "trip_speed_ft_min": self.trip_speed_ft_min,
            "effective_velocity_ft_min": self.effective_velocity_ft_min,
            "pressure_psi": self.pressure_psi,
            "surge_emw_ppg": self.surge_emw_ppg,
            "swab_emw_ppg": self.swab_emw_ppg,
        }


class TripSpeedLimit:
    """Maximum safe tripping speeds against the pore/fracture window."""

    def __init__(
        self,
        *,
        swab_limited_ft_min: float,
        surge_limited_ft_min: float,
        pore_pressure_emw_ppg: float,
        fracture_emw_ppg: float,
        critical_trip_speed_ft_min: float = math.inf,
        critical_reynolds: float = DEFAULT_CRITICAL_REYNOLDS,
    ) -> None:
        # Laminar-formula limits: valid only up to the critical trip speed.
        self.swab_limited_ft_min = swab_limited_ft_min  # pulling-out limit (kick)
        self.surge_limited_ft_min = surge_limited_ft_min  # running-in limit (loss)
        self.pore_pressure_emw_ppg = pore_pressure_emw_ppg
        self.fracture_emw_ppg = fracture_emw_ppg
        self.critical_trip_speed_ft_min = critical_trip_speed_ft_min
        self.critical_reynolds = critical_reynolds

    @property
    def governing_ft_min(self) -> float:
        """The more restrictive of the laminar swab and surge limits (>= 0)."""
        return max(0.0, min(self.swab_limited_ft_min, self.surge_limited_ft_min))

    @property
    def swab_laminar_valid(self) -> bool:
        """True when the swab limit lies inside laminar flow (#9683)."""
        return self.swab_limited_ft_min <= self.critical_trip_speed_ft_min

    @property
    def surge_laminar_valid(self) -> bool:
        """True when the surge limit lies inside laminar flow (#9683)."""
        return self.surge_limited_ft_min <= self.critical_trip_speed_ft_min

    @property
    def swab_screened_ft_min(self) -> float:
        """Swab limit capped at the critical trip speed (#9683)."""
        return min(self.swab_limited_ft_min, self.critical_trip_speed_ft_min)

    @property
    def surge_screened_ft_min(self) -> float:
        """Surge limit capped at the critical trip speed (#9683)."""
        return min(self.surge_limited_ft_min, self.critical_trip_speed_ft_min)

    @property
    def governing_screened_ft_min(self) -> float:
        """The more restrictive capped limit (>= 0), for screening use."""
        return max(0.0, min(self.swab_screened_ft_min, self.surge_screened_ft_min))

    def as_dict(self) -> dict[str, float | bool]:
        return {
            "swab_limited_ft_min": self.swab_limited_ft_min,
            "surge_limited_ft_min": self.surge_limited_ft_min,
            "governing_ft_min": self.governing_ft_min,
            "pore_pressure_emw_ppg": self.pore_pressure_emw_ppg,
            "fracture_emw_ppg": self.fracture_emw_ppg,
            "critical_reynolds": self.critical_reynolds,
            "critical_trip_speed_ft_min": self.critical_trip_speed_ft_min,
            "swab_laminar_valid": self.swab_laminar_valid,
            "surge_laminar_valid": self.surge_laminar_valid,
            "swab_screened_ft_min": self.swab_screened_ft_min,
            "surge_screened_ft_min": self.surge_screened_ft_min,
            "governing_screened_ft_min": self.governing_screened_ft_min,
        }


class SwabSurge:
    """Tripping swab/surge calculator for a single pipe-in-hole section."""

    def __init__(
        self,
        *,
        pipe_od: float,
        pipe_id: float,
        hole_diameter: float,
        mud_weight: float,
        tvd: float,
        plastic_viscosity: float,
        yield_point: float,
        clinging_constant: float = 0.45,
        pipe_config: str = "closed",
    ) -> None:
        pipe_od = finite("pipe_od", pipe_od)
        pipe_id = finite("pipe_id", pipe_id)
        hole_diameter = finite("hole_diameter", hole_diameter)
        mud_weight = finite("mud_weight", mud_weight)
        tvd = finite("tvd", tvd)
        plastic_viscosity = finite("plastic_viscosity", plastic_viscosity)
        yield_point = finite("yield_point", yield_point)
        if hole_diameter <= pipe_od:
            raise ValueError("hole_diameter must exceed pipe_od")
        if pipe_id >= pipe_od:
            raise ValueError("pipe_id must be less than pipe_od")
        if min(pipe_od, pipe_id, mud_weight, tvd) <= 0:
            raise ValueError("pipe_od, pipe_id, mud_weight, tvd must be > 0")
        if plastic_viscosity < 0 or yield_point < 0:
            raise ValueError("PV and YP must be >= 0")
        if pipe_config not in ("closed", "open"):
            raise ValueError("pipe_config must be 'closed' or 'open'")
        kc = _check_clinging_constant(clinging_constant)

        self.pipe_od = float(pipe_od)
        self.pipe_id = float(pipe_id)
        self.hole_diameter = float(hole_diameter)
        self.mud_weight = float(mud_weight)
        self.tvd = float(tvd)
        self.plastic_viscosity = float(plastic_viscosity)
        self.yield_point = float(yield_point)
        self.clinging_constant = kc
        self.pipe_config = pipe_config

    # -- geometry ----------------------------------------------------------

    def displacement_factor(self) -> float:
        """Dimensionless pipe-displacement contribution to annular velocity."""
        dh2, dod2, did2 = (
            self.hole_diameter**2,
            self.pipe_od**2,
            self.pipe_id**2,
        )
        if self.pipe_config == "closed":
            return dod2 / (dh2 - dod2)
        # open: steel displacement splits between annulus and pipe bore by area
        return (dod2 - did2) / (dh2 - dod2 + did2)

    def effective_velocity(self, trip_speed_ft_min: float) -> float:
        """Effective annular mud velocity from pipe motion, ft/min."""
        trip_speed_ft_min = finite("trip_speed_ft_min", trip_speed_ft_min)
        return abs(trip_speed_ft_min) * (
            self.clinging_constant + self.displacement_factor()
        )

    # -- pressures ---------------------------------------------------------

    def pressure(self, trip_speed_ft_min: float) -> float:
        """Swab/surge frictional pressure magnitude over TVD, psi."""
        v_e = self.effective_velocity(trip_speed_ft_min)
        if v_e == 0.0:
            return 0.0
        d_eq = self.hole_diameter - self.pipe_od
        dp_per_ft = (
            self.plastic_viscosity * v_e / (_K_VISCOUS * d_eq**2)
            + self.yield_point / (_K_YIELD * d_eq)
        )
        return dp_per_ft * self.tvd

    # -- flow regime (#9683) -----------------------------------------------

    def apparent_viscosity(self, trip_speed_ft_min: float) -> float:
        """Newtonian-equivalent annular viscosity at a trip speed, cp.

        ``mu_a = PV + (59850 / 200) * YP * D_eq / V_e`` is the viscosity for
        which the Newtonian slot gradient ``PV * V_e / (59850 * D_eq^2)``
        equals this module's Bingham gradient. Infinite at zero speed with a
        nonzero yield point (the fluid does not shear).
        """
        v_e = self.effective_velocity(trip_speed_ft_min)
        d_eq = self.hole_diameter - self.pipe_od
        if v_e == 0.0:
            return math.inf if self.yield_point > 0.0 else self.plastic_viscosity
        return self.plastic_viscosity + (
            _K_VISCOUS / _K_YIELD * self.yield_point * d_eq / v_e
        )

    def annular_reynolds_number(self, trip_speed_ft_min: float) -> float:
        """Annular Reynolds number ``rho V_e D_eq / mu_a`` at a trip speed.

        Zero at zero speed; infinite for a fluid with PV = YP = 0 in motion.
        """
        v_e = self.effective_velocity(trip_speed_ft_min)
        if v_e == 0.0:
            return 0.0
        mu_a = self.apparent_viscosity(trip_speed_ft_min)
        if mu_a == 0.0:
            return math.inf
        d_eq = self.hole_diameter - self.pipe_od
        return _RE_FIELD * self.mud_weight * v_e * d_eq / mu_a

    def critical_trip_speed(
        self, critical_reynolds: float = DEFAULT_CRITICAL_REYNOLDS
    ) -> float:
        """Trip speed (ft/min) at which the annular Reynolds number reaches
        ``critical_reynolds``; the laminar friction law holds below it.

        With ``Re = C rho V D / (PV + k YP D / V)`` the condition
        ``Re = Re_c`` is the quadratic ``C rho D V^2 - Re_c PV V - Re_c k YP D = 0``
        in the effective velocity ``V``; its positive root is divided by the
        clinging-plus-displacement factor.
        """
        re_c = _check_critical_reynolds(critical_reynolds)
        d_eq = self.hole_diameter - self.pipe_od
        a = _RE_FIELD * self.mud_weight * d_eq
        b = re_c * self.plastic_viscosity
        c = re_c * (_K_VISCOUS / _K_YIELD) * self.yield_point * d_eq
        v_crit = (b + math.sqrt(b * b + 4.0 * a * c)) / (2.0 * a)
        # The displacement factor is > 0 for any valid geometry.
        return v_crit / (self.clinging_constant + self.displacement_factor())

    def flow_regime(
        self,
        trip_speed_ft_min: float,
        critical_reynolds: float = DEFAULT_CRITICAL_REYNOLDS,
    ) -> dict[str, float | bool | str]:
        """Annular flow-regime check at a trip speed (#9683).

        Unbounded values (apparent viscosity at rest with a yield point,
        Reynolds number of an inviscid fluid in motion) are returned as None.

        ``laminar_model_valid`` is False when the trip speed exceeds the
        critical trip speed; the swab/surge pressure is then under-predicted
        by the laminar law and no turbulent result is computed.
        """
        trip_speed_ft_min = finite("trip_speed_ft_min", trip_speed_ft_min)
        re_c = _check_critical_reynolds(critical_reynolds)
        re = self.annular_reynolds_number(trip_speed_ft_min)
        mu_a = self.apparent_viscosity(trip_speed_ft_min)
        critical = self.critical_trip_speed(re_c)
        laminar = abs(trip_speed_ft_min) <= critical
        return {
            "trip_speed_ft_min": abs(trip_speed_ft_min),
            # None where the value is unbounded, so the dict stays JSON-safe.
            "apparent_viscosity_cp": mu_a if math.isfinite(mu_a) else None,
            "annular_reynolds_number": re if math.isfinite(re) else None,
            "critical_reynolds": re_c,
            "critical_trip_speed_ft_min": critical,
            "regime": "laminar" if laminar else "beyond_laminar",
            "laminar_model_valid": laminar,
            "criterion": (
                "Re = rho V_e (Dh - Dod) / mu_a with the Bingham-equivalent "
                "apparent viscosity; critical Re assumed (Newtonian 2100 by "
                "default), Hedstrom criterion not established"
            ),
        }

    def _demw(self, pressure_psi: float) -> float:
        return pressure_psi / (_PSI_PER_PPG_FT * self.tvd)

    def transient_pressure(
        self,
        initial_trip_speed_ft_min: float,
        final_trip_speed_ft_min: float,
        *,
        wave_speed_ft_s: float,
        column_length_ft: float,
        ramp_time_s: float = 0.0,
    ) -> float:
        """Acoustic pressure-change magnitude [psi] for a pipe-speed change.

        Signed trip speeds distinguish reversals. The existing clinging and
        displacement model maps the speed change to effective fluid velocity;
        it remains an uncalibrated annular approximation. Wave speed and
        measured acoustic path length are explicit inputs; TVD is not used.
        The transient helper cites the public Joukowsky basis and documents
        the approximate ramp attenuation. Reflections, cavitation and mud
        compressibility changes are excluded. Pressure sign depends on the
        boundary: this magnitude must not be interpreted as predicted BHP or
        added automatically to steady pressure or safe-speed limits.
        """
        # Lazy imports keep the existing steady-only API independent of Pint.
        from digitalmodel.units import Q_
        from digitalmodel.well.completion.pump_down.transients import surge_pressure

        # finite() refuses booleans and non-finite speeds, as evaluate() does
        # (#7856 report finding F7); Kc was checked in the constructor.
        initial_trip_speed_ft_min = finite(
            "initial_trip_speed_ft_min", initial_trip_speed_ft_min)
        final_trip_speed_ft_min = finite(
            "final_trip_speed_ft_min", final_trip_speed_ft_min)
        change = abs(initial_trip_speed_ft_min - final_trip_speed_ft_min) * (
            self.clinging_constant + self.displacement_factor()
        )
        pressure = surge_pressure(
            Q_(self.mud_weight, "ppg"),
            Q_(wave_speed_ft_s, "ft/s"),
            Q_(change, "ft/min"),
            Q_(column_length_ft, "ft"),
            Q_(ramp_time_s, "s"),
        )
        return float(pressure.to("psi").magnitude)

    def evaluate(self, trip_speed_ft_min: float) -> SwabSurgeResult:
        """Swab and surge equivalent mud weights at a tripping speed."""
        trip_speed_ft_min = finite("trip_speed_ft_min", trip_speed_ft_min)
        p = self.pressure(trip_speed_ft_min)
        demw = self._demw(p)
        return SwabSurgeResult(
            trip_speed_ft_min=abs(trip_speed_ft_min),
            effective_velocity_ft_min=self.effective_velocity(trip_speed_ft_min),
            pressure_psi=p,
            surge_emw_ppg=self.mud_weight + demw,
            swab_emw_ppg=self.mud_weight - demw,
        )

    # -- safe tripping speed ----------------------------------------------

    def _speed_for_pressure(self, target_pressure_psi: float) -> float:
        """Trip speed (ft/min) giving the target swab/surge pressure.

        ``dp(Vp) = a*Vp + b`` with viscous slope ``a`` and yield offset ``b``.
        Returns 0.0 if the yield offset alone already exceeds the target (no
        nonzero speed is safe) or the section has no viscous slope.
        """
        d_eq = self.hole_diameter - self.pipe_od
        factor = self.clinging_constant + self.displacement_factor()
        a = self.plastic_viscosity * factor / (_K_VISCOUS * d_eq**2) * self.tvd
        b = self.yield_point / (_K_YIELD * d_eq) * self.tvd
        if target_pressure_psi <= b or a <= 0.0:
            return 0.0
        return (target_pressure_psi - b) / a

    def max_safe_trip_speed(
        self,
        pore_pressure_emw_ppg: float,
        fracture_emw_ppg: float,
        critical_reynolds: float = DEFAULT_CRITICAL_REYNOLDS,
    ) -> TripSpeedLimit:
        """Max tripping speeds keeping BHP inside the pore/fracture window.

        Swab limit: pulling out must not drop EMW below the pore pressure.
        Surge limit: running in must not raise EMW above the fracture gradient.

        ``swab_limited_ft_min`` and ``surge_limited_ft_min`` come from the
        laminar law and are kept unchanged; a limit above the critical trip
        speed is outside that law (``*_laminar_valid`` False). Use the
        ``*_screened_ft_min`` values, capped at the critical trip speed, for
        screening (#9683).
        """
        re_c = _check_critical_reynolds(critical_reynolds)
        pore_pressure_emw_ppg = finite("pore_pressure_emw_ppg", pore_pressure_emw_ppg)
        fracture_emw_ppg = finite("fracture_emw_ppg", fracture_emw_ppg)
        swab_margin_ppg = self.mud_weight - pore_pressure_emw_ppg
        surge_margin_ppg = fracture_emw_ppg - self.mud_weight
        swab_dp = max(0.0, swab_margin_ppg) * _PSI_PER_PPG_FT * self.tvd
        surge_dp = max(0.0, surge_margin_ppg) * _PSI_PER_PPG_FT * self.tvd
        return TripSpeedLimit(
            swab_limited_ft_min=self._speed_for_pressure(swab_dp),
            surge_limited_ft_min=self._speed_for_pressure(surge_dp),
            pore_pressure_emw_ppg=pore_pressure_emw_ppg,
            fracture_emw_ppg=fracture_emw_ppg,
            critical_trip_speed_ft_min=self.critical_trip_speed(re_c),
            critical_reynolds=re_c,
        )
