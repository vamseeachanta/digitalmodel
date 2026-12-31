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

    dp = [ PV * V_e / (59850 * D_eq^2) + YP / (200 * D_eq) ] * MD      [psi]

for laminar flow. Measured length MD defaults to TVD for a vertical section.
Above generalized Reynolds number 2100 the screen uses the larger of the
laminar loss and smooth-wall Fanning loss (Lubricants 14(11), 420, equations
33, 38–39 and 58). The Bingham apparent viscosity approximation uses the
slot shear rate 8 V_e / D_eq. Roughness and eccentricity are excluded.
Pressure is converted to an equivalent mud-weight swing ``dEMW = dp / (0.052 * TVD)``.

Closed-form screening tool (API RP 13D class; conformity with the licensed
RP 13D, 7th edition (September 2017), is assumed and was not checked). The separate transient_pressure
method adds a Joukowsky acoustic magnitude screen using an explicit wave speed
and measured column length. It does not solve wave propagation or change the
steady pressure, equivalent mud-weight or safe-trip-speed results.

Units: diameters in inches, depth in feet, mud weight in ppg, PV in cp,
YP in lbf/100 ft^2, trip speed in ft/min, pressure in psi.
"""

from __future__ import annotations

import math

import numpy as np

from digitalmodel.common.validate import finite, positive

__all__ = ["SwabSurgeResult", "TripSpeedLimit", "SwabSurge"]

# Friction constants (identical to WellboreHydraulics; SI-derived field units).
_K_VISCOUS = 59850.0  # gap D_eq/2 in 12*mu*v/h^2 (#5434); was 239400
_K_YIELD = 200.0
_PSI_PER_PPG_FT = 0.052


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
    ) -> None:
        self.swab_limited_ft_min = swab_limited_ft_min  # pulling-out limit (kick)
        self.surge_limited_ft_min = surge_limited_ft_min  # running-in limit (loss)
        self.pore_pressure_emw_ppg = pore_pressure_emw_ppg
        self.fracture_emw_ppg = fracture_emw_ppg

    @property
    def governing_ft_min(self) -> float:
        """The more restrictive of the swab and surge limits (>= 0)."""
        return max(0.0, min(self.swab_limited_ft_min, self.surge_limited_ft_min))

    def as_dict(self) -> dict[str, float]:
        return {
            "swab_limited_ft_min": self.swab_limited_ft_min,
            "surge_limited_ft_min": self.surge_limited_ft_min,
            "governing_ft_min": self.governing_ft_min,
            "pore_pressure_emw_ppg": self.pore_pressure_emw_ppg,
            "fracture_emw_ppg": self.fracture_emw_ppg,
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
        md: float | None = None,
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
        self.md = tvd if md is None else positive("md", md)
        if self.md < tvd:
            raise ValueError("md must be at least tvd")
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
        """Swab/surge frictional pressure magnitude over measured length, psi."""
        v_e = self.effective_velocity(trip_speed_ft_min)
        if v_e == 0.0:
            return 0.0
        d_eq = self.hole_diameter - self.pipe_od
        dp_per_ft = (
            self.plastic_viscosity * v_e / (_K_VISCOUS * d_eq**2)
            + self.yield_point / (_K_YIELD * d_eq)
        )
        laminar = dp_per_ft * self.md
        if not laminar:
            return 0.0
        # SI units for generalized Reynolds number and smooth-wall friction.
        velocity = v_e * .3048 / 60
        gap = d_eq * .0254
        rho = self.mud_weight * 119.82643
        viscosity = self.plastic_viscosity * .001 + self.yield_point * .478803 * gap / (8 * velocity)
        reynolds = 4 * rho * velocity * gap / (3 * viscosity)
        if reynolds <= 2100:
            return laminar
        # Prandtl-Karman relation in terms of 1/sqrt(Fanning f).
        inverse = 10.0
        for _ in range(16):
            inverse = 4 * math.log10(reynolds / inverse) - .4
        turbulent = 2 * rho * velocity**2 * (self.md * .3048) / (gap * inverse**2)
        return max(laminar, turbulent / 6894.757)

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

        The laminar inverse bounds speed from above. Bisect the forward
        pressure law on its feasible side if turbulence limits speed first.
        """
        d_eq = self.hole_diameter - self.pipe_od
        factor = self.clinging_constant + self.displacement_factor()
        a = self.plastic_viscosity * factor / (_K_VISCOUS * d_eq**2) * self.md
        b = self.yield_point / (_K_YIELD * d_eq) * self.md
        if target_pressure_psi <= b or a <= 0.0:
            return 0.0
        low, high = 0.0, (target_pressure_psi - b) / a
        if self.pressure(high) <= target_pressure_psi:
            return high
        for _ in range(56):
            mid = (low + high) / 2
            if self.pressure(mid) <= target_pressure_psi:
                low = mid
            else:
                high = mid
        return low

    def max_safe_trip_speed(
        self, pore_pressure_emw_ppg: float, fracture_emw_ppg: float
    ) -> TripSpeedLimit:
        """Max tripping speeds keeping BHP inside the pore/fracture window.

        Swab limit: pulling out must not drop EMW below the pore pressure.
        Surge limit: running in must not raise EMW above the fracture gradient.
        """
        pore_pressure_emw_ppg = positive("pore_pressure_emw_ppg", pore_pressure_emw_ppg)
        fracture_emw_ppg = positive("fracture_emw_ppg", fracture_emw_ppg)
        if fracture_emw_ppg <= pore_pressure_emw_ppg:
            raise ValueError("fracture_emw_ppg must exceed pore_pressure_emw_ppg")
        swab_margin_ppg = self.mud_weight - pore_pressure_emw_ppg
        surge_margin_ppg = fracture_emw_ppg - self.mud_weight
        swab_dp = max(0.0, swab_margin_ppg) * _PSI_PER_PPG_FT * self.tvd
        surge_dp = max(0.0, surge_margin_ppg) * _PSI_PER_PPG_FT * self.tvd
        return TripSpeedLimit(
            swab_limited_ft_min=self._speed_for_pressure(swab_dp),
            surge_limited_ft_min=self._speed_for_pressure(surge_dp),
            pore_pressure_emw_ppg=pore_pressure_emw_ppg,
            fracture_emw_ppg=fracture_emw_ppg,
        )
