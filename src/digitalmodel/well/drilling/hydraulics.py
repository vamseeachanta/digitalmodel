# ABOUTME: WellboreHydraulics — generalised annular hydraulics for arbitrary pipe/hole geometry
# ABOUTME: Reference: API RP 13D (Bingham Plastic), SPE Drilling Engineering, Chapter 4

"""
WellboreHydraulics
==================

Generalised steady-state wellbore hydraulics for arbitrary pipe-in-hole geometry.
Uses the Bingham Plastic rheological model (plastic viscosity + yield point).

Key outputs:
    annular_velocity()         ft/min — average upward fluid velocity in annulus
    pressure_drop_annulus()    psi    — frictional pressure loss over the flow length (MD)
    ecd(annular_pressure_loss) ppg    — equivalent circulating density
    cuttings_transport_ratio() 0–1   — ratio of AV to minimum cleaning velocity

Units throughout:
    lengths / diameters : inches (geometry), feet (depth)
    flow rate           : gal/min
    mud weight          : ppg (lb/gal)
    viscosity           : cp
    yield point         : lbf/100 ft^2
    pressure            : psi
"""


from fractions import Fraction
from sys import float_info

from digitalmodel.common.validate import finite, non_negative, positive

FIELD_GRADIENT_FACTOR = 0.052  # (psi/ft)/ppg, rounded field convention


def _ecd(
    mud_weight: float, tvd: float, annular_pressure_loss: float, gradient_factor: float
) -> float:
    """MW + annular loss / (gradient factor × TVD), Bourgoyne et al., ch. 4.

    Shared by the field hydraulics model and the field/SI rig calculators.
    The caller supplies consistent units and a positive vertical depth.
    """
    return mud_weight + annular_pressure_loss / (gradient_factor * tvd)


class WellboreHydraulics:
    """
    Wellbore hydraulics calculator for a single pipe-in-hole section.

    Parameters
    ----------
    pipe_od : float
        Drill pipe outer diameter, inches.
    pipe_id : float
        Drill pipe inner diameter, inches.
    hole_diameter : float
        Borehole / casing inner diameter, inches.  Must be > pipe_od.
    mud_weight : float
        Static mud weight, ppg.  Must be > 0.
    flow_rate : float
        Pump flow rate, gal/min.  Must be >= 0.
    tvd : float
        True vertical depth of the interval, ft.  Must be > 0.
    plastic_viscosity : float
        Bingham Plastic plastic viscosity (PV), cp.  Must be >= 0.
    yield_point : float
        Bingham Plastic yield point (YP), lbf/100 ft^2.  Must be >= 0.
    measured_depth : float, optional
        Flow length of the annulus along the hole, ft.  Must be >= tvd.
        Defaults to tvd (a vertical section).  Friction accumulates over
        this length; ECD still divides by tvd (#7856, F6).
    """

    # Minimum annular velocity for adequate cuttings transport (water-based mud)
    _MIN_CLEANING_AV_FT_MIN: float = 120.0

    def __init__(
        self,
        pipe_od: float,
        pipe_id: float,
        hole_diameter: float,
        mud_weight: float,
        flow_rate: float,
        tvd: float,
        plastic_viscosity: float,
        yield_point: float,
        measured_depth: float | None = None,
    ) -> None:
        self._validate(
            pipe_od, pipe_id, hole_diameter, mud_weight, flow_rate, tvd,
            plastic_viscosity, yield_point,
        )
        self.pipe_od = float(pipe_od)
        self.pipe_id = float(pipe_id)
        self.hole_diameter = float(hole_diameter)
        self.mud_weight = float(mud_weight)
        self.flow_rate = float(flow_rate)
        self.tvd = float(tvd)
        self.plastic_viscosity = float(plastic_viscosity)
        self.yield_point = float(yield_point)
        if measured_depth is None:
            self.measured_depth = self.tvd
        else:
            md = positive("measured_depth", measured_depth)
            if md < self.tvd:
                raise ValueError(
                    f"measured_depth ({md}) must not be less than tvd ({self.tvd})"
                )
            self.measured_depth = md

    # ------------------------------------------------------------------
    # Public API
    # ------------------------------------------------------------------

    def annular_velocity(self) -> float:
        """
        Average annular velocity (upward), ft/min.

        Formula (field units, Bourgoyne et al. SPE Textbook Vol 2):
            AV = 24.51 * q / (D_hole^2 - D_pipe_od^2)

        where q is in gal/min and D in inches.

        Derivation of constant:
            AV [ft/min] = q [gal/min] * 231 [in^3/gal]
                          / (pi/4 * (D_h^2 - D_od^2) [in^2]) / 12  [in/ft]
                        = q * 231 * 4 / (12 * pi * (D_h^2 - D_od^2))
                        = q * 24.51 / (D_h^2 - D_od^2)
        """
        if self.flow_rate == 0.0:
            return 0.0
        # Factor the area to retain precision for a narrow annulus.
        hole, pipe = self.hole_diameter, self.pipe_od
        area_term = (hole - pipe) * (hole + pipe)
        numerator = 24.51 * self.flow_rate
        # Subnormal products can lose significant digits before division.
        if (float_info.min <= numerator <= float_info.max
                and float_info.min <= area_term <= float_info.max):
            return positive("annular_velocity", numerator / area_term)
        # Only extreme inputs need an exact ratio before conversion to float.
        area = Fraction(hole) ** 2 - Fraction(pipe) ** 2
        return positive("annular_velocity", Fraction(24.51) * Fraction(self.flow_rate) / area)

    def pressure_drop_annulus(self) -> float:
        """
        Annular frictional pressure drop over the flow length, psi.

        Uses the Bingham Plastic laminar slot-flow approximation derived from
        SI first principles and converted to field units:

            dp/dL [psi/ft] = PV * AV / (59850 * D_eq^2)
                           + YP / (200 * D_eq)

        where:
            AV    = annular velocity, ft/min
            D_eq  = hole_diameter - pipe_od, inches
            PV    = plastic viscosity, cp
            YP    = yield point, lbf/100 ft^2

        Constant derivation:
            Slot-flow Bingham with gap h = D_eq/2 (the annulus clearance):
            dp/dz [Pa/m] = 12*mu*v/h^2 + 3*tau_y/h = 48*mu*v/D_eq^2 + 6*tau_y/D_eq
            Converting v[ft/min -> m/s], D_eq[in -> m], mu[cp -> Pa.s], tau_y[lbf/100ft^2 -> Pa]:
            K1 = 48 * 0.3048 / (1000 * 196.85 * 0.0254^2 * 6894.757) ≈ 1/59850
            K2 = 6 * 0.4788 * 0.3048 / (0.0254 * 6894.757)           ≈ 1/200
            K1 equals the laminar Bingham annulus term mu*v/(1000*D_eq^2) with v
            in ft/s (Bourgoyne et al., Applied Drilling Engineering, 1986,
            section 4.6) after v = AV/60. The former 239400 put D_eq where the
            gap D_eq/2 belongs and made the viscous term 4 times too small
            (#5434): for 400 gpm in 8.5 x 5 in it understated the annular loss
            by 16 % and overstated the swab-limited trip speed about 4 times.

        Returns frictional pressure loss = (dp/dL) * measured_depth, the
        flow length along the hole (equal to tvd unless given; #7856, F6).
        The laminar formula is applied without a flow-regime check.
        """
        av = self.annular_velocity()
        if av == 0.0:
            return 0.0
        d_eq = self.hole_diameter - self.pipe_od  # inches
        dp_per_ft = (
            (self.plastic_viscosity * av) / (59850.0 * d_eq ** 2)
            + self.yield_point / (200.0 * d_eq)
        )
        return dp_per_ft * self.measured_depth

    def ecd(self, annular_pressure_loss: float) -> float:
        """
        Equivalent circulating density, ppg.

        Formula:
            ECD = mud_weight + annular_pressure_loss / (0.052 * tvd)

        Parameters
        ----------
        annular_pressure_loss : float
            Annular frictional pressure loss, psi.  Typically the value
            returned by pressure_drop_annulus(), but callers may supply
            additional contributions (e.g. cuttings load, BHA tool drop).

        Returns
        -------
        float
            ECD in ppg.
        """
        loss = finite("annular_pressure_loss", annular_pressure_loss)
        return _ecd(self.mud_weight, self.tvd, loss, FIELD_GRADIENT_FACTOR)

    def cuttings_transport_ratio(self) -> float:
        """
        Cuttings transport ratio (CTR), dimensionless, capped in [0, 1].

        CTR = AV / MIN_AV   (capped at 1.0)

        Threshold: 120 ft/min for water-based mud (industry consensus).
        CTR >= 1.0 indicates adequate hole cleaning; < 0.5 is poor.
        """
        av = self.annular_velocity()
        if av <= 0.0:
            return 0.0
        return min(av / self._MIN_CLEANING_AV_FT_MIN, 1.0)

    # ------------------------------------------------------------------
    # Internal validation
    # ------------------------------------------------------------------

    @staticmethod
    def _validate(
        pipe_od: float,
        pipe_id: float,
        hole_diameter: float,
        mud_weight: float,
        flow_rate: float,
        tvd: float,
        plastic_viscosity: float,
        yield_point: float,
    ) -> None:
        # Finite checks first: NaN fails every comparison and would pass them (#6016).
        pipe_od = positive("pipe_od", pipe_od)
        pipe_id = positive("pipe_id", pipe_id)
        hole_diameter = positive("hole_diameter", hole_diameter)
        mud_weight = positive("mud_weight", mud_weight)
        non_negative("flow_rate", flow_rate)
        positive("tvd", tvd)
        non_negative("plastic_viscosity", plastic_viscosity)
        non_negative("yield_point", yield_point)
        if pipe_id >= pipe_od:
            raise ValueError(
                f"pipe_id ({pipe_id}) must be less than pipe_od ({pipe_od})"
            )
        if hole_diameter <= pipe_od:
            raise ValueError(
                f"hole_diameter ({hole_diameter}) must be greater than pipe_od ({pipe_od})"
            )
