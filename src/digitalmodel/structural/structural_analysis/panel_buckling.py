# ABOUTME: Closed-form stiffened-panel (plate + longitudinal stiffener) buckling
# ABOUTME: solver per DNV-RP-C201. VALIDATED against the 0119-015 worked example.
"""
Stiffened Panel Buckling Analysis
=================================

A clean, hand-derivable, closed-form buckling solver for a single stiffened
panel made of a plate field reinforced by one longitudinal stiffener
(tee, flat-bar, or angle section), following DNV-RP-C201 ("Buckling Strength of
Plated Structures").

Three failure modes are screened and the governing (most-utilised) one is
reported:

1. ``plate_induced`` -- buckling of the unstiffened plate field that spans
   *between* longitudinal stiffeners (width = stiffener spacing), delegated to
   :class:`PlateBucklingAnalyzer`.
2. ``column`` -- the continuous stiffener with its effective plate flange as
   a beam-column, DNV-RP-C201 (October 2010) Sec. 7.7.1, Eq. 7.50 to 7.57:
   Sec. 7.3 effective width, Sec. 7.5 column strength, Sec. 7.7.3
   resistances, lateral pressure on the plate or stiffener side and the
   Sec. 7.6 shear term (:meth:`StiffenedPanelBucklingAnalyzer.stiffener_interaction`).
   Until #5173 this mode was a Eurocode 3 curve "c" column on the full
   spacing with no lateral pressure.
3. ``torsional`` -- lateral-torsional (tripping) buckling of the stiffener,
   per DNV-RP-C201 Sec. 7.5.2.

Validation (see ``docs/domains/plate-buckling/panel-buckling-validation-2026-06-26.md``)
---------------------------------------------------------------------------------------
Validated against the 0119-015 stiffened-panel worked example (plate 700 x 12 mm,
tee stiffener web 600 x 10 / flange 200 x 20 mm, fy 234.6 MPa, E 210 105 MPa):

==========================  ===========  ===========  =========
Quantity                    This solver  Reference    Delta
==========================  ===========  ===========  =========
Effective area A (mm^2)        18 400       18 400      0.0%
Neutral axis (mm, outer)       239.70       239.70      0.0%
Second moment I (mm^4)       1.255e9      1.255e9*     0.0%
Plate elastic stress (MPa)    223.3        223.52      0.1%
Column slenderness lambda     0.090        0.0902      0.2%
Torsional fET (MPa)           442.1        441.66      0.1%
Torsional slenderness lT      0.7285       0.729       0.1%
Torsional resistance fT       215.6        215.61      0.0%
==========================  ===========  ===========  =========

\\* The legacy spreadsheet reports I = 1.273e9 because its flange parallel-axis
term mixes the neutral-axis reference (a 6 mm error); the hand calculation
1.255e9 is correct and is what this solver returns.

Remaining modelling limitations
-------------------------------
- A transverse stress sigma_y enters Sec. 7.7 through Cys (Eq. 7.16) and p0
  (Eq. 7.9 to 7.12), which are not implemented: ``check_panel`` refuses a
  nonzero sigma_y unless the caller states that the stiffener is checked
  neglecting it (Sec. 7.1, method 2 of Sec. 8.4).
- Continuous stiffeners with equal spans and equal pressure only
  (M1 = q l^2/12, M2 = q l^2/24); sniped stiffeners (Sec. 7.7.2) and
  tension field action (Eq. 7.2) are not covered.
- zp is taken to the plate mid-thickness and zt to the stiffener outer fibre;
  Fig. 7-3 is not legible in the held text.
- A single longitudinal stiffener with its associated plate flange is modelled;
  girder-level (cross-stiffener) interaction is out of scope.

Units (consistent with the rest of ``structural_analysis``): stresses in MPa,
lengths in mm, Young's modulus in MPa, areas in mm^2, second moments in mm^4.
"""

import math
from dataclasses import dataclass, field
from typing import Dict, Optional, Tuple

import numpy as np

from digitalmodel.common import validate as _v

from digitalmodel.common.limits import within_limit

from .models import MaterialProperties, PlateGeometry
from .buckling import PlateBucklingAnalyzer, ColumnBucklingAnalyzer, _require_gamma_m
from digitalmodel.codes import DNV_RP_C201


# This stiffened-panel solver is validated (see module docstring) -> production.
PRELIMINARY = False


@dataclass
class StiffenerGeometry:
    """Longitudinal stiffener cross-section.

    All dimensions in mm.

    ``section_type`` is one of ``"tee"``, ``"flatbar"`` or ``"angle"``.
    For a flat-bar the flange dimensions are ignored (set them to 0). For an
    angle the flange is treated, in this simplified vertical-section model,
    identically to a tee flange sitting at the top of the web (the lateral
    offset of an angle flange is neglected -- a documented simplification).
    """

    web_height: float       # h_w (mm)
    web_thickness: float     # t_w (mm)
    flange_width: float      # b_f (mm) -- 0 for flatbar
    flange_thickness: float  # t_f (mm) -- 0 for flatbar
    spacing: float           # s, spacing between stiffeners (mm)
    section_type: str = "tee"

    def __post_init__(self):
        st = self.section_type.lower()
        if st not in ("tee", "flatbar", "angle"):
            raise ValueError(
                f"section_type must be 'tee', 'flatbar' or 'angle', got {self.section_type!r}"
            )
        self.section_type = st
        # Use Python floats before taking powers of section dimensions.
        for name in ("web_height", "web_thickness", "spacing"):
            setattr(self, name, _v.positive(name, getattr(self, name)))
        for name in ("flange_width", "flange_thickness"):
            setattr(self, name, _v.non_negative(name, getattr(self, name)))
        if st == "flatbar":
            # A flat-bar has no flange.
            self.flange_width = 0.0
            self.flange_thickness = 0.0


@dataclass
class StiffenedPanelGeometry:
    """One stiffened panel: a plate field plus a single longitudinal stiffener.

    The plate width carried by one stiffener equals ``stiffener.spacing``.

    ``torsional_restraint_spacing`` is the distance between points where the
    stiffener is restrained against torsion (tripping brackets / transverse
    members), L_T in DNV-RP-C201. If not given it defaults to ``plate_length``.
    """

    plate_length: float      # span between transverse frames, L (mm)
    plate_thickness: float   # t_p (mm)
    stiffener: StiffenerGeometry
    torsional_restraint_spacing: Optional[float] = None  # L_T (mm)

    def __post_init__(self):
        if self.torsional_restraint_spacing is None:
            self.torsional_restraint_spacing = self.plate_length
        for name in ("plate_length", "plate_thickness", "torsional_restraint_spacing"):
            setattr(self, name, _v.positive(name, getattr(self, name)))


@dataclass
class PanelBucklingResult:
    """Result of a stiffened-panel buckling check."""

    governing_mode: str
    utilization: float
    plate_utilization: float
    stiffener_utilization: float   # torsional (tripping) utilisation
    column_utilization: float
    critical_stress: float   # MPa (governing mode)
    passes: bool
    details: Dict = field(default_factory=dict)
    code_reference: str = ""   # governing code, e.g. "DNV-RP-C201 (2010)"
    # Applied inputs accepted but not evaluated by a mode, e.g. ("sigma_y",)
    # from the plate-field check, which has no biaxial interaction (#6739).
    not_evaluated: Tuple[str, ...] = ()


@dataclass
class StiffenerInteractionResult:
    """DNV-RP-C201 Sec. 7.7.1 result (stiffener with effective plate)."""

    utilization: float
    # min(Nks,Rd, Nkp,Rd) / (As + s t): design axial resistance as a stress
    # on the full loaded area, the same basis as sigma_x (Eq. 7.1).
    critical_stress: float
    passes: bool
    details: Dict = field(default_factory=dict)


class StiffenedPanelBucklingAnalyzer:
    """Stiffened-panel buckling analyzer per DNV-RP-C201.

    See the module docstring for the validation table and modelling
    assumptions.
    """

    def __init__(self, material: MaterialProperties):
        self.material = material
        self.plate_analyzer = PlateBucklingAnalyzer(material)
        self.column_analyzer = ColumnBucklingAnalyzer(material)

    # ------------------------------------------------------------------
    # Helpers
    # ------------------------------------------------------------------
    @staticmethod
    def _von_mises(sigma_x: float, sigma_y: float, tau: float) -> float:
        """Plane-stress von Mises equivalent stress (MPa)."""
        return math.sqrt(
            sigma_x ** 2 + sigma_y ** 2 - sigma_x * sigma_y + 3.0 * tau ** 2
        )

    def plate_elastic_reference(self, panel: StiffenedPanelGeometry) -> Dict:
        """DNV-RP-C201 plate-field elastic buckling reference stresses (MPa).

        f_Epx = 3.62 E (t/s)^2, f_Epy = 0.9 E (t/s)^2, f_Ept = 5.0 E (t/s)^2.
        """
        E = self.material.youngs_modulus
        t = panel.plate_thickness
        s = panel.stiffener.spacing
        base = E * (t / s) ** 2
        return {
            "fEpx": 3.62 * base,
            "fEpy": 0.9 * base,
            "fEpt": 5.0 * base,
        }

    # ------------------------------------------------------------------
    # Effective combined section (plate + stiffener)
    # ------------------------------------------------------------------
    def effective_section(
        self, panel: StiffenedPanelGeometry, plate_width: Optional[float] = None
    ) -> Dict:
        """Combined plate + stiffener section properties.

        The plate flange is ``plate_width`` (default: the full stiffener
        spacing, as DNV-RP-C201 Sec. 7.2 uses for Is). The Sec. 7.7 check
        passes the Sec. 7.3 effective width se.

        Reference axis: plate mid-thickness, with positive ``y`` pointing from
        the plate toward the stiffener. Returns a dict with component areas,
        neutral-axis position (mm from plate mid-thickness *and* from the plate
        outer face), second moment of area ``I`` about the neutral axis
        (mm^4), and radius of gyration ``r`` (mm).
        """
        st = panel.stiffener
        t_p = panel.plate_thickness
        s = st.spacing if plate_width is None else plate_width

        # --- Component areas (mm^2) ---
        a_plate = s * t_p
        a_web = st.web_height * st.web_thickness
        a_flange = st.flange_width * st.flange_thickness
        a_total = a_plate + a_web + a_flange

        # --- Component centroids, y from plate mid-thickness (mm) ---
        y_plate = 0.0
        y_web = t_p / 2.0 + st.web_height / 2.0
        y_flange = t_p / 2.0 + st.web_height + st.flange_thickness / 2.0

        # --- Neutral axis (mm from plate mid-thickness) ---
        y_na = (a_plate * y_plate + a_web * y_web + a_flange * y_flange) / a_total

        # --- Own (centroidal) second moments (mm^4) ---
        i_plate_own = s * t_p ** 3 / 12.0
        i_web_own = st.web_thickness * st.web_height ** 3 / 12.0
        i_flange_own = (
            st.flange_width * st.flange_thickness ** 3 / 12.0
            if a_flange > 0
            else 0.0
        )

        # --- Parallel-axis transfer to the neutral axis (consistent NA) ---
        i_na = (
            i_plate_own + a_plate * (y_plate - y_na) ** 2
            + i_web_own + a_web * (y_web - y_na) ** 2
            + i_flange_own + a_flange * (y_flange - y_na) ** 2
        )

        r = (i_na / a_total) ** 0.5 if a_total > 0 else 0.0

        return {
            "area_plate": a_plate,
            "area_web": a_web,
            "area_flange": a_flange,
            "area_total": a_total,
            "neutral_axis": y_na,                 # mm from plate mid-thickness
            "neutral_axis_outer": y_na + t_p / 2.0,  # mm from plate outer face
            "I": i_na,                            # mm^4 about NA
            "r": r,                               # mm
            "effective_plate_width": s,
            # Distance from the neutral axis to the stiffener outer fibre
            # (flange outer face; web tip for a flat bar).
            "z_stiffener_outer": (
                t_p / 2.0 + st.web_height + st.flange_thickness - y_na
            ),
        }

    # ------------------------------------------------------------------
    # Overall column buckling of the plate-stiffener combination
    # ------------------------------------------------------------------
    def column_buckling(
        self,
        panel: StiffenedPanelGeometry,
        sigma_x: float,
        gamma_m: float = 1.15,
    ):
        """Treat the plate+stiffener as a built-up column of length
        ``plate_length`` carrying a uniform axial stress ``sigma_x`` (MPa,
        positive = compression).

        Effective length L_eff = plate_length (pinned ends, factor 1.0).
        Built-up welded section -> EC3 buckling curve "c".
        """
        sec = self.effective_section(panel)
        axial_force = sigma_x * sec["area_total"]  # N (MPa * mm^2)
        return self.column_analyzer.check_column_buckling(
            axial_force=axial_force,
            area=sec["area_total"],
            I_min=sec["I"],
            L_eff=panel.plate_length,
            buckling_curve="c",
            gamma_m=gamma_m,
        )

    # ------------------------------------------------------------------
    # Plate-field buckling between stiffeners
    # ------------------------------------------------------------------
    def plate_induced(
        self,
        panel: StiffenedPanelGeometry,
        sigma_x: float,
        sigma_y: float = 0.0,
        tau: float = 0.0,
        gamma_m: float = 1.15,
    ):
        """Buckling of the plate field spanning between stiffeners.

        The plate field has length = ``plate_length`` (between transverse
        frames) and width = stiffener spacing.
        """
        plate = PlateGeometry(
            length=panel.plate_length,
            width=panel.stiffener.spacing,
            thickness=panel.plate_thickness,
        )
        return self.plate_analyzer.check_plate_buckling(
            plate, sigma_x, sigma_y=sigma_y, tau=tau, gamma_m=gamma_m
        )

    # ------------------------------------------------------------------
    # Stiffener torsional (tripping) buckling -- DNV-RP-C201 Sec. 7.5.2
    # ------------------------------------------------------------------
    def torsional_buckling(
        self,
        panel: StiffenedPanelGeometry,
        sigma_x: float,
        sigma_y: float = 0.0,
        tau: float = 0.0,
        gamma_m: float = 1.15,
        torsional_length: Optional[float] = None,
        beta: Optional[float] = None,
    ) -> Dict:
        """Lateral-torsional (tripping) buckling of the stiffener.

        ``torsional_length`` overrides l_T (default: the panel's tripping
        bracket spacing). ``beta`` overrides the Eq. 7.35 restraint
        coefficient; Sec. 7.5.2 gives beta = 1.0, with Eq. 7.35 as an
        alternative for stocky plates.

        Implements the DNV-RP-C201 Sec. 7.5.2 closed form, including the
        plate rotational-restraint coefficient ``beta`` derived from the
        applied-stress interaction. Validated against the 0119-015 worked
        example (fET=441.66 MPa, lambda_T=0.729, fT=215.61 MPa).

        Stresses are compression positive. Eq. 7.35 raises each stress ratio
        to the non-integer power c = 2 - s/l, so (#6942): the shear term uses
        |tau| (the shear sign does not change buckling), and when sigma_x or
        sigma_y is tensile beta = 1.0, the Sec. 7.5.2 value and the minimum
        of (3C + 0.2) / (C + 0.2) over C >= 0, so fET is not raised above the
        Eq. 7.35 value. When the stiffener spacing exceeds the plate span
        (s > l, outside the Eq. 7.35 restraint model, c <= 1) beta = 1.0 is
        also used; that application is **assumed**, because the clause that
        would establish it is not held. ``beta_basis`` records which rule set
        beta.

        Accepted inputs: ``sigma_x``, ``sigma_y`` and ``tau`` real and
        finite; ``gamma_m``, and ``torsional_length`` and ``beta`` when
        given, real, finite and > 0. Bool, None, NaN, infinity, complex,
        text, masked, datetime and timedelta values are refused.

        Returns a dict with ``fET`` (elastic torsional buckling stress),
        ``lambda_T`` (torsional slenderness), ``fT`` (characteristic torsional
        buckling resistance), ``beta``, ``beta_basis`` and ``utilization``
        (= sigma_x / (fT/gamma_m), floored at 0).
        """
        sigma_x = _v.finite("sigma_x", sigma_x)
        sigma_y = _v.finite("sigma_y", sigma_y)
        tau = _v.finite("tau", tau)
        gamma_m = _require_gamma_m(gamma_m)
        if torsional_length is not None:
            torsional_length = _v.positive("torsional_length", torsional_length)
        if beta is not None:
            beta = _v.positive("beta", beta)
        st = panel.stiffener
        t_p = panel.plate_thickness
        s = st.spacing
        E = self.material.youngs_modulus
        nu = self.material.poissons_ratio
        fy = self.material.yield_strength
        G = E / (2.0 * (1.0 + nu))

        h_w, t_w = st.web_height, st.web_thickness
        b_f, t_f = st.flange_width, st.flange_thickness
        A_w = h_w * t_w
        A_f = b_f * t_f
        L_t = (
            panel.torsional_restraint_spacing
            if torsional_length is None
            else torsional_length
        )

        # Flange moment of inertia about the web line (DNV warping term, I_z).
        I_z = t_f * b_f ** 3 / 12.0

        # --- Plate rotational-restraint coefficient beta (DNV-RP-C201) ---
        ref = self.plate_elastic_reference(panel)
        sigma_j = self._von_mises(sigma_x, sigma_y, tau)
        if beta is not None:
            beta_basis = "caller"
        elif s > panel.plate_length:
            # Outside the plate restraint model (c can be zero or negative).
            beta = 1.0
            # beta = 1.0 is the lowest value of (3C + 0.2)/(C + 0.2) over
            # C >= 0, so fET is not raised. Applying it to s > l is assumed:
            # the DNV-RP-C201 clause that covers this case is not held.
            beta_basis = (
                "spacing exceeds span: beta = 1.0 assumed (lower bound of Eq. 7.35; "
                "DNV-RP-C201 clause for s > l not established)"
            )
        elif sigma_j <= 0:
            beta = 1.0  # no in-plane stress -> no plate restraint reduction
            beta_basis = "no stress: beta = 1.0"
        elif sigma_x < 0 or sigma_y < 0:
            # #6942: a negative ratio to the power c is complex.
            beta = 1.0
            beta_basis = "tension: Sec. 7.5.2 beta = 1.0"
        else:
            beta_basis = "Eq. 7.35"
            c = 2.0 - s / panel.plate_length
            interaction = (
                (sigma_x / ref["fEpx"]) ** c
                + (sigma_y / ref["fEpy"]) ** c
                + (abs(tau) / ref["fEpt"]) ** c
            ) ** (1.0 / c)
            lambda_e = fy / sigma_j * interaction
            fe_p = fy / math.sqrt(1.0 + lambda_e ** 2)
            x3 = sigma_j / fe_p
            restraint = max(0.0, 1.0 - x3)
            C = (h_w / s) * (t_p / t_w) ** 3 * math.sqrt(restraint)
            beta = (3.0 * C + 0.2) / (C + 0.2)

        # --- Elastic torsional buckling stress fET ---
        if A_f > 0:
            term1 = (
                (A_w + (t_f / t_w) ** 2 * A_f) / (A_w + 3.0 * A_f)
                * beta * G * (t_w / h_w) ** 2
            )
            term2 = math.pi ** 2 * E * I_z / ((A_w / 3.0 + A_f) * L_t ** 2)
        else:
            # Flat bar, DNV-RP-C201 Eq. (7.34) (October 2002, amended October
            # 2008, p. 19, checked on the page image):
            # fET = [beta + 2 (h_w / l_T)^2] G (t_w / h_w)^2. Before this change
            # the 2 (h_w / l_T)^2 term was omitted.
            term1 = (beta + 2.0 * (h_w / L_t) ** 2) * G * (t_w / h_w) ** 2
            term2 = 0.0
        fET = term1 + term2

        # --- Reduction (DNV column-type curve for torsional buckling) ---
        lambda_T = math.sqrt(fy / fET) if fET > 0 else float("inf")
        if lambda_T > 0.6:
            mu = 0.35 * (lambda_T - 0.6)
            fT = (
                (1.0 + mu + lambda_T ** 2
                 - math.sqrt((1.0 + mu + lambda_T ** 2) ** 2 - 4.0 * lambda_T ** 2))
                / (2.0 * lambda_T ** 2)
            ) * fy
        else:
            fT = fy

        util = sigma_x / (fT / gamma_m) if fT > 0 else float("inf")
        return {
            "fET": fET,
            "lambda_T": lambda_T,
            "fT": fT,
            "beta": beta,
            "beta_basis": beta_basis,
            "utilization": max(0.0, util),
        }

    # ------------------------------------------------------------------
    # Continuous stiffener with plate -- DNV-RP-C201 (October 2010) Sec. 7
    # ------------------------------------------------------------------
    @staticmethod
    def _column_strength(fr: float, fE: float, z: float, i_e: float) -> Dict:
        """Characteristic buckling strength fk, Eq. 7.21 to 7.26."""
        lam = math.sqrt(fr / fE)
        mu = (0.34 + 0.08 * z / i_e) * (lam - 0.2)
        if lam <= 0.2:
            fk = fr
        else:
            a = 1.0 + mu + lam ** 2
            fk = fr * (a - math.sqrt(a ** 2 - 4.0 * lam ** 2)) / (2.0 * lam ** 2)
        return {"lambda": lam, "mu": mu, "fr": fr, "fk": fk}

    def stiffener_interaction(
        self,
        panel: StiffenedPanelGeometry,
        sigma_x: float,
        lateral_pressure: float = 0.0,
        pressure_side: str = "plate",
        tau: float = 0.0,
        gamma_m: float = 1.15,
        z_star: float = 0.0,
    ) -> "StiffenerInteractionResult":
        """Continuous stiffener beam-column check, DNV-RP-C201 (October 2010).

        - Eq. 7.1: NSd = sigma_x (As + s t), no tension field (Eq. 7.3).
        - Eq. 7.8: q = pSd s (p0 = 0: sigma_y is not part of this check).
        - Eq. 7.13 to 7.15: se = Cxs s (Cys = 1 with sigma_y = 0).
        - Eq. 7.21 to 7.26: fk, plate side (zp) and stiffener side (zt).
        - Eq. 7.27 to 7.32: fT with beta = 1.0 (Sec. 7.5.2).
        - Eq. 7.45 to 7.49, 7.58: u = (tau/tauRd)^2.
        - Eq. 7.50 to 7.57 with M1 = q l^2/12, M2 = q l^2/24 (equal spans).
        - Eq. 7.65 to 7.75: resistances, NE, lk.

        Stresses and pressure in MPa (pressure in N/mm^2), lengths in mm.
        ``sigma_x`` and ``lateral_pressure`` are design values. zp is taken
        from the neutral axis to the plate mid-thickness and zt to the
        stiffener outer fibre; Fig. 7-3 is not legible in the held text.
        """
        tau = _v.finite("tau", tau)
        z_star = _v.finite("z_star", z_star)
        if pressure_side not in ("plate", "stiffener"):
            raise ValueError("pressure_side must be 'plate' or 'stiffener'")
        for name, value in (("sigma_x", sigma_x), ("lateral_pressure", lateral_pressure)):
            if not math.isfinite(value) or value < 0.0:
                raise ValueError(f"{name} must be finite and >= 0 (design value)")
        st = panel.stiffener
        E = self.material.youngs_modulus
        fy = self.material.yield_strength
        t = panel.plate_thickness
        s = st.spacing
        l = panel.plate_length
        if s > l:
            raise ValueError("DNV-RP-C201 Sec. 7 stiffened plate rules need s <= l")

        # Eq. 7.13 to 7.15 -- effective width (sigma_y = 0, so Cys = 1)
        lam_p = 0.525 * (s / t) * math.sqrt(fy / E)
        c_xs = (lam_p - 0.22) / lam_p ** 2 if lam_p > 0.673 else 1.0
        s_e = c_xs * s
        full = self.effective_section(panel)
        eff = self.effective_section(panel, plate_width=s_e)
        A_s = full["area_web"] + full["area_flange"]
        A_e = eff["area_total"]
        I_e = eff["I"]
        i_e = math.sqrt(I_e / A_e)
        z_p = eff["neutral_axis"]            # NA to plate mid-thickness
        z_t = eff["z_stiffener_outer"]       # NA to stiffener outer fibre
        W_ep = I_e / z_p
        W_es = I_e / z_t

        # Eq. 7.1 and 7.8
        N_sd = sigma_x * (A_s + s * t)
        q_sd = lateral_pressure * s

        # Eq. 7.74, 7.75 -- buckling length of a continuous stiffener
        W = min(W_ep, W_es)
        p_f = 12.0 * W * fy / (gamma_m * s * l ** 2)
        l_k = l * (1.0 - 0.5 * lateral_pressure / p_f)
        if l_k <= 0.0:
            raise ValueError(
                f"pSd = {lateral_pressure:.4f} MPa >= 2 pf = {2 * p_f:.4f} MPa: "
                "Eq. 7.74 gives no positive buckling length"
            )

        # Eq. 7.24, 7.72
        f_E = math.pi ** 2 * E * (i_e / l_k) ** 2
        N_E = math.pi ** 2 * E * A_e / (l_k / i_e) ** 2

        # Torsional buckling stress fT, beta = 1.0 (Sec. 7.5.2)
        def f_r_stiffener(l_t: float) -> Dict:
            tors = self.torsional_buckling(
                panel, sigma_x, gamma_m=gamma_m, torsional_length=l_t, beta=1.0
            )
            fr = tors["fT"] if tors["lambda_T"] > 0.6 else fy
            return {"fr": fr, "lambda_T": tors["lambda_T"], "l_T": l_t}

        l_bracket = panel.torsional_restraint_spacing
        fr_ks = f_r_stiffener(l_bracket)
        fr_s1 = f_r_stiffener(min(0.4 * l, l_bracket))
        fr_s2 = f_r_stiffener(min(0.8 * l, l_bracket))

        ks = self._column_strength(fr_ks["fr"], f_E, z_t, i_e)   # Eq. 7.26
        kp = self._column_strength(fy, f_E, z_p, i_e)            # Eq. 7.25

        # Eq. 7.65 to 7.71
        N_Rd = A_e * fy / gamma_m
        N_ks = A_e * ks["fk"] / gamma_m
        N_kp = A_e * kp["fk"] / gamma_m
        M_s1 = W_es * fr_s1["fr"] / gamma_m
        M_s2 = W_es * fr_s2["fr"] / gamma_m
        M_st = W_es * fy / gamma_m
        M_p = W_ep * fy / gamma_m

        # Eq. 7.45 to 7.49, 7.6, 7.7 and 7.58 (no tension field action)
        k_l = 5.34 + 4.0 * (s / l) ** 2
        tau_crl = k_l * 0.904 * E * (t / s) ** 2
        I_p = t ** 3 * s / 10.9
        I_s = full["I"]
        tau_crs = 36.0 * E / (s * t * l ** 2) * (I_p * I_s ** 3) ** 0.25
        tau_rd = min(fy / math.sqrt(3.0), tau_crl, tau_crs) / gamma_m
        u = (tau / tau_rd) ** 2

        # Design axial resistance as a stress on the full loaded area
        # (As + s t), the basis of sigma_x in Eq. 7.1: with no lateral load
        # Eq. 7.50 to 7.57 reach unity at NSd = min(Nks,Rd, Nkp,Rd).
        critical = min(N_ks, N_kp) / (A_s + s * t)
        if N_sd >= N_E:
            # The 1/(1 - NSd/NE) amplification of Eq. 7.50 to 7.57 is not
            # defined at or above the Euler load: report a failed check, with
            # the same resistance as below it.
            return StiffenerInteractionResult(
                utilization=float("inf"),
                critical_stress=critical,
                passes=False,
                details={
                    "standard": "DNV-RP-C201, October 2010, Sec. 7.7.1",
                    "reason": "NSd >= NE (Eq. 7.72): beyond elastic buckling",
                    "N_Sd": N_sd, "N_E": N_E, "l_k": l_k, "s_e": s_e,
                    "N_ks_Rd": N_ks, "N_kp_Rd": N_kp,
                },
            )
        amp = 1.0 - N_sd / N_E
        M1 = q_sd * l ** 2 / 12.0
        M2 = q_sd * l ** 2 / 24.0
        Nz = N_sd * z_star
        two_n = 2.0 * N_sd / N_Rd
        if pressure_side == "plate":
            eqs = {
                "7.50": N_sd / N_ks + (M1 - Nz) / (M_s1 * amp) + u,
                "7.51": N_sd / N_kp - two_n + (M1 - Nz) / (M_p * amp) + u,
                "7.52": N_sd / N_ks - two_n + (M2 + Nz) / (M_st * amp) + u,
                "7.53": N_sd / N_kp + (M2 + Nz) / (M_p * amp) + u,
            }
        else:
            eqs = {
                "7.54": N_sd / N_ks - two_n + (M1 + Nz) / (M_st * amp) + u,
                "7.55": N_sd / N_kp + (M1 + Nz) / (M_p * amp) + u,
                "7.56": N_sd / N_ks + (M2 - Nz) / (M_s2 * amp) + u,
                "7.57": N_sd / N_kp - two_n + (M2 - Nz) / (M_p * amp) + u,
            }
        governing_eq = max(eqs, key=eqs.get)
        utilization = max(0.0, eqs[governing_eq])
        details = {
            "standard": "DNV-RP-C201, October 2010, Sec. 7.7.1",
            "equations": eqs,
            "governing_equation": governing_eq,
            "lambda_p": lam_p, "C_xs": c_xs, "s_e": s_e,
            "A_e": A_e, "I_e": I_e, "i_e": i_e, "z_p": z_p, "z_t": z_t,
            "W_ep": W_ep, "W_es": W_es, "N_Sd": N_sd, "q_Sd": q_sd,
            "p_f": p_f, "l_k": l_k, "f_E": f_E, "N_E": N_E,
            "stiffener_side": ks, "plate_side": kp,
            "fr_Ms1": fr_s1, "fr_Ms2": fr_s2, "fr_Nks": fr_ks,
            "N_Rd": N_Rd, "N_ks_Rd": N_ks, "N_kp_Rd": N_kp,
            "M_s1_Rd": M_s1, "M_s2_Rd": M_s2, "M_st_Rd": M_st, "M_p_Rd": M_p,
            "M1_Sd": M1, "M2_Sd": M2, "tau_Rd": tau_rd, "u": u,
            "z_star": z_star, "pressure_side": pressure_side,
        }
        return StiffenerInteractionResult(
            utilization=utilization,
            critical_stress=critical,
            passes=within_limit(utilization, 1.0),
            details=details,
        )

    # ------------------------------------------------------------------
    # Top-level panel check
    # ------------------------------------------------------------------
    def check_panel(
        self,
        panel: StiffenedPanelGeometry,
        sigma_x: float,
        sigma_y: float = 0.0,
        tau: float = 0.0,
        gamma_m: float = 1.15,
        lateral_pressure: float = 0.0,
        pressure_side: str = "plate",
        z_star: float = 0.0,
        sigma_y_carried_by_girder: bool = False,
    ) -> PanelBucklingResult:
        """Run plate-field, stiffener beam-column and stiffener-torsional
        buckling checks and report the governing (most-utilised) mode.

        The ``column`` mode is the DNV-RP-C201 (October 2010) Sec. 7.7.1
        continuous-stiffener check (:meth:`stiffener_interaction`): Sec. 7.3
        effective width, Sec. 7.5 column strength and the lateral pressure
        ``lateral_pressure`` (design value, MPa) on ``pressure_side``.

        A transverse stress sigma_y enters Sec. 7.7 through Cys (Eq. 7.16)
        and p0 (Eq. 7.9 to 7.12), which are not implemented. A nonzero
        ``sigma_y`` is therefore refused unless ``sigma_y_carried_by_girder``
        states that the stiffener is checked neglecting sigma_y (Sec. 7.1,
        method 2 of Sec. 8.4). Sniped stiffeners (Sec. 7.7.2) are not covered.

        The plate-field check has no biaxial interaction, so with the girder
        flag a nonzero ``sigma_y`` is listed in ``not_evaluated`` (and
        ``details["not_evaluated"]``) as ``("sigma_y",)``; plate buckling
        under that load is not established (#6739). No utilisation changes.

        Accepted inputs: ``sigma_x``, ``sigma_y``, ``tau`` and ``z_star`` real
        and finite; ``lateral_pressure`` real, finite and >= 0;
        ``sigma_y_carried_by_girder`` a Python or NumPy bool. Bool, None,
        NaN, infinity, complex, text and masked values are refused for every
        numeric input.
        """
        sigma_x = _v.finite("sigma_x", sigma_x)
        sigma_y = _v.finite("sigma_y", sigma_y)
        tau = _v.finite("tau", tau)
        lateral_pressure = _v.non_negative("lateral_pressure", lateral_pressure)
        z_star = _v.finite("z_star", z_star)
        if not isinstance(sigma_y_carried_by_girder, (bool, np.bool_)):
            raise TypeError(
                "sigma_y_carried_by_girder must be a bool, got "
                f"{sigma_y_carried_by_girder!r}"
            )
        sigma_y_carried_by_girder = bool(sigma_y_carried_by_girder)
        # A negative gamma_m turned a failing column mode into a pass.
        _require_gamma_m(gamma_m)
        if sigma_y != 0.0 and not sigma_y_carried_by_girder:
            raise ValueError(
                "sigma_y != 0: DNV-RP-C201 Sec. 7.3 Cys (Eq. 7.16) and p0 "
                "(Eq. 7.9 to 7.12) are not implemented. Pass "
                "sigma_y_carried_by_girder=True to check the stiffener "
                "neglecting sigma_y (Sec. 7.1, method 2 of Sec. 8.4)."
            )
        plate_res = self.plate_induced(
            panel, sigma_x, sigma_y=sigma_y, tau=tau, gamma_m=gamma_m
        )
        col_res = self.stiffener_interaction(
            panel,
            max(0.0, sigma_x),
            lateral_pressure=lateral_pressure,
            pressure_side=pressure_side,
            tau=tau,
            gamma_m=gamma_m,
            z_star=z_star,
        )
        tors = self.torsional_buckling(
            panel, sigma_x, sigma_y=sigma_y, tau=tau, gamma_m=gamma_m
        )

        plate_util = plate_res.utilization
        col_util = col_res.utilization
        tors_util = tors["utilization"]

        modes = {
            "plate_induced": (plate_util, plate_res.critical_stress),
            "column": (col_util, col_res.critical_stress),
            "torsional": (tors_util, tors["fT"]),
        }
        governing_mode = max(modes, key=lambda m: modes[m][0])
        governing_util, critical_stress = modes[governing_mode]

        details = {
            "plate_result": plate_res,
            "column_result": col_res,
            "torsional": tors,
            "section": self.effective_section(panel),
            "preliminary": PRELIMINARY,
            "stiffener_tripping_modelled": True,
            "lateral_pressure": lateral_pressure,
            "pressure_side": pressure_side,
            "standard": "DNV-RP-C201",
            "not_evaluated": list(plate_res.not_evaluated),
        }

        return PanelBucklingResult(
            governing_mode=governing_mode,
            utilization=governing_util,
            plate_utilization=plate_util,
            stiffener_utilization=tors_util,
            column_utilization=col_util,
            critical_stress=critical_stress,
            passes=within_limit(governing_util, 1.0),
            details=details,
            code_reference=DNV_RP_C201.label,
            not_evaluated=tuple(plate_res.not_evaluated),
        )
