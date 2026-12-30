"""
Stress Concentration Factor (SCF) Library
==========================================

Parametric SCF equations for fatigue hotspot assessment of welded
steel structures, covering:

- **Tubular joints**: Efthymiou equations for T/Y, K, KT joints
  (DNV-RP-C203 Appendix B, ISO 19902 Annex A.16.5)
- **Plate connections**: butt welds, fillet welds, cruciform joints
  (DNV-RP-C203 Appendix D, IIW recommendations)
- **Common geometries**: shoulder fillet, circumferential groove

All equations return the SCF as a dimensionless multiplier applied to
the nominal stress range to obtain the hotspot stress range.

References
----------
- DNV-RP-C203 (October 2011), Appendix B (T/Y attribution assumed). Equivalence to
  the 2021 amendment is assumed. See also Appendix D (2021) for plates.
- Efthymiou (1988), Offshore Tubular Joints conference, Surrey
- ISO 19902:2020, Annex A.16.5
- IIW-2259-15, Section 3.3 — SCF for misalignment
"""

import math
from typing import Literal

from pydantic import BaseModel, ValidationInfo, field_validator

from digitalmodel.common import validate as _v

from ._scf_details import (
    PlateGeometry as PlateGeometry,
    scf_butt_weld_misalignment as scf_butt_weld_misalignment,
    scf_circumferential_groove as scf_circumferential_groove,
    scf_cruciform_joint as scf_cruciform_joint,
    scf_cruciform_joint_c203 as scf_cruciform_joint_c203,
    scf_fillet_weld_toe as scf_fillet_weld_toe,
    scf_shoulder_fillet as scf_shoulder_fillet,
)


# ---------------------------------------------------------------------------
# Pydantic input/output models
# ---------------------------------------------------------------------------

class TubularJointGeometry(BaseModel):
    """Geometry parameters for a tubular joint.

    Attributes
    ----------
    D : float  — chord outside diameter (mm)
    T : float  — chord wall thickness (mm)
    d : float  — brace outside diameter (mm)
    t : float  — brace wall thickness (mm)
    theta : float — brace-to-chord angle (degrees), default 90
    g : float  — gap between braces (mm), for K/KT joints, default 0
    L : float  — chord length between supports (mm), default 0 (auto)
    """
    D: float
    T: float
    d: float
    t: float
    theta: float = 90.0
    g: float = 0.0
    L: float = 0.0

    @field_validator("*", mode="before")
    @classmethod
    def _real_dimension(cls, value: object, info: ValidationInfo) -> float:
        """Reject text and booleans before float coercion can select a valid joint."""
        try:
            return _v.real(info.field_name, value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    @property
    def beta(self) -> float:
        """Brace-to-chord diameter ratio d/D."""
        return self.d / self.D

    @property
    def gamma(self) -> float:
        """Chord radius-to-thickness ratio D/(2T)."""
        return self.D / (2.0 * self.T)

    @property
    def tau(self) -> float:
        """Brace-to-chord thickness ratio t/T."""
        return self.t / self.T

    @property
    def alpha(self) -> float:
        """Chord length parameter 2L/D.  Uses 2.5*D if L not set."""
        L = self.L if self.L > 0 else 2.5 * self.D
        return 2.0 * L / self.D

    @property
    def zeta(self) -> float:
        """Gap parameter g/D for K-joints."""
        return self.g / self.D


class SCFResult(BaseModel):
    """Result of an SCF calculation.

    Attributes
    ----------
    scf_chord : float — SCF at the chord side, finite and positive
    scf_brace : float — SCF at the brace side, finite and positive
    governing : float — always recomputed as max(scf_chord, scf_brace); a
        supplied value must be a finite nonnegative real and is not kept
    method : str — description of the method used

    Both components are checked before the maximum, because ``max`` drops a
    NaN in its second argument and would return the other side alone.
    """
    scf_chord: float
    scf_brace: float
    governing: float = 0.0
    method: str = ""

    @field_validator("scf_chord", "scf_brace", mode="before")
    @classmethod
    def _positive_component(cls, value: object, info: ValidationInfo) -> float:
        try:
            return _v.positive(info.field_name, value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    @field_validator("governing", mode="before")
    @classmethod
    def _supplied_governing(cls, value: object, info: ValidationInfo) -> float:
        try:
            return _v.non_negative(info.field_name, value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    def model_post_init(self, __context: object) -> None:
        self.governing = max(self.scf_chord, self.scf_brace)


# ---------------------------------------------------------------------------
# Efthymiou SCF equations — T/Y joints
# ---------------------------------------------------------------------------

# The October 2011 edition and its Appendix B are confirmed; the exact
# equations and F1/F2/F3 were not re-checked against that edition's text,
# so the equation attribution is marked assumed (#4068).
_TY_SOURCE = (
    "DNV-RP-C203 (October 2011) App. B Table B-1, "
    "October 2011 equation attribution assumed, "
    "2021 equivalence assumed"
)


def _require_factor_inputs(
    beta: object, gamma: object, alpha: object,
) -> tuple[float, float, float]:
    """Enforce the T/Y validity box even for direct calls on long chords."""
    try:
        alpha = _v.in_range("alpha", alpha, *_EFTHYMIOU_VALIDITY["alpha"])
        return (
            _v.in_range("beta", beta, *_EFTHYMIOU_VALIDITY["beta"]),
            _v.in_range("gamma", gamma, *_EFTHYMIOU_VALIDITY["gamma"]),
            12.0 if _within_box(alpha, 12.0, 12.0) else alpha,
        )
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def short_chord_factor_f1(beta: float, gamma: float, alpha: float) -> float:
    """Efthymiou short-chord correction factor F1 (axial saddle terms).

    Attributed to DNV-RP-C203 (October 2011) Appendix B, Table B-1; the
    equation match to that edition and to 2021 is assumed (not re-checked).
    For short chords (``alpha < 12``) the brace-**axial** *saddle* SCFs — chord
    saddle (Eqn. 1) and brace saddle (Eqn. 3) — are reduced by F1 for
    **fixed chord ends**::

        F1 = 1 - (0.83*beta - 0.56*beta^2 - 0.02) * gamma^0.23
                 * exp(-0.21 * gamma^(-1.16) * alpha^2.5)

    For ``alpha >= 12`` (long chord) the saddle SCFs are not reduced and
    ``F1 = 1.0``. Crown terms (Eqns. 2, 4) are never reduced.

    Companion corrections are :func:`short_chord_factor_f2` (pinned axial)
    and :func:`short_chord_factor_f3` (out-of-plane bending).

    Parameters
    ----------
    beta : float  — brace/chord diameter ratio d/D in [0.2, 1].
    gamma : float — chord radius/thickness ratio D/(2T) in [8, 32].
    alpha : float — chord length parameter 2L/D in [4, 40].
    """
    beta, gamma, alpha = _require_factor_inputs(beta, gamma, alpha)
    if alpha >= 12.0:
        return 1.0
    return 1.0 - (0.83 * beta - 0.56 * beta**2 - 0.02) * gamma**0.23 * math.exp(
        -0.21 * gamma ** (-1.16) * alpha**2.5
    )


def short_chord_factor_f2(beta: float, gamma: float, alpha: float) -> float:
    """Axial saddle F2 for general/pinned chord-end fixity.

    Attributed to DNV-RP-C203 (October 2011) Appendix B, Table B-1, axial
    load, general fixity; the equation match to that edition and to 2021 is
    assumed (not re-checked). The short-chord factor is::

        F2 = 1 - (1.43*beta - 0.97*beta^2 - 0.03) * gamma^0.04
                 * exp(-0.71 * gamma^(-1.38) * alpha^2.5)

    The ratio limits of :func:`short_chord_factor_f1` apply. For ``alpha >= 12``,
    return exactly 1.0. F2 corrects both axial saddles, never the crowns.
    """
    beta, gamma, alpha = _require_factor_inputs(beta, gamma, alpha)
    if alpha >= 12.0:
        return 1.0
    return 1.0 - (1.43 * beta - 0.97 * beta**2 - 0.03) * gamma**0.04 * math.exp(
        -0.71 * gamma ** (-1.38) * alpha**2.5
    )


def short_chord_factor_f3(beta: float, gamma: float, alpha: float) -> float:
    """OPB saddle short-chord factor F3.

    Attributed to DNV-RP-C203 (October 2011) Appendix B, Table B-1,
    out-of-plane bending; the equation match to that edition and to 2021 is
    assumed (not re-checked). The short-chord factor is::

        F3 = 1 - 0.55*beta^1.8 * gamma^0.16
                 * exp(-0.49 * gamma^(-0.89) * alpha^1.8)

    The ratio limits of :func:`short_chord_factor_f1` apply. For ``alpha >= 12``,
    return exactly 1.0. IPB crown terms take no short-chord correction.
    """
    beta, gamma, alpha = _require_factor_inputs(beta, gamma, alpha)
    if alpha >= 12.0:
        return 1.0
    return 1.0 - 0.55 * beta**1.8 * gamma**0.16 * math.exp(
        -0.49 * gamma ** (-0.89) * alpha**1.8
    )


def _axial_base_terms(
    b: float, g: float, t: float, a: float, sin_th: float,
) -> tuple[float, float, float, float]:
    """Uncorrected fixed-end axial Eqns 1–4 (DNV-RP-C203 App. B Table B-1)."""
    # Published Efthymiou (1988) / DNV-RP-C203 App. B T/Y axial set.
    # Chord saddle:  gamma * tau^1.1 * (1.11 - 3(beta-0.52)^2) * sin(theta)^1.6
    scf_cs = g * t**1.1 * (1.11 - 3.0 * (b - 0.52) ** 2) * sin_th**1.6
    # Chord crown:   gamma^0.2 * tau * (2.65 + 5(beta-0.65)^2)
    #                + tau * beta * (0.25*alpha - 3) * sin(theta)
    scf_cc = (
        g**0.2 * t * (2.65 + 5.0 * (b - 0.65) ** 2) + t * b * (0.25 * a - 3.0) * sin_th
    )
    # Brace saddle:  1.3 + gamma * tau^0.52 * alpha^0.1
    #                * (0.187 - 1.25*beta^1.1*(beta-0.96)) * sin(theta)^(2.7 - 0.01*alpha)
    scf_bs = 1.3 + g * t**0.52 * a**0.1 * (
        0.187 - 1.25 * b**1.1 * (b - 0.96)
    ) * sin_th ** (2.7 - 0.01 * a)
    # Brace crown:   3 + gamma^1.2 * (0.12*exp(-4*beta) + 0.011*beta^2 - 0.045)
    #                + beta * tau * (0.1*alpha - 1.2)
    scf_bc = (
        3.0
        + g**1.2 * (0.12 * math.exp(-4.0 * b) + 0.011 * b**2 - 0.045)
        + b * t * (0.1 * a - 1.2)
    )
    return scf_cs, scf_cc, scf_bs, scf_bc


# Validity box of the Efthymiou equations, DNV-RP-C203 App. B (Tables B-1 to
# B-5): 0.2 <= beta <= 1.0, 0.2 <= tau <= 1.0, 8 <= gamma <= 32,
# 4 <= alpha <= 40, 20 deg <= theta <= 90 deg.  Same box as recorded in the
# efthymiou_ty_ipb docstring below.
_EFTHYMIOU_VALIDITY: dict[str, tuple[float, float]] = {
    "beta": (0.2, 1.0),
    "gamma": (8.0, 32.0),
    "tau": (0.2, 1.0),
    "alpha": (4.0, 40.0),
    "theta": (20.0, 90.0),
}


def _check_efthymiou_inputs(
    geom: TubularJointGeometry,
) -> tuple[float, float, float, float, float]:
    """Return ``(beta, gamma, tau, alpha, theta)`` of ``geom``, inside the box.

    Raise ValueError naming the input when ``geom`` is outside the box.

    Dimensions must be finite and positive (``L`` may be 0, meaning the
    ``2.5*D`` default). The non-dimensional parameters must then lie inside
    :data:`_EFTHYMIOU_VALIDITY`; outside it the equations are not established.
    The box implies ``d <= D``, ``t <= T`` and walls thinner than the radius.
    A non-real value assigned after construction (bool, ``numpy.bool_``,
    None, text, complex, date, timedelta, masked) raises ``TypeError``.

    A value accepted on the 1e-12 tolerance of :func:`_within_box` is
    returned snapped to its bound, so the equations never see a ratio a ulp
    outside the box: beta ``1.0000000000000002`` (d 1219.2 on D 48*25.4)
    would otherwise fail F1-F3 (``beta`` in (0, 1]) and ``sqrt(1 - beta^2)``
    of Eqn 5 (#7206 after-merge read). Use the returned values, not
    ``geom.beta`` and so on, in the equations.
    """
    if not isinstance(geom, TubularJointGeometry):
        raise ValueError("geom must be a TubularJointGeometry")

    for name in ("D", "T", "d", "t", "theta"):
        _v.positive(name, getattr(geom, name))
    _v.non_negative("L", geom.L)  # 0 selects 2.5*D
    checked = []
    for name, (lo, hi) in _EFTHYMIOU_VALIDITY.items():
        value = getattr(geom, name)
        if not _within_box(value, lo, hi):
            shown = f"{value:.4g}"
            if shown in (f"{lo:g}", f"{hi:g}"):  # just outside: show it all
                shown = repr(float(value))
            raise ValueError(
                f"{name}={shown} is outside the Efthymiou validity range "
                f"{lo:g} <= {name} <= {hi:g} (DNV-RP-C203 App. B)"
            )
        checked.append(min(max(float(value), lo), hi))  # snap to the bound
    beta, gamma, tau, alpha, theta = checked
    return beta, gamma, tau, alpha, theta


def _within_box(value: float, lo: float, hi: float) -> bool:
    """``lo <= value <= hi``, with a bound itself accepted to 1e-12 relative.

    The ratios are taken in floats, so a joint exactly on a decimal bound
    (t 12.7 on T 63.5 is tau 0.2) can come out one ulp outside it
    (0.19999999999999998). The box is inclusive, so such a value is on the
    bound, not outside it (#6834 after-merge read). NaN is never inside.
    """
    if lo <= value <= hi:
        return True
    return any(math.isclose(value, b, rel_tol=1e-12, abs_tol=0.0) for b in (lo, hi))


def efthymiou_ty_axial(
    geom: TubularJointGeometry,
    *,
    chord_ends: Literal["fixed", "pinned", "general"] = "fixed",
    fixity: float | None = None,
) -> SCFResult:
    """T/Y axial SCF, DNV-RP-C203 (October 2011) App. B Table B-1.

    The October 2011 equation attribution and 2021 equivalence are assumed.

    Validity range (DNV-RP-C203 App. B), enforced: ``0.2 <= beta <= 1.0``,
    ``0.2 <= tau <= 1.0``, ``8 <= gamma <= 32``, ``4 <= alpha <= 40``,
    ``20 <= theta <= 90`` deg, with ``beta=d/D``, ``tau=t/T``,
    ``gamma=D/(2T)``, ``alpha=2L/D``. Non-finite or non-positive dimensions,
    a negative ``L`` and any value outside the range raise ``ValueError``
    naming the input; a non-real value set later raises ``TypeError``.

    Worked case (pinned in ``tests/fatigue/test_scf_library.py``): D 1000,
    T 40, d 500, t 20 mm, theta 90 deg, L 10,000 mm, fixed ends gives chord
    SCF 6.466, brace SCF 6.655, governing 6.655 (alpha=20, so F1=1).

    Fixed ends use F1 on both saddles; pinned ends use F2 for ``alpha < 12``.
    Default ``L=2.5*D`` gives ``alpha=5``. Crowns are never factor-corrected.
    Pinned: the fixed-end saddle forms with F2, and the fixed-end crown forms
    uncorrected. This is the
    general-fixity set below at ``C = 0.5`` (``C1 = 0``, ``C2 = 0.25``,
    ``C3 = 0.1``), the lower end of the stated range. It is not an upper
    bound: a larger ``C`` raises both crowns, so the brace crown can govern
    at oblique angles. Use ``chord_ends="general"`` with the analysed ``C``.

    General fixity (``chord_ends="general"``, ``fixity=C``, ``0.5 <= C <=
    1.0``, typically 0.7), DNV-RP-C203 (October 2011) App. B Table B-1,
    Eqns 5, 6a, (3) and 7a, as recorded from the October 2011 text (match
    to that edition assumed, not re-checked)::

        chord saddle = [Eqn 1 + C1 (0.8 alpha - 6) tau beta^2
                        (1 - beta^2)^0.5 sin^2(2 theta)] * F2      (5)
        chord crown  = gamma^0.2 tau (2.65 + 5 (beta - 0.65)^2)
                       + tau beta (C2 alpha - 3) sin(theta)          (6a)
        brace saddle = Eqn 3 * F2
        brace crown  = 3 + gamma^1.2 (0.12 exp(-4 beta) + 0.011 beta^2
                       - 0.045) + beta tau (C3 alpha - 1.2)          (7a)

    with ``C1 = 2 (C - 0.5)``, ``C2 = C/2`` and ``C3 = C/5``. ``fixity`` is
    required for ``"general"`` and refused for the other two options.
    """
    if chord_ends not in ("fixed", "pinned", "general"):
        raise ValueError("chord_ends must be 'fixed', 'pinned' or 'general'")
    if chord_ends == "general":
        try:
            c_fix = _v.in_range("fixity", fixity, 0.5, 1.0)
        except TypeError as exc:  # None, bool, timedelta, text, complex ...
            raise ValueError(
                "fixity (chord end fixity parameter C) is required as a real "
                f"number for chord_ends='general', got {fixity!r}"
            ) from exc
        except ValueError as exc:  # NaN, inf or outside the range
            raise ValueError(
                f"fixity C={fixity!r} is outside 0.5 <= C <= 1.0 "
                "(DNV-RP-C203 App. B Table B-1)"
            ) from exc
    elif fixity is not None:
        raise ValueError(
            "fixity applies only to chord_ends='general'; "
            f"got chord_ends={chord_ends!r}"
        )
    b, g, t, a, theta = _check_efthymiou_inputs(geom)
    sin_th = math.sin(math.radians(theta))
    scf_cs, scf_cc, scf_bs, scf_bc = _axial_base_terms(b, g, t, a, sin_th)
    if chord_ends == "general":
        c1, c2, c3 = 2.0 * (c_fix - 0.5), c_fix / 2.0, c_fix / 5.0
        # Eqn 5: Eqn 1 plus the fixity term (F2 applied below).
        scf_cs += (
            c1 * (0.8 * a - 6.0) * t * b**2 * math.sqrt(1.0 - b**2)
            * math.sin(2.0 * math.radians(theta)) ** 2
        )
        # Eqn 6a: chord crown with C2 in place of 0.25.
        scf_cc = (
            g**0.2 * t * (2.65 + 5.0 * (b - 0.65) ** 2)
            + t * b * (c2 * a - 3.0) * sin_th
        )
        # Eqn 7a: brace crown with C3 in place of 0.1.
        scf_bc = (
            3.0
            + g**1.2 * (0.12 * math.exp(-4.0 * b) + 0.011 * b**2 - 0.045)
            + b * t * (c3 * a - 1.2)
        )
    factor = short_chord_factor_f1 if chord_ends == "fixed" else short_chord_factor_f2
    correction = factor(b, g, a)
    scf_cs *= correction
    scf_bs *= correction

    scf_chord = max(abs(scf_cs), abs(scf_cc), 1.0)
    scf_brace = max(abs(scf_bs), abs(scf_bc), 1.0)

    factor_name = "F1" if chord_ends == "fixed" else "F2"
    if chord_ends == "pinned":
        approximation = (
            "; fixed-end base approximation (general fixity C=0.5); "
            "upper bound not established"
        )
        eqns = factor_name
    elif chord_ends == "general":
        approximation = f", C={c_fix:g}"
        eqns = f"Eqns 5, 6a, 3, 7a, {factor_name}"
    else:
        approximation = ""
        eqns = factor_name
    return SCFResult(
        scf_chord=round(scf_chord, 3),
        scf_brace=round(scf_brace, 3),
        method=f"Efthymiou T/Y axial, {chord_ends} chord ends{approximation} "
        f"({_TY_SOURCE}, {eqns})",
    )


def efthymiou_ty_ipb(geom: TubularJointGeometry) -> SCFResult:
    """Efthymiou SCF for T/Y joint under in-plane bending.

    DNV-RP-C203 (October 2011) App. B, Table B-1, Eqns 8 and 9; Efthymiou (1988).
    The October 2011 equation attribution and 2021 equivalence are assumed.
    The model applies no short-chord correction to IPB crowns.

    Validity range of Tables B-1 to B-5, enforced as in
    :func:`efthymiou_ty_axial`: 0.2 ≤ β ≤ 1.0, 0.2 ≤ τ ≤ 1.0, 8 ≤ γ ≤ 32,
    4 ≤ α ≤ 40, 20° ≤ θ ≤ 90°. Non-finite or non-positive dimensions, a
    negative ``L`` and values outside the range raise ``ValueError`` naming
    the input; a non-real value assigned after construction raises
    ``TypeError`` (#6778). Booleans and numeric text are refused when the
    geometry is built. Eqns 8-9 do not use α, but α is still checked.

    Worked case: D 1000, T 50, d 500, t 25 mm, theta 90 deg gives chord
    1.838 and brace 2.249 (``tests/fatigue/test_scf_library.py``).
    """
    b, g, t, a, theta = _check_efthymiou_inputs(geom)
    th = math.radians(theta)
    sin_th = math.sin(th)

    # Chord crown
    scf_cc = 1.45 * b * t ** 0.85 * g ** (1.0 - 0.68 * b) * sin_th ** 0.7
    # Brace crown
    scf_bc = 1.0 + (
        0.65 * b * t ** 0.4 * g ** (1.09 - 0.77 * b) * sin_th ** (0.06 * g - 1.16)
    )

    scf_chord = max(abs(scf_cc), 1.0)
    scf_brace = max(abs(scf_bc), 1.0)

    return SCFResult(
        scf_chord=round(scf_chord, 3),
        scf_brace=round(scf_brace, 3),
        method="Efthymiou T/Y in-plane bending "
        f"({_TY_SOURCE}, Eqns 8-9)",
    )


def efthymiou_ty_opb(geom: TubularJointGeometry) -> SCFResult:
    """Efthymiou SCF for T/Y joint under out-of-plane bending.
    The October 2011 equation attribution is assumed.

    DNV-RP-C203 (October 2011) App. B, Table B-1, Eqns 10 and 11; Efthymiou
    (1988). The 2021 match is assumed.
    F3 reduces both saddles for ``alpha < 12``; ``alpha >= 12`` is
    unreduced. The brace saddle (Eqn 11) is a multiple of the chord saddle::

        chord saddle = gamma tau beta (1.7 - 1.05 beta^3) sin(theta)^1.6 * F3
        brace saddle = tau^-0.54 gamma^-0.05 (0.99 - 0.47 beta + 0.08 beta^4)
                       * chord saddle

    Worked case (``tests/fatigue/test_short_chord_factors.py``): D 1200,
    T 50, d 600, t 25 mm, theta 90 deg, L 7200 mm (alpha 12, F3 = 1) gives
    chord 4.706 and brace 4.593; the default L (alpha 5) gives 4.288 / 4.185.

    The validity range of :func:`efthymiou_ty_axial` is enforced: inputs
    outside it, non-finite or non-positive dimensions and a negative ``L``
    raise ``ValueError`` naming the input (#4068).
    """
    b, g, t, a, theta = _check_efthymiou_inputs(geom)
    th = math.radians(theta)
    sin_th = math.sin(th)

    scf_cs = g * t * b * (1.7 - 1.05 * b ** 3) * sin_th ** 1.6
    scf_cs *= short_chord_factor_f3(b, g, a)
    scf_bs = t ** -0.54 * g ** -0.05 * (0.99 - 0.47 * b + 0.08 * b ** 4) * scf_cs

    scf_chord = max(abs(scf_cs), 1.0)
    scf_brace = max(abs(scf_bs), 1.0)

    return SCFResult(
        scf_chord=round(scf_chord, 3),
        scf_brace=round(scf_brace, 3),
        method="Efthymiou T/Y out-of-plane bending "
        f"({_TY_SOURCE}, Eqns 10-11, F3)",
    )


# ---------------------------------------------------------------------------
# K-joint SCF
# ---------------------------------------------------------------------------

def efthymiou_k_axial(
    geom: TubularJointGeometry,
) -> SCFResult:
    """Efthymiou SCF for a gap K-joint under balanced axial load.

    DNV-RP-C203 (October 2011) App. B, Table B-3, Eqns 20 and 21; Efthymiou
    (1988). :class:`TubularJointGeometry` holds one brace, so both braces are
    taken as identical: the published ``(sinθmax/sinθmin)^0.30`` and
    ``(βmax/βmin)^0.30`` ratios are 1. Unequal braces give a higher SCF.
    Overlap joints (``g < 0``) need the extra Eqn 21 term and are rejected.
    """
    b, g, t, _, theta = _check_efthymiou_inputs(geom)
    if _v.finite("g", geom.g) < 0.0:
        raise ValueError("Overlap K-joints (g < 0) are not supported")
    z = geom.zeta
    th = math.radians(theta)
    sin_th = math.sin(th)

    # Chord (Eqn 20)
    scf_cs = (t ** 0.9 * g ** 0.5 * (0.67 - b ** 2 + 1.16 * b)
              * sin_th * (1.64 + 0.29 * b ** (-0.38) * math.atan(8.0 * z)))
    # Brace (Eqn 21, C = 0 for gap joints)
    scf_bs = 1.0 + scf_cs * (1.97 - 1.57 * b ** 0.25) * t ** -0.14 * sin_th ** 0.7

    scf_chord = max(abs(scf_cs), 1.0)
    scf_brace = max(abs(scf_bs), 1.0)

    return SCFResult(
        scf_chord=round(scf_chord, 3),
        scf_brace=round(scf_brace, 3),
        method="Efthymiou K-joint balanced axial, identical braces "
        "(DNV-RP-C203 App. B Table B-3, Eqns 20-21)",
    )
