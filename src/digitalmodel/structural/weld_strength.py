# ABOUTME: Static weld capacity for one weld and load set: AWS D1.1 (ASD, LRFD)
# ABOUTME: and the EN 1993-1-8 directional method, with the clause of each number.
"""Fillet and partial-penetration (PJP) groove weld strength, code by code.

One weld geometry and one load set are checked against:

* AWS D1.1, allowable stress design (Table 2.3, clause 2.14.4);
* AWS D1.1, load and resistance factor design (Table 2.5);
* EN 1993-1-8, directional method (clause 4.5.3.2; 4.7.2 for PJP welds).

Units are mm, kN, kN m and MPa. Clause numbers are those of the editions the
coefficients were read from: AWS D1.1:2000 (the edition incorporated by
reference in US federal regulations) and EN 1993-1-8:2005. Later AWS editions
renumber the clauses, so the coefficients are marked "to verify" against them.

Load directions, for an attached plate standing on a base plate:

* ``parallel_kn`` acts along the weld axis;
* ``normal_kn`` acts perpendicular to the base plate (pulls the plate off);
* ``transverse_kn`` acts in the base plate, perpendicular to the weld axis.
  For a single fillet (``n_welds == 1``) its sign fixes the loaded throat:
  positive points from the attached plate towards the side the fillet is on.
  With the throat at 45 degrees this gives sigma_perp = (N - T)/sqrt(2) and
  tau_perp = (N + T)/sqrt(2) per unit length. For two fillets, one each side,
  both signs are checked and the worse governs;
* ``moment_knm`` bends the attached plate in its own plane. It adds
  6 M / (n L**2) to the normal force per unit length at the weld end
  (elastic line weld).

Scope limits: straight welds of constant size; fillets at a 90 degree joint;
no eccentricity other than ``moment_knm``; no lamellar tearing, block shear or
base-metal member check; no matching-filler check.
"""

from __future__ import annotations

import math
import numbers
from dataclasses import asdict, dataclass
from typing import Any, Literal, Mapping

import numpy as np

from digitalmodel.common import validate
from digitalmodel.fatigue.weld_code_data import positive_scalar

WeldType = Literal["fillet", "pjp_groove"]

AWS_EDITION = "AWS D1.1/D1.1M:2000"
EN_EDITION = "EN 1993-1-8:2005"


@dataclass(frozen=True)
class Coefficient:
    """A code value with its locator and how far it has been checked."""

    value: float
    reference: str
    status: str


_AWS_STATUS = f"checked against {AWS_EDITION}; to verify against the project edition"
_EN_STATUS = f"checked against {EN_EDITION}; to verify against the National Annex"


def _aws(value: float, reference: str) -> Coefficient:
    return Coefficient(value, f"{AWS_EDITION} {reference}", _AWS_STATUS)


#: Multipliers of F_EXX (filler) or F_y (base metal), and resistance factors.
AWS_COEFFICIENTS: Mapping[str, Coefficient] = {
    "asd_filler": _aws(0.30, "Table 2.3 (shear; PJP tension normal)"),
    "asd_filler_pjp_compression": _aws(0.50, "Table 2.3 (PJP, joint not bearing)"),
    "asd_base_normal": _aws(0.60, "Table 2.3 (PJP tension, compression)"),
    "asd_base_shear": _aws(0.40, "Table 2.3 (PJP shear)"),
    "lrfd_filler": _aws(0.60, "Table 2.5 (nominal strength)"),
    "lrfd_phi_shear": _aws(0.75, "Table 2.5 (fillet; PJP shear)"),
    "lrfd_phi_pjp_tension": _aws(0.80, "Table 2.5 (PJP tension, filler metal)"),
    "lrfd_phi_base": _aws(0.90, "Table 2.5 (PJP tension, compression)"),
    "directional_increase": _aws(0.50, "clause 2.14.4"),
    "directional_exponent": _aws(1.5, "clause 2.14.4"),
}

#: EN 1993-1-8 Table 4.1, correlation factor for fillet welds.
EN_BETA_W: Mapping[str, Coefficient] = {
    grade: Coefficient(value, f"{EN_EDITION} Table 4.1", _EN_STATUS)
    for grade, value in {
        "S235": 0.80, "S275": 0.85, "S355": 0.90, "S420": 1.00, "S460": 1.00,
    }.items()
}
EN_GAMMA_M2 = Coefficient(
    1.25, f"{EN_EDITION} Table 2.1, NOTE (recommended value)", _EN_STATUS
)


def _positive(value: float, name: str) -> None:
    positive_scalar(name, value)


@dataclass(frozen=True)
class WeldGeometry:
    """One weld, or ``n_welds`` equal parallel welds sharing the load.

    ``size_mm`` is the leg of an equal-leg fillet. For a PJP groove weld it is
    the effective weld size E, after any deduction the groove detail requires
    (AWS D1.1 Figure 3.3). No deduction is inferred here.
    """

    weld_type: WeldType
    size_mm: float
    length_mm: float
    n_welds: int = 1

    def __post_init__(self) -> None:
        if self.weld_type not in ("fillet", "pjp_groove"):
            raise ValueError("weld_type must be 'fillet' or 'pjp_groove'")
        _positive(self.size_mm, "size_mm")
        _positive(self.length_mm, "length_mm")
        n = self.n_welds
        if (
            isinstance(n, (bool, np.bool_, np.ndarray))
            or not isinstance(n, (numbers.Real, np.integer, np.floating))
            or n not in (1, 2)
        ):
            raise ValueError("n_welds must be 1 or 2")

    @property
    def throat_mm(self) -> float:
        """Effective throat: leg/sqrt(2) for a fillet, E for a PJP weld."""
        return self.size_mm / math.sqrt(2) if self.weld_type == "fillet" else self.size_mm


@dataclass(frozen=True)
class WeldLoads:
    """Loads on the whole joint. ``normal_kn`` < 0 is compression."""

    parallel_kn: float = 0.0
    normal_kn: float = 0.0
    transverse_kn: float = 0.0
    moment_knm: float = 0.0

    def __post_init__(self) -> None:
        values = (self.parallel_kn, self.normal_kn, self.transverse_kn, self.moment_knm)
        names = ("parallel_kn", "normal_kn", "transverse_kn", "moment_knm")
        for name, v in zip(names, values):
            if isinstance(v, np.ndarray):
                raise TypeError(f"{name} must be a real scalar, not an array")
            validate.finite(name, v)
        if not any(values):
            raise ValueError("at least one load must be non-zero")

    @property
    def resultant_kn(self) -> float:
        return math.hypot(self.parallel_kn, self.normal_kn, self.transverse_kn)


@dataclass(frozen=True)
class WeldCheck:
    """Result for one code. ``load_multiplier`` is the proportional factor on
    the supplied loads at which utilization reaches 1.0; ``capacity_kn`` is the
    matching resultant force (``None`` when a moment is present)."""

    method: str
    demand_mpa: float
    resistance_mpa: float
    utilization: float
    load_multiplier: float
    capacity_kn: float | None
    status: str
    governing: str
    references: tuple[str, ...]
    warnings: tuple[str, ...]
    details: Mapping[str, float]

    def to_dict(self) -> dict[str, Any]:
        return asdict(self)


def _line_loads(
    g: WeldGeometry, loads: WeldLoads, length: float, factor: float
) -> list[tuple[float, float, float]]:
    """(parallel, normal, transverse) in N/mm at both weld ends."""
    total = g.n_welds * length
    par = factor * loads.parallel_kn * 1e3 / total
    trans = factor * loads.transverse_kn * 1e3 / total
    axial = factor * loads.normal_kn * 1e3 / total
    bend = factor * abs(loads.moment_knm) * 1e6 * 6.0 / (g.n_welds * length**2)
    return [(par, axial + s * bend, trans) for s in ((1, -1) if bend else (1,))]


def _finish(
    method: str,
    parts: Mapping[str, tuple[float, float]],
    g: WeldGeometry,
    loads: WeldLoads,
    factor: float,
    refs: tuple[str, ...],
    warnings: list[str],
    details: Mapping[str, float],
) -> WeldCheck:
    name, (demand, resistance) = max(parts.items(), key=lambda p: p[1][0] / p[1][1])
    u = demand / resistance
    if not math.isfinite(u) or u <= 0:
        raise ValueError("derived utilization must be finite and > 0")
    if factor == 1.0 and method != "AWS D1.1 ASD":
        warnings.append("Load factor is 1.0: loads are taken as already factored.")
    return WeldCheck(
        method, demand, resistance, u, 1.0 / u,
        None if loads.moment_knm else factor * loads.resultant_kn / u,
        "PASS" if u <= 1.0 else "FAIL", name, refs, tuple(warnings), details,
    )


def _aws_geometry_warnings(g: WeldGeometry) -> list[str]:
    out = [
        "Minimum weld size by base-metal thickness is not checked (clause 5.14, "
        "Table 5.8 for fillets; clause 3.12.2.1, Table 3.4 for PJP)."
    ]
    if g.weld_type == "fillet" and g.length_mm < 4.0 * g.size_mm:
        out.append(
            "Fillet length is less than 4 x size: clause 2.4.2.3 limits the "
            "effective size to 25% of the length. The calculation applies that limit."
        )
    return out


def _aws_check(
    g: WeldGeometry,
    loads: WeldLoads,
    fexx_mpa: float,
    fy_base_mpa: float | None,
    *,
    lrfd: bool,
    directional_increase: bool,
    load_factor: float,
) -> WeldCheck:
    _positive(fexx_mpa, "fexx_mpa")
    _positive(load_factor, "load_factor")
    c = {k: v.value for k, v in AWS_COEFFICIENTS.items()}
    method = "AWS D1.1 LRFD" if lrfd else "AWS D1.1 ASD"
    table = "Table 2.5" if lrfd else "Table 2.3"
    warnings = _aws_geometry_warnings(g)
    lines = _line_loads(g, loads, g.length_mm, load_factor)
    if lrfd:
        warnings.append(
            "Table 2.5 is the tubular-connection table. The 2000 edition gives no "
            "LRFD column for nontubular welds: verify the resistance factors "
            "against the governing design specification."
        )

    if g.weld_type == "fillet":
        size = min(g.size_mm, 0.25 * g.length_mm)
        throat = size / math.sqrt(2)
        demand = max(math.hypot(*q) for q in lines) / throat
        resistance = (
            c["lrfd_phi_shear"] * c["lrfd_filler"] if lrfd else c["asd_filler"]
        ) * fexx_mpa
        refs = [f"{AWS_EDITION} clauses 2.4.1.2, 2.4.3 and {table}"]
        details = {"throat_mm": throat}
        if directional_increase:
            if loads.moment_knm:
                raise ValueError(
                    "directional_increase needs a load through the weld-group centre "
                    "of gravity (clause 2.14.4); moment_knm must be 0"
                )
            sin_theta = (
                math.hypot(loads.normal_kn, loads.transverse_kn) / loads.resultant_kn
            )
            k = 1.0 + c["directional_increase"] * sin_theta ** c["directional_exponent"]
            resistance *= k
            details["directional_factor"] = k
            refs.append(f"{AWS_EDITION} clause 2.14.4")
            warnings.append(
                "Directional increase applied: valid only for in-plane loading "
                "through the centre of gravity of a linear weld group."
            )
            if lrfd:
                warnings.append(
                    "Clause 2.14.4 states the increase for allowable stress; its use "
                    "in LRFD is to verify against the governing specification."
                )
        parts = {"shear on effective throat": (demand, resistance)}
        return _finish(method, parts, g, loads, load_factor, tuple(refs), warnings, details)

    if directional_increase:
        raise ValueError("directional_increase applies to fillet welds only")
    if fy_base_mpa is None:
        raise ValueError(f"fy_base_mpa is required for a PJP groove weld ({table})")
    _positive(fy_base_mpa, "fy_base_mpa")
    if lrfd:
        shear = c["lrfd_phi_shear"] * c["lrfd_filler"] * fexx_mpa
        tension = min(
            c["lrfd_phi_pjp_tension"] * c["lrfd_filler"] * fexx_mpa,
            c["lrfd_phi_base"] * fy_base_mpa,
        )
        compression = c["lrfd_phi_base"] * fy_base_mpa
        warnings.append("Table 2.5 gives no base-metal shear limit for PJP welds: not checked.")
    else:
        shear = min(c["asd_filler"] * fexx_mpa, c["asd_base_shear"] * fy_base_mpa)
        tension = min(c["asd_filler"] * fexx_mpa, c["asd_base_normal"] * fy_base_mpa)
        compression = min(
            c["asd_filler_pjp_compression"] * fexx_mpa, c["asd_base_normal"] * fy_base_mpa
        )
    warnings.append(
        "Normal and shear utilizations are combined as a root sum of squares. This is "
        "an engineering assumption: clause 2.23 refers combined stress to the "
        "general specification."
    )
    throat = g.throat_mm
    best: dict[str, float] = {}
    for par, normal, trans in lines:
        u_n = abs(normal) / throat / (tension if normal >= 0 else compression)
        u_v = math.hypot(par, trans) / throat / shear
        row = {
            "utilization": math.hypot(u_n, u_v), "normal_utilization": u_n,
            "shear_utilization": u_v, "normal_mpa": normal / throat,
            "shear_mpa": math.hypot(par, trans) / throat,
            "normal_resistance_mpa": tension if normal >= 0 else compression,
            "shear_resistance_mpa": shear,
        }
        if not best or row["utilization"] > best["utilization"]:
            best = row
    demand = math.hypot(best["normal_mpa"], best["shear_mpa"])
    if demand <= 0:
        raise ValueError("derived weld stress must be > 0")
    parts = {
        "combined normal and shear on effective area": (
            demand, demand / best["utilization"]
        )
    }
    refs_pjp = (f"{AWS_EDITION} clause 2.3.2 and {table}",)
    details = {"throat_mm": throat, **{k: v for k, v in best.items() if k != "utilization"}}
    return _finish(method, parts, g, loads, load_factor, refs_pjp, warnings, details)


def aws_d11_asd(
    geometry: WeldGeometry,
    loads: WeldLoads,
    fexx_mpa: float,
    fy_base_mpa: float | None = None,
    *,
    directional_increase: bool = False,
) -> WeldCheck:
    """AWS D1.1 allowable stress check under unfactored service loads."""
    return _aws_check(
        geometry, loads, fexx_mpa, fy_base_mpa, lrfd=False,
        directional_increase=directional_increase, load_factor=1.0,
    )


def aws_d11_lrfd(
    geometry: WeldGeometry,
    loads: WeldLoads,
    fexx_mpa: float,
    fy_base_mpa: float | None = None,
    *,
    directional_increase: bool = False,
    load_factor: float = 1.0,
) -> WeldCheck:
    """AWS D1.1 LRFD check under ``load_factor`` times the supplied loads."""
    return _aws_check(
        geometry, loads, fexx_mpa, fy_base_mpa, lrfd=True,
        directional_increase=directional_increase, load_factor=load_factor,
    )


def en1993_directional_stress_check(
    sigma_perp_mpa: float,
    tau_perp_mpa: float,
    tau_parallel_mpa: float,
    fu_mpa: float,
    beta_w: float,
    gamma_m2: float = EN_GAMMA_M2.value,
) -> dict[str, tuple[float, float]]:
    """Demand and limit of both criteria of EN 1993-1-8 expression (4.1)."""
    for name, value in (("fu_mpa", fu_mpa), ("beta_w", beta_w), ("gamma_m2", gamma_m2)):
        _positive(value, name)
    equivalent = math.sqrt(
        sigma_perp_mpa**2 + 3.0 * (tau_perp_mpa**2 + tau_parallel_mpa**2)
    )
    return {
        "equivalent stress, expression (4.1), first criterion": (
            equivalent, fu_mpa / (beta_w * gamma_m2)
        ),
        "sigma_perp, expression (4.1), second criterion": (
            abs(sigma_perp_mpa), 0.9 * fu_mpa / gamma_m2
        ),
    }


def en1993_directional(
    geometry: WeldGeometry,
    loads: WeldLoads,
    fu_mpa: float,
    steel_grade: str | None = None,
    *,
    beta_w: float | None = None,
    gamma_m2: float = EN_GAMMA_M2.value,
    deduct_end_craters: bool = True,
    load_factor: float = 1.0,
) -> WeldCheck:
    """EN 1993-1-8 clause 4.5.3.2 under ``load_factor`` times the loads.

    ``fu_mpa`` is the ultimate strength of the weaker part joined. ``beta_w``
    overrides the Table 4.1 value of ``steel_grade``. ``deduct_end_craters``
    takes l_eff = L - 2a (clause 4.5.1(1)); set it False only when the weld is
    full size over its whole length.
    """
    _positive(load_factor, "load_factor")
    if beta_w is None:
        if steel_grade is None:
            raise ValueError("give steel_grade (Table 4.1) or beta_w")
        key = steel_grade.upper().replace(" ", "")
        if key not in EN_BETA_W:
            raise ValueError(
                f"beta_w for '{steel_grade}' is not in Table 4.1 data "
                f"{sorted(EN_BETA_W)}; supply beta_w"
            )
        beta_w = EN_BETA_W[key].value
    a = geometry.throat_mm
    length = geometry.length_mm - (2.0 * a if deduct_end_craters else 0.0)
    minimum = max(30.0, 6.0 * a)
    if length < minimum:
        raise ValueError(
            f"effective length {length:.1f} mm is below {minimum:.1f} mm: "
            "EN 1993-1-8 clause 4.5.1(2) does not allow the weld to carry load"
        )
    if a < 3.0:
        raise ValueError("throat is below 3 mm: EN 1993-1-8 clause 4.5.2(2)")

    parts: dict[str, tuple[float, float]] = {}
    details: dict[str, float] = {}
    for par, normal, trans in _line_loads(geometry, loads, length, load_factor):
        if geometry.weld_type == "fillet":
            # 45 degree throat. A single fillet lies on the side that positive
            # transverse_kn points to (module docstring), so T > 0 opens the
            # throat in shear: sigma = (N - T)/sqrt(2), tau = (N + T)/sqrt(2).
            # The second fillet of a pair sees T with the opposite sign, so for
            # n_welds == 2 both signs are checked.
            signs = (1, -1) if geometry.n_welds == 2 else (1,)
            states = [
                ((normal - s * trans) / math.sqrt(2), (normal + s * trans) / math.sqrt(2))
                for s in signs
            ]
        else:
            states = [(normal, trans)]
        for sigma, tau in states:
            found = en1993_directional_stress_check(
                sigma / a, tau / a, par / a, fu_mpa, beta_w, gamma_m2
            )
            for name, (demand, limit) in found.items():
                if name not in parts or demand > parts[name][0]:
                    parts[name] = (demand, limit)
                    if name.startswith("equivalent"):
                        details = {
                            "sigma_perp_mpa": sigma / a, "tau_perp_mpa": tau / a,
                            "tau_parallel_mpa": par / a,
                        }
    details |= {"throat_mm": a, "effective_length_mm": length,
                "beta_w": beta_w, "gamma_m2": gamma_m2}
    warnings = [
        "gamma_M2 is a National Annex parameter; 1.25 is the recommended value.",
        "Long-joint reduction beta_Lw (clause 4.11) is not applied.",
    ]
    refs = (
        f"{EN_EDITION} clause 4.5.3.2(6), expression (4.1)",
        f"{EN_EDITION} clauses 4.5.1 and 4.5.2, Tables 2.1 and 4.1",
    )
    if geometry.weld_type == "pjp_groove":
        refs += (f"{EN_EDITION} clause 4.7.2",)
        warnings.append(
            "size_mm must not exceed the penetration consistently achieved (clause 4.7.2)."
        )
    return _finish(
        "EN 1993-1-8 directional", parts, geometry, loads, load_factor, refs, warnings, details
    )


def weld_strength(
    geometry: WeldGeometry,
    loads: WeldLoads,
    *,
    fexx_mpa: float,
    fu_base_mpa: float,
    fy_base_mpa: float | None = None,
    steel_grade: str | None = None,
    beta_w: float | None = None,
    gamma_m2: float = EN_GAMMA_M2.value,
    directional_increase: bool = False,
    deduct_end_craters: bool = True,
    lrfd_load_factor: float = 1.0,
    en_load_factor: float = 1.0,
) -> dict[str, WeldCheck]:
    """Check one weld and load set by all three methods.

    Give ``loads`` as service loads with the LRFD and EN load factors. The
    utilizations are comparable only when each load factor follows its code.
    """
    return {
        "aws_d11_asd": aws_d11_asd(
            geometry, loads, fexx_mpa, fy_base_mpa,
            directional_increase=directional_increase,
        ),
        "aws_d11_lrfd": aws_d11_lrfd(
            geometry, loads, fexx_mpa, fy_base_mpa,
            directional_increase=directional_increase, load_factor=lrfd_load_factor,
        ),
        "en1993_1_8": en1993_directional(
            geometry, loads, fu_base_mpa, steel_grade, beta_w=beta_w, gamma_m2=gamma_m2,
            deduct_end_craters=deduct_end_craters, load_factor=en_load_factor,
        ),
    }
