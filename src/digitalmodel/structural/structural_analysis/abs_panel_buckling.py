"""American Bureau of Shipping (2024), Rules for Building and Classing Marine
Vessels, July, Part 3, Chapter 2, Appendix 4 (3-2-A4), sections 3, 5 and 9.1.

Use mm, MPa and net dimensions after 3-2-A4/3.3.3 Tables 1A/1B deductions,
except for the explicit as-built flange check. Supply working compression
from 3-2-A4/7.1. The limits below are for individual buckling modes.
"""

from dataclasses import dataclass
from math import isfinite, pi, sqrt

from digitalmodel.common.limits import within_limit

from .models import MaterialProperties, PlateGeometry
from .panel_buckling import (
    StiffenedPanelBucklingAnalyzer,
    StiffenedPanelGeometry,
    StiffenerGeometry,
)


@dataclass(frozen=True)
class BucklingStress:
    """Elastic, critical and allowable working stress in MPa at the given load."""

    elastic: float
    critical: float
    allowable: float


@dataclass(frozen=True)
class PlateBuckling:
    """Dimensionless compression and shear coefficients and mode stresses."""

    m: float
    kt: float
    compression: BucklingStress
    shear: BucklingStress


@dataclass(frozen=True)
class PanelBuckling:
    """One longitudinal and its attached plate. Half waves refer to torsion."""

    plate: PlateBuckling
    area_mm2: float
    inertia_mm4: float
    column: BucklingStress
    torsion: BucklingStress
    half_waves: int
    web: BucklingStress


def _positive(**values: float) -> None:
    for name, value in values.items():
        if not isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be positive and finite")


def _stresses(
    elastic: float, yield_stress: float, *, beta: float = 1.0
) -> BucklingStress:
    """ABS (2024) 3-2-A4/5.1, /5.3 and /9.1."""
    # 3-2-A4/5.1 (normal) and 3-2-A4/5.3 (shear)
    if elastic <= yield_stress / 2:
        critical = elastic
    else:
        critical = yield_stress * (1 - yield_stress / (4 * elastic))
    # 3-2-A4/9.1
    return BucklingStress(elastic, critical, critical / beta)


# 3-2-A4/3.1.1
_TRANSVERSE_C = {
    "flatbar": 1.05,
    "bulb": 1.10,
    "angle": 1.21,
    "tee": 1.21,
    "floor": 1.30,
    "deep_girder": 1.30,
}


def plate_buckling(
    plate: PlateGeometry,
    material: MaterialProperties,
    *,
    stress_ratio: float = 1.0,
    transverse_support: str | None = None,
) -> PlateBuckling:
    """ABS (2024) 3-2-A4/3.1.1 and /3.1.2, including Figure 1.

    Width is the short side. Stress ratio is minimum / maximum compression.
    Omit transverse_support for longitudinal framing. For transverse framing
    select flatbar, bulb, angle, tee, floor or deep_girder.
    """
    s, length, t = plate.width, plate.length, plate.thickness
    e, fy = material.youngs_modulus, material.yield_strength
    _positive(width=s, length=length, thickness=t, youngs_modulus=e, yield_strength=fy)
    if s > length:
        raise ValueError("plate width must not exceed length")
    if not 0 <= stress_ratio <= 1:
        raise ValueError("stress_ratio must be in [0, 1]")

    # 3-2-A4/3.1.1
    if transverse_support is None:
        m = 8.4 / (stress_ratio + 1.1)
    else:
        if transverse_support not in _TRANSVERSE_C:
            raise ValueError(f"unknown transverse support {transverse_support!r}")
        c = _TRANSVERSE_C[transverse_support]
        m = c * (1 + (s / length) ** 2) ** 2 * 2.1 / (stress_ratio + 1.1)
    sigma_e = 0.9 * m * e * (t / s) ** 2

    # 3-2-A4/3.1.2
    kt = 5.34 + 4 * (s / length) ** 2
    tau_e = 0.9 * kt * e * (t / s) ** 2
    tau_f = fy / sqrt(3)  # 3-2-A4/5.3
    return PlateBuckling(m, kt, _stresses(sigma_e, fy), _stresses(tau_e, tau_f))


def _half_waves(k: float) -> int:
    """ABS (2024) 3-2-A4/3.3.3 Table 2, first mode at K = 0 by continuity."""
    # The fourth root brackets the minimizing pair. Compare K directly so
    # an exact tie belongs to the lower mode even at a rounded square root.
    m = max(1, int(sqrt(sqrt(k))))
    return m if k <= (m * (m + 1)) ** 2 else m + 1


def _torsion(
    panel: StiffenedPanelGeometry, e: float, compression: float, plate_elastic: float
) -> tuple[float, int]:
    """ABS (2024) 3-2-A4/3.3.2, with all section properties in powers of mm."""
    st = panel.stiffener
    h, w = st.web_height, st.web_thickness
    b, f = st.flange_width, st.flange_thickness
    s, t = st.spacing, panel.plate_thickness
    length = panel.torsional_restraint_spacing

    # 3-2-A4/3.3.2, It and Ip (mm^4), Iw (mm^6)
    it = h * w**3 / 3
    ip = h**3 * w / 3
    if st.section_type == "flatbar":
        iw = h**3 * w**3 / 36
    else:
        it += b * f**3 * (1 - 0.63 * f / b) / 3
        ip += h**2 * b * f
        if st.section_type == "tee":
            iw = f * b**3 * h**2 / 12
        else:  # angle
            iw = (
                b**3
                * h**2
                / (12 * (b + h) ** 2)
                * (f * (b**2 + 2 * b * h + 4 * h**2) + 3 * w * b * h)
            )

    # 3-2-A4/3.3.2, use the permitted 0.1 floor for flanged sections.
    kp = max(
        0.0 if st.section_type == "flatbar" else 0.1, 1 - compression / plate_elastic
    )
    spring = kp * e * t**3 / (3 * s * (1 + 1.33 * kp * h * t**3 / (s * w**3)))
    k = spring * length**4 / (pi**4 * e * iw)

    m = _half_waves(k)
    # 3-2-A4/3.3.2, 10*c1 and c2 absorbed by the mm conversion.
    elastic = (
        pi**2 * e * iw / (ip * length**2) * (m**2 + k / m**2) + 0.385 * e * it / ip
    )
    return elastic, m


def longitudinal_buckling(
    panel: StiffenedPanelGeometry,
    material: MaterialProperties,
    *,
    compression_mpa: float,
    stress_ratio: float = 1.0,
) -> PanelBuckling:
    """ABS (2024) 3-2-A4/3.3.1-3.3.3, /5 and /9.1 for a longitudinally framed bay.

    The plate flange spans one full spacing. The column spans the bay and
    torsion uses the distance between restraints (default one bay). Recompute
    torsional restraint at each working compression, positive in compression.
    Use flange_complies separately for tees and angles.
    """
    st = panel.stiffener
    if not isfinite(compression_mpa) or compression_mpa < 0:
        raise ValueError("compression_mpa must be finite and nonnegative")
    _positive(
        web_height=st.web_height,
        web_thickness=st.web_thickness,
        torsional_restraint_spacing=panel.torsional_restraint_spacing,
    )
    if st.section_type != "flatbar":
        _positive(flange_width=st.flange_width, flange_thickness=st.flange_thickness)
        if st.flange_thickness > st.flange_width:
            raise ValueError("flange thickness must not exceed flange width")
    plate = plate_buckling(
        PlateGeometry(panel.plate_length, st.spacing, panel.plate_thickness),
        material,
        stress_ratio=stress_ratio,
    )
    e, fy = material.youngs_modulus, material.yield_strength

    # 3-2-A4/3.3.1, I(cm^4)/[1000 A(cm^2) L(m)^2] = 10 I(mm^4)/[A(mm^2) L(mm)^2].
    section = StiffenedPanelBucklingAnalyzer(material).effective_section(panel)
    area, inertia = section["area_total"], section["I"]
    column = 10 * e * inertia / (area * panel.plate_length**2)
    torsion, waves = _torsion(panel, e, compression_mpa, plate.compression.elastic)
    web = 3.8 * e * (st.web_thickness / st.web_height) ** 2  # 3-2-A4/3.3.3

    # 3-2-A4/9.1, beta = 1.1 for the longitudinal and 1 for the web.
    return PanelBuckling(
        plate,
        area,
        inertia,
        _stresses(column, fy, beta=1.1),
        _stresses(torsion, fy, beta=1.1),
        waves,
        _stresses(web, fy),
    )


def flange_ratio(stiffener: StiffenerGeometry, *, as_built_thickness: float) -> float:
    """ABS (2024) 3-2-A4/3.3.3 b_f/t_f: half the flange width for a tee, all of it
    for an angle, over the as-built flange thickness (mm)."""
    if stiffener.section_type not in ("tee", "angle"):
        raise ValueError("flange check requires a tee or angle")
    _positive(
        flange_width=stiffener.flange_width, as_built_thickness=as_built_thickness
    )
    width = stiffener.flange_width / (2 if stiffener.section_type == "tee" else 1)
    return width / as_built_thickness


def flange_complies(stiffener: StiffenerGeometry, *, as_built_thickness: float) -> bool:
    """ABS (2024) 3-2-A4/3.3.3, tee or angle flange geometry in mm: b_f/t_f <= 15."""
    return within_limit(flange_ratio(stiffener, as_built_thickness=as_built_thickness), 15)
