# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Cross-section property computation via sectionproperties.

Provides a standardized API for computing structural section properties
for I-sections, CHS, RHS, angles, channels, tees and custom polygons using
millimetre inputs.

Reference: vamseeachanta/workspace-hub#1498
"""

from collections.abc import Callable, Mapping, Sequence
from dataclasses import asdict, dataclass
from functools import cache
from inspect import signature
from numbers import Integral
from typing import Optional

from digitalmodel.common.validate import finite, non_negative, positive

_MIN_FILLET_POINTS = 16
_OMITTED = object()


@cache
def _preprocessor():
    # Loading sectionproperties imports pyplot and can build a font cache.
    # Keep that work out of imports of the data model and catalog.
    import matplotlib

    matplotlib.use("Agg")
    import sectionproperties.pre.library

    return sectionproperties.pre


@dataclass
class SectionProperties:
    """Computed cross-section properties.

    All values use consistent mm-based units:
        area  : mm^2
        ixx   : mm^4  (second moment of area, centroidal x)
        iyy   : mm^4  (second moment of area, centroidal y)
        zx    : mm^3  (plastic section modulus, x — AISC "Z")
        sx    : mm^3  (positive-fibre elastic modulus, x — AISC "S")
        j     : mm^4  (St. Venant torsion constant)
        cw    : mm^6  (warping constant)
        zy/sy : mm^3  (plastic / positive-fibre elastic y-axis moduli)
        rx/ry : mm    (radii of gyration)
    """

    label: str
    section_type: str  # "i_section", "chs", "rhs", "angle", "channel", "tee", "custom"
    area: float
    ixx: float
    iyy: float
    zx: float
    sx: float
    j: float
    cw: float
    zy: Optional[float] = None
    sy: Optional[float] = None
    rx: Optional[float] = None
    ry: Optional[float] = None

    def to_dict(self) -> dict:
        """Return properties as a dictionary for pipeline consumption.

        All values are JSON-serializable (floats and strings).
        """
        return asdict(self)


def compute_section_properties(
    section_type: str, dimensions: Mapping[str, object]
) -> SectionProperties:
    """Dispatch explicit shape selectors with plain millimetre numbers or Pint quantities.

    Supply a mapping with the selected wrapper's dimensions and options.
    Lengths and mesh area (mm^2) are positive, radii are nonnegative and
    polygon coordinates may have either sign. All must be finite real scalars.
    Point counts are integers. Rounded corners require at least 16 points
    per quarter circle. Sharp corners allow zero. Omit label or use nonblank
    text. The input mapping is copied.
    Pint lengths and areas are converted. Elastic sx/sy use positive fibres,
    which need not govern for asymmetric sections. See the sections API guide.

    Raises:
        ValueError: If the section selector is unsupported.
        TypeError: If dimensions, keys or value types are invalid.
    """
    wrappers: dict[str, Callable[..., SectionProperties]] = {
        "i_section": compute_i_section, "chs": compute_chs, "rhs": compute_rhs,
        "angle": compute_angle, "channel": compute_channel, "tee": compute_tee,
        "custom": compute_custom,
    }
    if not isinstance(section_type, str) or section_type not in wrappers:
        raise ValueError(f"Unsupported section type; choose from {', '.join(wrappers)}")
    if not isinstance(dimensions, Mapping):
        raise TypeError("dimensions must be a mapping")
    arguments = dict(dimensions)
    wrapper = wrappers[section_type]
    signature(wrapper).bind(**arguments)
    for name, value in arguments.items():
        if name == "label":
            if not isinstance(value, str) or not value.strip():
                raise TypeError("label must be a nonblank string")
        elif section_type == "custom" and name in {"points", "holes"}:
            continue  # compute_custom checks every coordinate.
        elif name in {"n", "n_r"}:
            if not isinstance(value, Integral):
                raise TypeError(f"{name} must be an integer point count")
            try:
                finite(name, value)
            except ValueError as exc:
                raise TypeError(f"{name} must be a finite integer point count") from exc
            arguments[name] = int(value)
        else:
            unit = "mm^2" if name == "mesh_size" else "mm"
            value = _in_mm(value, name, unit)
            try:
                check = non_negative if name in {"r", "r_out", "r_r", "r_t"} else positive
                arguments[name] = check(name, value)
            except ValueError as exc:
                raise TypeError(str(exc)) from exc
    return wrapper(**arguments)


def _check_fillet_points(
    n_r: int, *radii: float, label: object, **dimensions: float
) -> None:
    """Check direct calls before geometry construction.

    Lengths and mesh area are positive finite reals, radii are nonnegative.
    Counts are nonnegative integers, at least 16 for any rounded corner.
    A supplied label must be nonblank text.
    """
    if label is not _OMITTED and (not isinstance(label, str) or not label.strip()):
        raise TypeError("label must be a nonblank string")
    for name, value in dimensions.items():
        positive(name, value)
    if not isinstance(n_r, Integral):
        raise TypeError("n_r must be an integer point count")
    count = non_negative("n_r", n_r)
    # Check every radius, even when the first one is already nonzero.
    largest = max(non_negative("radius", radius) for radius in radii)
    # Eight points reverse the stress comparison for the 40 mm fillet
    # in test_sections_dispatch. This floor is not a convergence guarantee.
    if largest > 0 and count < _MIN_FILLET_POINTS:
        raise ValueError(f"n_r must be at least {_MIN_FILLET_POINTS} for a nonzero radius")


def _analyze_section(geom, label: str, section_type: str, mesh_size: float) -> SectionProperties:
    """Internal helper: mesh, analyze, and extract properties.

    Steps:
        1. Create mesh with given mesh_size
        2. Run geometric, warping, and plastic analyses
        3. Extract all properties into SectionProperties dataclass

    API notes (sectionproperties without Material):
        - get_ic()    -> (ixx_c, iyy_c, ixy_c)
        - get_z()     -> (zxx+, zxx-, zyy+, zyy-)  elastic moduli (AISC "S")
        - get_s()     -> (sxx, syy)                plastic moduli (AISC "Z")
        - get_j()     -> J (torsion constant)
        - get_gamma() -> Cw (warping constant)
        - get_area()  -> A
    """
    from sectionproperties.analysis import Section

    geom.create_mesh(mesh_sizes=[mesh_size])
    sec = Section(geom)
    sec.calculate_geometric_properties()
    sec.calculate_warping_properties()
    sec.calculate_plastic_properties()

    ic = sec.get_ic()  # (ixx_c, iyy_c, ixy_c)
    z_plastic = sec.get_s()  # (sxx, syy)
    s_elastic = sec.get_z()  # (zxx+, zxx-, zyy+, zyy-)

    area = sec.get_area()
    ixx = ic[0]
    iyy = ic[1]

    # Radii of gyration: r = sqrt(I / A)
    rx = (ixx / area) ** 0.5 if area > 0 else 0.0
    ry = (iyy / area) ** 0.5 if area > 0 else 0.0

    return SectionProperties(
        label=label or f"{section_type}",
        section_type=section_type,
        area=area,
        ixx=ixx,
        iyy=iyy,
        zx=z_plastic[0],  # sxx (plastic, x)
        sx=s_elastic[0],  # zxx+ (positive-fibre elastic, x)
        j=sec.get_j(),
        cw=sec.get_gamma(),
        zy=z_plastic[1],  # syy (plastic, y)
        sy=s_elastic[2],  # zyy+ (positive-fibre elastic, y)
        rx=rx,
        ry=ry,
    )


def compute_i_section(
    d: float,
    b: float,
    t_f: float,
    t_w: float,
    r: float,
    n_r: int = _MIN_FILLET_POINTS,
    mesh_size: float = 10,
    label: str | object = _OMITTED,
) -> SectionProperties:
    """Compute properties for an I-section (wide-flange / H-section).

    Dimensions and mesh area must be positive finite reals. Radii must be
    finite and nonnegative. Use an integer n_r of at least 16 for rounded
    corners or any nonnegative integer for sharp corners.

    Args:
        d: Overall depth (mm).
        b: Flange width (mm).
        t_f: Flange thickness (mm).
        t_w: Web thickness (mm).
        r: Fillet radius (mm).
        n_r: Number of points discretising the fillet radius.
        mesh_size: Target finite-element mesh area (mm^2).
        label: Omit or supply nonblank text.

    Returns:
        SectionProperties dataclass with computed values.
    """
    _check_fillet_points(n_r, r, label=label, d=d, b=b, t_f=t_f, t_w=t_w, mesh_size=mesh_size)
    geom = _preprocessor().library.i_section(d=d, b=b, t_f=t_f, t_w=t_w, r=r, n_r=n_r)
    if label is _OMITTED:
        label = f"I {d:.0f}x{b:.0f}x{t_f:.1f}"
    return _analyze_section(geom, label, "i_section", mesh_size)


def compute_chs(
    d: float,
    t: float,
    n: int = 64,
    mesh_size: float = 15,
    label: Optional[str] = None,
) -> SectionProperties:
    """Compute properties for a circular hollow section (CHS).

    Args:
        d: Outside diameter (mm).
        t: Wall thickness (mm).
        n: Number of points discretising the circle.
        mesh_size: Target finite-element mesh area (mm^2).
        label: Optional display label.

    Returns:
        SectionProperties dataclass with computed values.
    """
    geom = _preprocessor().library.circular_hollow_section(d=d, t=t, n=n)
    return _analyze_section(geom, label or f"CHS {d:.0f}x{t:.0f}", "chs", mesh_size)


def compute_rhs(
    d: float,
    b: float,
    t: float,
    r_out: float,
    n_r: int = _MIN_FILLET_POINTS,
    mesh_size: float = 10,
    label: str | object = _OMITTED,
) -> SectionProperties:
    """Compute properties for a rectangular hollow section (RHS).

    Dimensions and mesh area must be positive finite reals. Radii must be
    finite and nonnegative. Use an integer n_r of at least 16 for rounded
    corners or any nonnegative integer for sharp corners.

    Args:
        d: Depth (mm).
        b: Width (mm).
        t: Wall thickness (mm).
        r_out: Outside corner radius (mm).
        n_r: Number of points discretising the corner radius.
        mesh_size: Target finite-element mesh area (mm^2).
        label: Omit or supply nonblank text.

    Returns:
        SectionProperties dataclass with computed values.
    """
    _check_fillet_points(n_r, r_out, label=label, d=d, b=b, t=t, mesh_size=mesh_size)
    geom = _preprocessor().library.rectangular_hollow_section(d=d, b=b, t=t, r_out=r_out, n_r=n_r)
    if label is _OMITTED:
        label = f"RHS {d:.0f}x{b:.0f}x{t:.0f}"
    return _analyze_section(geom, label, "rhs", mesh_size)


def compute_angle(
    d: float,
    b: float,
    t: float,
    r_r: float,
    r_t: float,
    n_r: int = _MIN_FILLET_POINTS,
    mesh_size: float = 5,
    label: str | object = _OMITTED,
) -> SectionProperties:
    """Compute properties for an angle section (L-section).

    Dimensions and mesh area must be positive finite reals. Radii must be
    finite and nonnegative. Use an integer n_r of at least 16 for rounded
    corners or any nonnegative integer for sharp corners.

    Args:
        d: Depth (mm).
        b: Width (mm).
        t: Thickness (mm).
        r_r: Root fillet radius (mm).
        r_t: Toe fillet radius (mm).
        n_r: Number of points discretising the fillet radii.
        mesh_size: Target finite-element mesh area (mm^2).
        label: Omit or supply nonblank text.

    Returns:
        SectionProperties dataclass with computed values.
    """
    _check_fillet_points(n_r, r_r, r_t, label=label, d=d, b=b, t=t, mesh_size=mesh_size)
    geom = _preprocessor().library.angle_section(d=d, b=b, t=t, r_r=r_r, r_t=r_t, n_r=n_r)
    if label is _OMITTED:
        label = f"L {d:.0f}x{b:.0f}x{t:.0f}"
    return _analyze_section(geom, label, "angle", mesh_size)


def compute_channel(
    d: float,
    b: float,
    t_f: float,
    t_w: float,
    r: float,
    n_r: int = _MIN_FILLET_POINTS,
    mesh_size: float = 10,
    label: str | object = _OMITTED,
) -> SectionProperties:
    """Compute properties for a channel section (C-section).

    Dimensions and mesh area must be positive finite reals. Radii must be
    finite and nonnegative. Use an integer n_r of at least 16 for rounded
    corners or any nonnegative integer for sharp corners.

    Args:
        d: Overall depth (mm).
        b: Flange width (mm).
        t_f: Flange thickness (mm).
        t_w: Web thickness (mm).
        r: Fillet radius (mm).
        n_r: Number of points discretising the fillet radius.
        mesh_size: Target finite-element mesh area (mm^2).
        label: Omit or supply nonblank text.

    Returns:
        SectionProperties dataclass with computed values.
    """
    _check_fillet_points(n_r, r, label=label, d=d, b=b, t_f=t_f, t_w=t_w, mesh_size=mesh_size)
    geom = _preprocessor().library.channel_section(d=d, b=b, t_f=t_f, t_w=t_w, r=r, n_r=n_r)
    if label is _OMITTED:
        label = f"C {d:.0f}x{b:.0f}"
    return _analyze_section(geom, label, "channel", mesh_size)


def compute_tee(
    d: float,
    b: float,
    t_f: float,
    t_w: float,
    r: float,
    n_r: int = _MIN_FILLET_POINTS,
    mesh_size: float = 10,
    label: str | object = _OMITTED,
) -> SectionProperties:
    """Compute properties for a tee section with the flange at the top.

    Dimensions and mesh area must be positive finite reals. Radii must be
    finite and nonnegative. Use an integer n_r of at least 16 for rounded
    corners or any nonnegative integer for sharp corners.

    Args:
        d: Overall depth including the flange (mm).
        b: Flange width (mm).
        t_f: Flange thickness (mm).
        t_w: Web thickness (mm).
        r: Fillet radius (mm).
        n_r: Number of points discretising the fillet radius.
        mesh_size: Target finite-element mesh area (mm^2).
        label: Omit or supply nonblank text.

    Returns:
        SectionProperties dataclass. ``sx`` is the flange-side elastic modulus,
        which is larger than the stem-tip value for a common tee.
    """
    _check_fillet_points(n_r, r, label=label, d=d, b=b, t_f=t_f, t_w=t_w, mesh_size=mesh_size)
    geom = _preprocessor().library.tee_section(d=d, b=b, t_f=t_f, t_w=t_w, r=r, n_r=n_r)
    if label is _OMITTED:
        label = f"T {d:.0f}x{b:.0f}x{t_f:.1f}"
    return _analyze_section(geom, label, "tee", mesh_size)


def _in_mm(value: object, name: str, unit: str) -> object:
    """Convert a real Pint length or area, or pass through a unitless value."""
    import pint

    if not isinstance(value, pint.Quantity):
        if hasattr(value, "units"):
            raise TypeError(f"{name} must be a plain number or a Pint quantity")
        return value
    try:
        # Scaling can turn a NumPy boolean into an ordinary float.
        finite(name, value.magnitude)
        return value.to(unit).magnitude
    except (ValueError, pint.DimensionalityError) as error:
        raise TypeError(f"{name} must be convertible to {unit}: {error}") from error


def _ring(points: object, name: str) -> list[tuple[float, float]]:
    """Return one polygon ring as finite float pairs, or raise TypeError."""
    message = f"{name} must be a sequence of at least three finite (x, y) pairs in mm"
    if not isinstance(points, Sequence) or isinstance(points, str) or len(points) < 3:
        raise TypeError(message)
    ring = []
    for point in points:
        if (not isinstance(point, Sequence) or isinstance(point, (str, bytes, bytearray))
                or len(point) != 2):
            raise TypeError(message)
        try:
            x, y = (finite(name, _in_mm(value, name, "mm")) for value in point)
        except (TypeError, ValueError) as exc:
            raise TypeError(message) from exc
        ring.append((x, y))
    return ring


def compute_custom(
    points: Sequence[Sequence[float]],
    holes: Sequence[Sequence[Sequence[float]]] = (),
    mesh_size: float = 10,
    label: Optional[str] = None,
) -> SectionProperties:
    """Compute properties for one polygon, with optional holes.

    Args:
        points: Outer boundary as (x, y) pairs in mm, in order around the shape.
        holes: Hole boundaries, each a list of (x, y) pairs in mm.
        mesh_size: Target finite-element mesh area (mm^2).
        label: Optional display label.

    Returns:
        SectionProperties dataclass about centroidal axes parallel to x and y.

    Raises:
        TypeError: A coordinate is not a finite plain number or Pint length.
        ValueError: The boundary crosses itself, encloses no area, or a hole is
            not inside it.
    """
    from shapely.geometry import Polygon

    if not isinstance(holes, Sequence) or isinstance(holes, str):
        raise TypeError("holes must be a sequence of boundaries")
    polygon = Polygon(_ring(points, "points"), [_ring(h, "each hole") for h in holes])
    if not polygon.is_valid or polygon.area <= 0:
        raise ValueError("points and holes must form one simple polygon with positive area")
    geom = _preprocessor().Geometry(polygon)
    return _analyze_section(geom, label or "custom polygon", "custom", mesh_size)
