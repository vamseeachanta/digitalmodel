"""Small-deflection, isotropic thin-plate bending under uniform pressure."""

from dataclasses import dataclass

from digitalmodel.fea.mesh_machine.schema import PlateCase

_SUPPORTED_SOURCE = "NASA TM-100928 (1988), Tables I–II, rounded as in PR #5585"


@dataclass(frozen=True)
class SquareBending:
    """Signed center and x=0 midpoint quantities. Surface stresses refer to +z."""

    rigidity_n_mm: float
    w_mm: float
    mx_n_mm_per_mm: float
    my_n_mm_per_mm: float
    sigma_x_mpa: float
    sigma_y_mpa: float
    w_over_t: float
    a_over_t: float
    support: str
    source: str = _SUPPORTED_SOURCE
    edge_mx_n_mm_per_mm: float | None = None
    edge_sigma_x_mpa: float | None = None


def simply_supported_square(case: PlateCase) -> SquareBending:
    """Rounded square coefficients at nu=0.3. Stress on the -z face is opposite.

    The center in-plane shear vanishes by symmetry. The slenderness and signed
    deflection ratios expose the assumptions of the linear thin-plate model.
    """
    if case.support != "simply_supported":
        raise ValueError("requires a simply supported square")
    return square_bending(case)


def clamped_square(case: PlateCase) -> SquareBending:
    """Center sagging and edge hogging for positive uniform pressure."""
    if case.support != "clamped":
        raise ValueError("requires a clamped square")
    return square_bending(case)


def square_bending(case: PlateCase) -> SquareBending:
    """Rounded coefficients from the mesh machine plan, section 1."""
    a = case.length.mm
    if a != case.width.mm:
        raise ValueError("requires a square")
    if case.poissons_ratio != 0.3:
        raise ValueError("moment coefficient requires Poisson's ratio 0.3")
    t = case.design_thickness.mm
    q = case.pressure.mpa
    rigidity = case.youngs_modulus.mpa * t**3 / (12 * (1 - case.poissons_ratio**2))
    edge = None
    if case.support == "simply_supported":
        alpha, beta = 0.00406, 0.0479
        source = _SUPPORTED_SOURCE
    elif case.support == "clamped":
        alpha, beta = 0.00126, 0.0231
        edge = -0.0513 * q * a**2
        source = "ADINA Verification Manual A.25, rounded as in PR #5585"
    else:
        raise ValueError("unsupported boundary condition")
    w = alpha * q * a**4 / rigidity
    moment = beta * q * a**2
    stress = 6 * moment / t**2
    return SquareBending(
        rigidity,
        w,
        moment,
        moment,
        stress,
        stress,
        w / t,
        a / t,
        case.support,
        source,
        edge,
        None if edge is None else 6 * edge / t**2,
    )
