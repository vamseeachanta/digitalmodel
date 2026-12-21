"""Small-deflection, isotropic thin-plate bending under uniform pressure."""

from dataclasses import dataclass

from digitalmodel.fea.mesh_machine.schema import PlateCase


@dataclass(frozen=True)
class SquareBending:
    """Center quantities. Positive pressure, w and tensile face point along +z."""

    rigidity_n_mm: float
    w_mm: float
    mx_n_mm_per_mm: float
    my_n_mm_per_mm: float
    sigma_x_mpa: float
    sigma_y_mpa: float
    w_over_t: float
    a_over_t: float
    support: str
    source: str = "NASA TM-100928 (1988), Tables I–II, rounded as in PR #5585"


def simply_supported_square(case: PlateCase) -> SquareBending:
    """Rounded square coefficients at nu=0.3. Stress on the -z face is opposite.

    The center in-plane shear vanishes by symmetry. The slenderness and signed
    deflection ratios expose the assumptions of the linear thin-plate model.
    """
    a = case.length.mm
    if case.support != "simply_supported" or a != case.width.mm:
        raise ValueError("requires a simply supported square")
    if case.poissons_ratio != 0.3:
        raise ValueError("moment coefficient requires Poisson's ratio 0.3")
    t = case.design_thickness.mm
    q = case.pressure.mpa
    rigidity = case.youngs_modulus.mpa * t**3 / (12 * (1 - case.poissons_ratio**2))
    w = 0.00406 * q * a**4 / rigidity
    moment = 0.0479 * q * a**2
    stress = 6 * moment / t**2
    return SquareBending(
        rigidity, w, moment, moment, stress, stress, w / t, a / t, case.support
    )
