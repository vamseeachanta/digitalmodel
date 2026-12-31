"""Envelope input and quadrature contracts; see docs/envelope-basis.md B1–B5."""
from dataclasses import replace

import numpy as np

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

DOF_UNITS = dict(surge='m', sway='m', heave='m', roll='deg', pitch='deg', yaw='deg')
MAX_EXTRAPOLATED_ENERGY = .01  # Response-moment screening tolerance, basis B4.


def positive(value, name):
    from digitalmodel.common import validate  # Refuses bool, text, None, complex and time.
    return validate.positive(name, value)  # The float, so Decimal and 0-d arrays serialise.


def finite_grid(values, name, *, positive_values=False):
    from digitalmodel.common.validate import finite_values  # Same refusals, per entry.
    array = finite_values(name, values)
    if array.ndim != 1 or not array.size:
        raise ValueError(f'{name} must be a non-empty finite 1D grid')
    if positive_values and np.any(array <= 0):
        raise ValueError(f'{name} must be positive')
    return array


def validate_operation(op):
    alpha = positive(op.alpha, 'alpha')
    if alpha > 1:
        raise ValueError('alpha must be <= 1')
    limits = tuple(op.limits)
    if not limits:
        raise ValueError('operation must contain motion limits')
    for limit in limits:
        if limit.dof not in DOF_UNITS:
            raise ValueError(f'unknown DOF: {limit.dof}')
        if limit.unit != DOF_UNITS[limit.dof]:
            raise ValueError(f'invalid motion unit for {limit.dof}: {limit.unit}')
    return replace(op, alpha=alpha, limits=tuple(
        replace(limit, max_significant=positive(limit.max_significant, 'motion limit'))
        for limit in limits))


def validate_component(component, dof):
    if component is None or component.dof.name.lower() != dof:
        raise ValueError(f'missing or mismatched RAO component: {dof}')
    if component.unit != DOF_UNITS[dof] + '/m':
        raise ValueError(f'unsupported RAO unit for {dof}: {component.unit}')
    if component.frequencies.unit != 'rad/s' or component.headings.unit != 'deg':
        raise ValueError('frequency/heading units must be rad/s and deg')
    freqs = finite_grid(component.frequencies.values, 'frequencies', positive_values=True)
    heads = finite_grid(component.headings.values, 'headings')
    if len(freqs) < 2 or len(np.unique(freqs)) != len(freqs):
        raise ValueError('frequencies must contain at least two distinct values')
    if len(np.unique(heads % 360)) != len(heads):
        raise ValueError('headings must be distinct modulo 360')
    from digitalmodel.common.validate import non_negative_values
    magnitude = non_negative_values('RAO magnitude', component.magnitude)
    if magnitude.shape != (len(freqs), len(heads)):
        raise ValueError('RAO magnitude shape must be (n_frequency, n_heading)')
    if len(freqs) == len(heads):
        raise ValueError('ambiguous square RAO grid: provide a non-square grid')


def integrate(x, y):
    return float(_trapezoid(y, x))


def spectrum(spectra, hs, tp, gamma, components=()):
    """Peak-scaled JONSWAP; captured raw variance before Hs normalization (B3)."""
    wp = 2 * np.pi / tp
    omega, density = spectra.jonswap(
        hs, tp, gamma=gamma, freq_min=.01 * wp, freq_max=8 * wp, n_points=4097,
    )
    if (not np.all(np.isfinite(density)) or np.any(density < 0)
            or not np.isfinite(integrate(omega, density)) or integrate(omega, density) <= 0):
        raise ValueError('spectrum must contain finite positive variance')
    # Dimensionless raw shape: integral PM = 1. Enhancement is unity at 8wp.
    x = omega / wp
    sigma = np.where(x <= 1, .07, .09)
    raw = 5 * x**-5 * np.exp(-1.25 / x**4) * gamma**np.exp(
        -(x - 1)**2 / (2 * sigma**2))
    captured = integrate(x, raw)
    tail = -np.expm1(-1.25 / 8**4)  # B3 exact PM tail; JONSWAP enhancement underflows.
    fraction = captured / (captured + tail)
    if not np.isfinite(fraction) or fraction < .99:
        raise ValueError('spectrum captured variance must be at least 99%')
    # Resolve squared linear RAOs even when a resonance is narrower than a
    # spectrum step. Interpolating density preserves its trapezoidal integral.
    grids = [omega]
    for component in components:
        knots = np.sort(np.asarray(component.frequencies.values, dtype=float))
        # Subdivide only under-resolved intervals on the original wave grid.
        narrow = np.diff(knots) < 128 * (omega[1] - omega[0])
        refined = np.linspace(knots[:-1][narrow], knots[1:][narrow], 129).ravel()
        refined = np.concatenate((knots, refined))
        grids.append(refined[(refined > omega[0]) & (refined < omega[-1])])
    grid = np.unique(np.concatenate(grids))
    return grid, np.interp(grid, omega, density), float(fraction)


def extrapolated_fraction(component, omega, density, rao_on_omega):
    """Out-of-band response-moment share under held-edge continuation (B4).

    This bound assumes no unseen out-of-band resonance. The caller gates each
    required heading, including headings that do not govern the forecast limit.
    """
    freqs = np.asarray(component.frequencies.values)
    low = max(float(freqs.min()), float(omega[0]))
    high = min(float(freqs.max()), float(omega[-1]))
    grid = np.unique(np.r_[omega, low, high]) if low < high else omega
    magnitude = np.interp(grid, omega, rao_on_omega)
    if low < high:
        # At an inserted boundary use the held edge, not an interpolation across
        # the last in-band and first out-of-band calculation samples.
        magnitude[grid <= low] = rao_on_omega[0]
        magnitude[grid >= high] = rao_on_omega[-1]
    with np.errstate(over='ignore', invalid='ignore'):
        response = magnitude**2 * np.interp(grid, omega, density)
    total = integrate(grid, response)
    if not np.isfinite(total) or total < 0:
        raise ValueError('response moment must be finite and non-negative')
    if total == 0:
        return 0.0
    if low >= high:
        return 1.0
    # Integrate both tails explicitly to avoid cancellation for decaying edges.
    below, above = grid <= low, grid >= high
    excluded = integrate(grid[below], response[below]) + integrate(grid[above], response[above])
    return float(np.clip(excluded / total, 0, 1))


def heading_column(available, target):
    """Circular distance, bounded by half the smallest observed step (B5)."""
    from digitalmodel.common.validate import finite

    angles = finite_grid(available, 'headings') % 360
    target = finite('heading', target)
    distance = np.abs((angles - (target % 360) + 180) % 360 - 180)
    column = int(np.argmin(distance))
    if np.count_nonzero(np.isclose(distance, distance[column], rtol=0, atol=1e-12)) > 1:
        raise ValueError(f'ambiguous nearest heading for {target}')
    sorted_angles = np.sort(angles)
    steps = np.diff(np.r_[sorted_angles, sorted_angles[0] + 360])
    tolerance = float(steps.min() / 2) if len(angles) > 1 else 0.
    if distance[column] > tolerance + 1e-9:
        raise ValueError(f'heading {target} exceeds supported heading mismatch')
    return column


def response_evidence(rao_set, op, points):
    """Convention and out-of-band records for the citation sidecar (B4, B5).

    RAOSet declares no reference origin, heading-direction or phase convention,
    so both records deny qualification. Only magnitudes are used. Rotation
    amplitudes do not depend on the reference point; translations do. If the
    true out-of-band |RAO| lies between zero and the held edge, each evaluated
    limit H lies in [H, H/sqrt(1-f)], f the largest evaluated fraction, to
    quadrature accuracy. An unseen out-of-band resonance is not bounded.
    """
    from digitalmodel.common.validate import in_range

    points = tuple(points)
    if not points:
        raise ValueError('response evidence requires envelope points')
    fractions = []
    for point in points:
        fraction = in_range('extrapolated energy fraction', point.extrapolated_energy_fraction, 0, 1)
        if point.evaluated is True and point.status in ('evaluated', 'capped'):
            if fraction > MAX_EXTRAPOLATED_ENERGY:
                raise ValueError('evaluated fraction exceeds coverage limit')
            fractions.append(fraction)
        elif (point.evaluated is not False or point.status != 'insufficient_coverage'
              or fraction <= MAX_EXTRAPOLATED_ENERGY):
            raise ValueError('inconsistent coverage status')
    worst = max(fractions, default=None)
    # Only public solver labels may enter an embedded pamphlet record.
    tool = rao_set.analysis_tool
    if not isinstance(tool, str) or tool not in ('AQWA', 'OrcaWave', 'parametric'):
        tool = None
    return {
        'conventions': {
            'status': 'NOT_EVALUATED',
            'reason': 'RAOSet declares no reference origin or heading convention.',
            'analysis_tool': tool,
            'source_file_declared': rao_set.source_file is not None,
            'reference_origin': None, 'heading_convention': None,
            'phase_convention': None, 'phase_used': False,
            'origin_dependent_dofs': [lim.dof for lim in op.limits if DOF_UNITS[lim.dof] == 'm'],
        },
        'out_of_band': {
            'status': 'NOT_EVALUATED', 'continuation': 'held_edge',
            'max_extrapolated_energy_fraction': worst,
            'zero_continuation_hs_ratio_max': None if worst is None else float(1 / np.sqrt(1 - worst)),
            'unseen_resonance_bounded': False,
        },
    }
