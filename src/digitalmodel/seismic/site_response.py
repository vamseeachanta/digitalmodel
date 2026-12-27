# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Linear transfer function of one damped soil layer on damped elastic rock.

Derivation (vertically incident harmonic SH waves, time factor exp(i*w*t)):
z is depth from the free surface, h the layer thickness. The complex shear
modulus G*=G*(1+2i*xi) gives the complex speed v*=vs*sqrt(1+2i*xi) and
wavenumber k*=w/v*. A traction-free surface gives soil motion
u(z)=2A*cos(k*z). Continuity of displacement and shear stress at z=h gives
the upgoing rock wave A_r=A*(cos(k*h)+i*alpha*sin(k*h)), with the complex
impedance ratio alpha=rho_s*v*_s/(rho_r*v*_r). Rock outcrop motion is 2*A_r,
so the surface/outcrop transfer function is

    F = 1 / (cos(k*h) + i*alpha*sin(k*h))
      = 2*exp(-i*k*h) / ((1+alpha) + (1-alpha)*exp(-2i*k*h)).

The second form is evaluated: Im(k*h) <= 0, so both exponentials have modulus
at most 1, and Re(alpha) > 0 makes |1-alpha| < |1+alpha|, so the denominator
never vanishes and a damped layer does not overflow at high frequency.
Checks: F(0)=1; alpha=1 without damping gives the delay exp(-i*k*h); a
rigid base (alpha -> 0) gives 1/cos(k*h), as in elastic_layer.py.

``layered_column_transfer`` extends this to n layers by the wave-amplitude
recursion (u_m = A_m*exp(i*k_m*z_m) + B_m*exp(-i*k_m*z_m), z_m from the top
of layer m, A_1 = B_1 at the free surface):

    A_{m+1} = A_m*(1+a_m)/2*exp(i*k_m*h_m) + B_m*(1-a_m)/2*exp(-i*k_m*h_m)
    B_{m+1} = A_m*(1-a_m)/2*exp(i*k_m*h_m) + B_m*(1+a_m)/2*exp(-i*k_m*h_m)

with a_m = rho_m*v*_m/(rho_{m+1}*v*_{m+1}), and F = 2*A_1/(2*A_{n+1}). Each
step is scaled by exp(-i*k_m*h_m), of modulus at most 1, and the scale
factors are multiplied into the numerator, so a damped column does not
overflow. One layer gives the formula above.

``propagate_outcrop_record`` applies the column transfer function to a
rock-outcrop record in the frequency domain (FFT, multiply by F, inverse
FFT). ``layer_strain_stress`` returns the linear shear strain and stress at
mid-depth of each layer for a rock-outcrop acceleration record. ``equivalent_linear_column`` repeats that
linear step with strain-compatible soil properties (SHAKE-type
equivalent-linear iteration) from user-supplied modulus-reduction and
damping curves. Nonlinear time-domain analysis is not done here (#1185).
"""

from __future__ import annotations

import math

import numpy as np

from digitalmodel.common.validate import (
    finite_values,
    in_range,
    non_negative_values,
    positive,
)


def layer_on_rock_transfer(
    frequency_hz: object,
    *,
    thickness_m: float,
    soil_shear_wave_speed_m_s: float,
    soil_damping_ratio: float,
    soil_density_kg_m3: float,
    rock_shear_wave_speed_m_s: float,
    rock_damping_ratio: float,
    rock_density_kg_m3: float,
) -> np.ndarray:
    """Return the complex surface/rock-outcrop transfer function F(f).

    Args:
        frequency_hz: Finite nonnegative frequencies in Hz, any shape.
        thickness_m: Finite positive layer thickness, in m.
        soil_shear_wave_speed_m_s, rock_shear_wave_speed_m_s: Finite positive
            shear-wave speeds, in m/s.
        soil_damping_ratio, rock_damping_ratio: Hysteretic damping ratios in
            [0, 1), dimensionless.
        soil_density_kg_m3, rock_density_kg_m3: Finite positive mass
            densities, in kg/m3.

    Returns:
        Complex array of the frequency array's shape. ``abs`` gives the
        amplification; the same ratio holds for displacement, velocity and
        acceleration.

    Raises:
        ValueError: A frequency is not a finite nonnegative real number, a
            scalar is out of its domain, or the phase overflows.
        TypeError: A scalar is not a real number (booleans included).
    """
    frequency = non_negative_values("frequency_hz", frequency_hz)
    thickness = positive("thickness_m", thickness_m)
    vs_soil = positive("soil_shear_wave_speed_m_s", soil_shear_wave_speed_m_s)
    rho_soil = positive("soil_density_kg_m3", soil_density_kg_m3)
    vs_rock = positive("rock_shear_wave_speed_m_s", rock_shear_wave_speed_m_s)
    rho_rock = positive("rock_density_kg_m3", rock_density_kg_m3)
    xi_soil = in_range("soil_damping_ratio", soil_damping_ratio, 0.0, 1.0, high_inclusive=False)
    xi_rock = in_range("rock_damping_ratio", rock_damping_ratio, 0.0, 1.0, high_inclusive=False)

    v_soil = vs_soil * np.sqrt(1.0 + 2.0j * xi_soil)
    v_rock = vs_rock * np.sqrt(1.0 + 2.0j * xi_rock)
    alpha = (rho_soil * v_soil) / (rho_rock * v_rock)
    with np.errstate(over="ignore", invalid="ignore"):
        kh = (2.0 * np.pi * frequency) * (thickness / v_soil)
        delay = np.exp(-1j * kh)
        result = 2.0 * delay / ((1.0 + alpha) + (1.0 - alpha) * delay * delay)
    if not np.isfinite(result).all():
        raise ValueError("phase 2*pi*f*h/vs exceeds floating-point range")
    return result


def _profile(name: str, values: object, size: int) -> np.ndarray:
    """Return a 1-D float array of ``size`` finite positive entries."""
    array = finite_values(name, values)
    if array.ndim != 1 or array.size != size:
        raise ValueError(f"{name} must be 1-D with {size} entries, got shape {array.shape}")
    for item in array:
        positive(name, float(item))
    return array


def _column(thickness_m, shear_wave_speed_m_s, damping_ratio, density_kg_m3):
    """Return the checked thickness, speed, damping and density arrays."""
    thickness = finite_values("thickness_m", thickness_m)
    if thickness.ndim != 1 or thickness.size == 0:
        raise ValueError(f"thickness_m must be 1-D with at least one layer, got shape {thickness.shape}")
    layers = thickness.size
    thickness = _profile("thickness_m", thickness, layers)
    speed = _profile("shear_wave_speed_m_s", shear_wave_speed_m_s, layers + 1)
    density = _profile("density_kg_m3", density_kg_m3, layers + 1)
    damping = finite_values("damping_ratio", damping_ratio)
    if damping.ndim != 1 or damping.size != layers + 1:
        raise ValueError(f"damping_ratio must be 1-D with {layers + 1} entries, got shape {damping.shape}")
    for item in damping:
        in_range("damping_ratio", float(item), 0.0, 1.0, high_inclusive=False)
    return thickness, speed, damping, density


def layered_column_transfer(
    frequency_hz: object,
    *,
    thickness_m: object,
    shear_wave_speed_m_s: object,
    damping_ratio: object,
    density_kg_m3: object,
) -> np.ndarray:
    """Return the complex surface/rock-outcrop transfer function of n layers.

    Args:
        frequency_hz: Finite nonnegative frequencies in Hz, any shape.
        thickness_m: 1-D, n >= 1 finite positive layer thicknesses, top
            first, in m.
        shear_wave_speed_m_s: 1-D, n+1 finite positive shear-wave speeds,
            in m/s; the last entry is the elastic rock half-space.
        damping_ratio: 1-D, n+1 hysteretic damping ratios in [0, 1),
            dimensionless; the last entry is the rock.
        density_kg_m3: 1-D, n+1 finite positive mass densities, in kg/m3.

    Returns:
        Complex array of the frequency array's shape, as
        ``layer_on_rock_transfer`` returns for one layer.

    Raises:
        ValueError: An input is not finite, not real, out of its domain or
            of the wrong shape, or a phase overflows.
        TypeError: A damping ratio is not a real number.
    """
    frequency = non_negative_values("frequency_hz", frequency_hz)
    thickness, speed, damping, density = _column(
        thickness_m, shear_wave_speed_m_s, damping_ratio, density_kg_m3)
    layers = thickness.size
    v_star = speed * np.sqrt(1.0 + 2.0j * damping)
    impedance = density * v_star
    up = np.ones(frequency.shape, dtype=complex)
    down = np.ones(frequency.shape, dtype=complex)
    scale = np.ones(frequency.shape, dtype=complex)
    with np.errstate(over="ignore", invalid="ignore", under="ignore"):
        omega = 2.0 * np.pi * frequency
        for m in range(layers):
            ratio = impedance[m] / impedance[m + 1]
            delay = np.exp(-1j * omega * (thickness[m] / v_star[m]))
            down_delayed = down * delay * delay
            up, down = (
                0.5 * (up * (1.0 + ratio) + down_delayed * (1.0 - ratio)),
                0.5 * (up * (1.0 - ratio) + down_delayed * (1.0 + ratio)),
            )
            scale = scale * delay
        result = scale / up
    if not np.isfinite(result).all():
        raise ValueError("phase 2*pi*f*h/vs exceeds floating-point range")
    return result


_MAX_FFT_SIZE = 2**26


def _padded_record(record, time_step_s, thickness_m, shear_wave_speed_m_s, damping_ratio, density_kg_m3):
    """Return the checked record, time step, padded FFT size and column."""
    samples = finite_values("record", record)
    if samples.ndim != 1 or samples.size < 2:
        raise ValueError(f"record must be 1-D with at least 2 samples, got shape {samples.shape}")
    step = positive("time_step_s", time_step_s)
    column = _column(thickness_m, shear_wave_speed_m_s, damping_ratio, density_kg_m3)
    thickness, speed = column[0], column[1]
    with np.errstate(over="ignore"):
        pad = max(float(samples.size), 20.0 * float(np.sum(thickness / speed[:-1])) / step)
    if not math.isfinite(pad):  # h/vs or 20*sum/dt overflowed: far over the limit
        raise ValueError(f"record plus padding exceeds {_MAX_FFT_SIZE} samples")
    if math.isclose(pad, round(pad), rel_tol=1e-9):
        pad = float(round(pad))  # a decimal-built travel time on a whole step
    if samples.size + pad > _MAX_FFT_SIZE:
        raise ValueError(f"record plus padding exceeds {_MAX_FFT_SIZE} samples")
    size = 1 << (samples.size + math.ceil(pad) - 1).bit_length()
    size = _converged_size(size, samples.size, step, column)
    return samples, step, size, column


_WRAP_FRACTION = 1e-6


def _converged_size(size, length, step, column):
    """Return the first FFT size, doubling from ``size``, at which the column has rung down.

    With an FFT of size N, output sample n < ``length`` also receives the
    impulse response h at lags m = n - j +/- N, so |m| lies between
    N - length + 1 and N + length - 1. The response is computed on a grid
    of 2N, tapered by cos**2 towards the Nyquist frequency, and N is
    accepted when those lags hold at most ``_WRAP_FRACTION`` of sum|h|.
    This tracks the decay of the whole column, trapped multiple reflections
    included. The taper removes the band-edge part of h: a delay that is not
    a whole number of samples makes H jump at the Nyquist frequency, and the
    untapered h then decays only as 1/m. That part is not bounded here.
    ``propagate_outcrop_record`` removes it and checks its own output
    (``_band_limited``); ``layer_strain_stress`` uses this size as it is.
    """
    thickness, speed, damping, density = column
    while True:
        frequency = np.fft.rfftfreq(2 * size, step)
        transfer = layered_column_transfer(
            frequency, thickness_m=thickness, shear_wave_speed_m_s=speed,
            damping_ratio=damping, density_kg_m3=density)
        taper = np.cos(0.5 * np.pi * frequency / frequency[-1]) ** 2
        response = np.abs(np.fft.irfft(transfer * taper, 2 * size))
        wrapped = float(np.sum(response[size - length + 1: size + length]))
        if wrapped <= _WRAP_FRACTION * float(np.sum(response)):
            return size
        size *= 2
        if size > _MAX_FFT_SIZE:
            raise ValueError(f"record plus padding exceeds {_MAX_FFT_SIZE} samples "
                             "before the column response decays")


_OUTPUT_TOLERANCE = 1e-6


def _band_limited(samples, step, transfer, size, outputs):
    """Apply ``transfer`` to a record as a band-limited linear filter, without wrap-around.

    The record is the band-limited signal through its samples, so output
    sample n is sum_j x_j h(n - j) with h the inverse transform of H over
    |f| < 1/(2*step). A delay of a fractional number of samples makes H(f)
    and conj(H(-f)) differ at the Nyquist frequency, so h decays only as
    1/m and an FFT of size N wraps an error of order 1/N onto the output.
    That edge is split off as g(f) = A*exp(-2i*pi*f*step*d), with
    A = |H(fN)| and d the delay in samples, congruent to -arg H(fN)/pi
    modulo 2 and nearest the group delay at fN. Its response is exact in
    the time domain, A*sinc(m - d) at every lag the record reaches, and
    needs no FFT size. The remainder H - g vanishes at fN, so its impulse
    response decays faster; it is applied by FFT from ``size`` upwards,
    doubling N until the returned record changes by at most
    ``_OUTPUT_TOLERANCE`` of the larger of its own peak and the record's
    peak from N to 2N. The 2N result is returned; with an error that falls
    as 1/N**p, p >= 1, its error is at most that change. Returns the first
    ``outputs`` samples.
    """
    nyquist = 0.5 / step
    probe = transfer(np.array([nyquist * (1 - 1e-6), nyquist, nyquist * (1 + 1e-6)]))
    amplitude = float(abs(probe[1]))
    delay = 0.0
    if amplitude > 0.0:
        # Group delay in samples: -d(arg H)/d(theta), theta = 2*pi*f*step.
        group = -float(np.angle(probe[2] / probe[0])) / (2 * np.pi * 2e-6 * nyquist * step)
        base = -float(np.angle(probe[1])) / np.pi
        delay = base + 2.0 * round((group - base) / 2.0)
    length = samples.size
    lags = np.arange(-(length - 1), outputs, dtype=float)
    kernel = amplitude * np.sinc(lags - delay)
    full = 1 << (length + kernel.size - 2).bit_length()
    edge = np.fft.irfft(np.fft.rfft(samples, full) * np.fft.rfft(kernel, full), full)
    edge = edge[length - 1: length - 1 + outputs]

    def remainder(n):
        frequency = np.fft.rfftfreq(n, step)
        rest = transfer(frequency) - amplitude * np.exp(-2j * np.pi * frequency * step * delay)
        return np.fft.irfft(np.fft.rfft(samples, n) * rest, n)[:outputs]

    size = max(size, 1 << (outputs + length - 1).bit_length())
    # The padded size is already accepted; the check may double it once more.
    limit = max(_MAX_FFT_SIZE, size)
    scale = float(np.max(np.abs(samples)))
    coarse = remainder(size)
    while size <= limit:
        size *= 2
        fine = remainder(size)
        result = edge + fine
        bound = _OUTPUT_TOLERANCE * max(float(np.max(np.abs(result))), scale)
        if np.max(np.abs(fine - coarse)) <= bound:
            return result
        coarse = fine
    raise ValueError(f"surface motion does not converge within {2 * limit} samples")


def _scale(samples: np.ndarray) -> tuple[np.ndarray, int]:
    """Return the record divided by 2**e, with 2**(e-1) <= max|x| < 2**e, and e.

    The column is linear, so the FFT runs on samples of modulus below 1 and
    the result is multiplied back: a finite record near the float limit
    (1e307) no longer overflows the FFT sum to inf and NaN. A power of two
    scales exactly, so an ordinary record gives the same output bit for bit.
    """
    exponent = math.frexp(float(np.max(np.abs(samples))))[1]
    return np.ldexp(samples, -exponent), exponent


def propagate_outcrop_record(
    record: object,
    time_step_s: float,
    *,
    thickness_m: object,
    shear_wave_speed_m_s: object,
    damping_ratio: object,
    density_kg_m3: object,
) -> np.ndarray:
    """Return the surface motion of a layered column for a rock-outcrop record.

    The record is treated as the band-limited signal through its samples,
    and the surface record is that signal filtered by the column, at the
    same sample times (first ``len(record)`` samples, no wrap-around). The
    Nyquist-frequency part of the transfer function, which a delay of a
    fractional number of samples turns into a slowly decaying sinc, is
    applied exactly in the time domain; the rest is applied by FFT. The FFT
    size starts where the column's tapered impulse response has rung down
    (``_converged_size``) and doubles until the returned record changes by
    at most 1e-6 of the larger of its peak and the record's peak between
    sizes N and 2N (``_band_limited``).

    Args:
        record: 1-D, at least two finite real samples (acceleration, velocity
            or displacement, in any unit; the output has the same unit).
        time_step_s: Finite positive sample interval, in s.
        thickness_m, shear_wave_speed_m_s, damping_ratio, density_kg_m3:
            The column, as ``layered_column_transfer`` takes it.

    Returns:
        Float array of the record's length: the linear surface motion. A
        finite record of any magnitude is accepted; it is scaled by a power
        of two before the FFT and the output is scaled back.

    Raises:
        ValueError: An input is not finite, not real, out of its domain or
            of the wrong shape, the padded length exceeds 2**26 samples, the
            output does not converge within 2**26 samples, a phase
            overflows, or the surface motion exceeds the float range.
        TypeError: The time step or a damping ratio is not a real number.
    """
    samples, step, size, column = _padded_record(
        record, time_step_s, thickness_m, shear_wave_speed_m_s, damping_ratio, density_kg_m3)
    thickness, speed, damping, density = column

    def transfer(frequency):
        return layered_column_transfer(
            frequency, thickness_m=thickness, shear_wave_speed_m_s=speed,
            damping_ratio=damping, density_kg_m3=density)

    scaled, exponent = _scale(samples)
    with np.errstate(over="ignore", invalid="ignore"):
        surface = _band_limited(scaled, step, transfer, size, samples.size)
    with np.errstate(over="ignore"):
        surface = np.ldexp(surface, exponent)
    if not np.isfinite(surface).all():
        raise ValueError("surface motion exceeds floating-point range")
    return surface


def layer_strain_stress(
    acceleration_m_s2: object,
    time_step_s: float,
    *,
    thickness_m: object,
    shear_wave_speed_m_s: object,
    damping_ratio: object,
    density_kg_m3: object,
) -> tuple[np.ndarray, np.ndarray]:
    """Return the linear shear strain and stress at mid-depth of each layer.

    In layer m, u = A_m*exp(i*k*z) + B_m*exp(-i*k*z) per unit outcrop
    displacement, so the strain at z = h/2 is
    gamma = i*k*(A_m*exp(i*k*h/2) - B_m*exp(-i*k*h/2)) and the stress is
    tau = G*·gamma with G* = rho*v*^2. The outcrop displacement spectrum is
    -a/w**2. The zero-frequency bin of a is a constant acceleration a0, which
    strains the column quasi-statically: gamma_m(0) = a0*M_m/G*_m, with
    M_m = sum_{j<m} rho_j*h_j + rho_m*h_m/2 the mass per unit area above
    mid-depth, the w -> 0 limit of the expression above (a*z/c**2 in uniform
    rock). That bin keeps its real part, and the stress bin is a0*M_m. A
    record that does not end at rest (sum(a)*dt not zero) is then exact when
    the strain impulse response has died out within the padding, which is
    as in ``propagate_outcrop_record``. In uniform rock it lasts 2z/c. An
    undamped or lightly damped column over much stiffer rock rings longer
    and wraps onto the start of the record, whether or not the record ends
    at rest.

    Args:
        acceleration_m_s2: 1-D, at least two finite real rock-outcrop
            acceleration samples, in m/s2.
        time_step_s: Finite positive sample interval, in s.
        thickness_m, shear_wave_speed_m_s, damping_ratio, density_kg_m3:
            The column, as ``layered_column_transfer`` takes it.

    Returns:
        ``(strain, stress_pa)``: float arrays of shape (layers, samples), the
        dimensionless shear strain and the shear stress in Pa.

    Raises:
        ValueError: An input is not finite, not real, out of its domain or
            of the wrong shape, the padded length exceeds 2**26 samples, a
            phase overflows, or the strain or stress exceeds the float range.
        TypeError: The time step or a damping ratio is not a real number.
    """
    return _strain_history(acceleration_m_s2, time_step_s, thickness_m, shear_wave_speed_m_s,
                           damping_ratio, density_kg_m3, include_tail=False)


def _strain_history(acceleration_m_s2, time_step_s, thickness_m, shear_wave_speed_m_s,
                    damping_ratio, density_kg_m3, *, include_tail):
    samples, step, size, column = _padded_record(
        acceleration_m_s2, time_step_s, thickness_m, shear_wave_speed_m_s, damping_ratio, density_kg_m3)
    thickness, speed, damping, density = column
    v_star = speed * np.sqrt(1.0 + 2.0j * damping)
    impedance = density * v_star
    omega = 2.0 * np.pi * np.fft.rfftfreq(size, step)
    scaled, exponent = _scale(samples)
    spectrum = np.fft.rfft(scaled, size)
    layers = thickness.size
    up = np.ones(omega.shape, dtype=complex)
    down = np.ones(omega.shape, dtype=complex)
    brackets, delays = [], []
    with np.errstate(over="ignore", invalid="ignore", under="ignore"):
        for m in range(layers):
            half = np.exp(-0.5j * omega * (thickness[m] / v_star[m]))
            brackets.append(up * half - down * half**3)
            delay = half * half
            ratio = impedance[m] / impedance[m + 1]
            up, down = (0.5 * (up * (1.0 + ratio) + down * delay**2 * (1.0 - ratio)),
                        0.5 * (up * (1.0 - ratio) + down * delay**2 * (1.0 + ratio)))
            delays.append(delay)
        below = np.ones(omega.shape, dtype=complex)
        length = size if include_tail else samples.size
        strain = np.empty((layers, length))
        stress = np.empty_like(strain)
        safe = np.where(omega > 0.0, omega, 1.0)
        mass_above = np.cumsum(density[:-1] * thickness) - 0.5 * density[:-1] * thickness
        for m in range(layers - 1, -1, -1):
            # i*k*U/(2*A_{n+1}) with U = -a/w**2 and k = w/v*.
            gamma = -1j * spectrum * brackets[m] * below / (2.0 * up * safe * v_star[m])
            modulus = density[m] * v_star[m] ** 2
            tau = gamma * modulus
            # w = 0: quasi-static strain of a constant acceleration, a0*M_m/G*_m.
            gamma[0] = (spectrum[0] * mass_above[m] / modulus).real
            tau[0] = spectrum[0].real * mass_above[m]
            strain[m] = np.fft.irfft(gamma, size)[:length]
            stress[m] = np.fft.irfft(tau, size)[:length]
            below = below * delays[m]
    if not (np.isfinite(strain).all() and np.isfinite(stress).all()):
        raise ValueError("phase 2*pi*f*h/vs exceeds floating-point range")
    with np.errstate(over="ignore"):
        strain, stress = np.ldexp(strain, exponent), np.ldexp(stress, exponent)
    if not (np.isfinite(strain).all() and np.isfinite(stress).all()):
        raise ValueError("strain or stress exceeds floating-point range")
    return strain, stress


def _curves(curve_strain, modulus_reduction, curve_damping_ratio, layers):
    """Return the checked log10 strain grid and (layers, points) curve arrays."""
    strain = finite_values("curve_strain", curve_strain)
    if strain.ndim != 1 or strain.size < 2:
        raise ValueError(f"curve_strain must be 1-D with at least 2 points, got shape {strain.shape}")
    for item in strain:
        positive("curve_strain", float(item))
    if not (np.diff(strain) > 0.0).all():
        raise ValueError("curve_strain must be strictly increasing")
    out = []
    for name, values, high_inclusive in (("modulus_reduction", modulus_reduction, True),
                                         ("curve_damping_ratio", curve_damping_ratio, False)):
        array = finite_values(name, values)
        if array.shape not in ((strain.size,), (layers, strain.size)):
            raise ValueError(f"{name} must have shape ({strain.size},) or ({layers}, {strain.size}), "
                             f"got {array.shape}")
        for item in array.flat:
            in_range(name, float(item), 0.0, 1.0, low_inclusive=name == "curve_damping_ratio",
                     high_inclusive=high_inclusive)
        out.append(np.broadcast_to(array, (layers, strain.size)))
    return np.log10(strain), out[0], out[1]


def _within(change: float, tolerance: float) -> bool:
    return change <= tolerance or math.isclose(change, tolerance, rel_tol=1e-9)


def equivalent_linear_column(
    acceleration_m_s2: object,
    time_step_s: float,
    *,
    thickness_m: object,
    shear_wave_speed_m_s: object,
    damping_ratio: object,
    density_kg_m3: object,
    curve_strain: object,
    modulus_reduction: object,
    curve_damping_ratio: object,
    strain_ratio: float = 0.65,
    tolerance: float = 0.01,
    max_iterations: int = 15,
) -> dict:
    """Return strain-compatible soil properties and the strains they give.

    Starts from the small-strain column. Each iteration runs
    ``layer_strain_stress`` with the current properties, takes the
    effective strain, including delayed peaks in the padding, of layer m as ``strain_ratio * max|gamma_m|``, and
    reads G/Gmax and the damping ratio from the curves by linear
    interpolation in log10(strain), holding the end values outside the
    curve (a zero strain reads the first point). The new soil speed is
    vs_max*sqrt(G/Gmax). The rock keeps its speed and damping. The column
    has converged when, in every layer, |G_new/G_used - 1| and
    |xi_new - xi_used| are both at most ``tolerance``; the properties used
    and the strains they gave are returned.

    Args:
        acceleration_m_s2, time_step_s: As ``layer_strain_stress`` takes them.
        thickness_m, density_kg_m3: The column, as ``layered_column_transfer``.
        shear_wave_speed_m_s: 1-D, n+1 small-strain (Gmax) speeds, in m/s.
        damping_ratio: 1-D, n+1 starting damping ratios in [0, 1); the last
            (rock) entry is kept.
        curve_strain: 1-D, at least 2 finite positive strictly increasing
            shear strains (dimensionless, not percent).
        modulus_reduction: G/Gmax in (0, 1], shape (points,) for every layer
            or (layers, points) for one curve per layer.
        curve_damping_ratio: Damping ratios in [0, 1), shaped as
            ``modulus_reduction``.
        strain_ratio: Effective/peak strain ratio in (0, 1].
        tolerance: Finite positive convergence limit (relative for G,
            absolute for damping).
        max_iterations: Whole number >= 1 of linear runs.

    Returns:
        Dict with ``shear_wave_speed_m_s`` and ``damping_ratio`` (n+1 each),
        ``effective_strain`` (n), ``strain`` and ``stress_pa`` (n, samples),
        ``iterations`` (int) and ``converged`` (bool). When not converged,
        the last properties used are returned.

    Raises:
        ValueError: An input is not finite, not real, out of its domain or of
            the wrong shape, or as ``layer_strain_stress`` raises.
        TypeError: A scalar is not a real number (booleans included).
    """
    samples, step, _, column = _padded_record(
        acceleration_m_s2, time_step_s, thickness_m, shear_wave_speed_m_s, damping_ratio, density_kg_m3)
    thickness, speed_max, damping, density = column
    layers = thickness.size
    log_strain, g_curve, xi_curve = _curves(curve_strain, modulus_reduction, curve_damping_ratio, layers)
    ratio = in_range("strain_ratio", strain_ratio, 0.0, 1.0, low_inclusive=False)
    limit = positive("tolerance", tolerance)
    count = positive("max_iterations", max_iterations)
    if not count.is_integer():
        raise ValueError(f"max_iterations must be a whole number, got {max_iterations!r}")
    g_used = np.ones(layers)
    xi_used = damping.copy()
    for iteration in range(1, int(count) + 1):
        speed = np.append(speed_max[:-1] * np.sqrt(g_used), speed_max[-1])
        strain, stress = _strain_history(samples, step, thickness, speed, xi_used, density,
                                         include_tail=True)
        effective = ratio * np.max(np.abs(strain), axis=1)
        strain, stress = strain[:, :samples.size].copy(), stress[:, :samples.size].copy()
        with np.errstate(divide="ignore"):
            log_effective = np.where(effective > 0.0, np.log10(np.maximum(effective, 1e-300)), -np.inf)
        g_new = np.array([np.interp(log_effective[m], log_strain, g_curve[m]) for m in range(layers)])
        xi_new = np.array([np.interp(log_effective[m], log_strain, xi_curve[m]) for m in range(layers)])
        converged = (_within(float(np.max(np.abs(g_new / g_used - 1.0))), limit)
                     and _within(float(np.max(np.abs(xi_new - xi_used[:-1]))), limit))
        result = {"shear_wave_speed_m_s": speed, "damping_ratio": xi_used.copy(),
                  "effective_strain": effective, "strain": strain, "stress_pa": stress,
                  "iterations": iteration, "converged": converged}
        if converged:
            break
        g_used = g_new
        xi_used = np.append(xi_new, damping[-1])
    return result
