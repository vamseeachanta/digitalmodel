"""RAO adapters exposing a complex transfer ``H(dof, omega, heading)``.

Two providers implement the same tiny interface the reconstruction core needs:

- :class:`GridRAO` — wraps a parsed ``DisplacementRAO`` grid (from
  ``unified_rao_reader``) and does **complex** (amplitude * e^{i*phase}) bilinear
  interpolation over (frequency, heading). Interpolating the complex value, not
  raw degrees, avoids phase-wraparound artefacts. Phase is normalised to the
  canonical lead convention (:mod:`.conventions`) on construction.
- :class:`AnalyticRAO` — closed-form ``H`` callables per DOF, for tests and for
  a quick idealised asset without a solver file.

Consuming ``DisplacementRAO`` directly (not ``rao_interpolator.interpolate_2d``)
sidesteps the ``UnifiedRAOData`` vs ``rao_processor.RAOData`` shape mismatch.
"""

from __future__ import annotations

from typing import Callable, Dict

import numpy as np

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import (
    finite, finite_values, non_negative, non_negative_values,
)

from .conventions import RAOSource, normalize_phase_deg
from .models import DOF_NAMES


def _dof_name(dof: object) -> str:
    """Accept only a named motion degree of freedom."""
    if not isinstance(dof, str) or dof not in DOF_NAMES:
        raise ValueError(f"unknown dof {dof!r}; expected one of {DOF_NAMES}")
    return dof


def _interp_complex(
    freqs: np.ndarray, headings: np.ndarray, grid: np.ndarray,
    omega: float, heading: float,
) -> complex:
    """Bilinear interpolation of a complex (n_freq, n_head) grid.

    Flat extrapolation outside range (np.interp semantics); ``GridRAO.H``
    refuses such queries before calling this (#7107). Single-heading grids
    interpolate over frequency only.
    """
    def _interp_freq(col: np.ndarray) -> complex:
        re = np.interp(omega, freqs, col.real)
        im = np.interp(omega, freqs, col.imag)
        return complex(re, im)

    if headings.size == 1:
        return _interp_freq(grid[:, 0])

    # bracket heading (no periodic wrap; RAO heading axis assumed monotonic)
    h = float(np.clip(heading, headings[0], headings[-1]))
    j = int(np.searchsorted(headings, h))
    if j <= 0:
        return _interp_freq(grid[:, 0])
    if j >= headings.size:
        return _interp_freq(grid[:, -1])
    h0, h1 = headings[j - 1], headings[j]
    c0 = _interp_freq(grid[:, j - 1])
    c1 = _interp_freq(grid[:, j])
    w = 0.0 if h1 == h0 else (h - h0) / (h1 - h0)
    return (1.0 - w) * c0 + w * c1


class GridRAO:
    """Complex transfer built from a parsed ``DisplacementRAO`` grid."""

    def __init__(self, displacement_rao, source: RAOSource, *, mirror_xz: bool = False):
        """Wrap a ``DisplacementRAO`` with a known ``RAOSource``.

        Supply nonempty vectors of nonnegative frequencies (rad/s) and
        headings (deg). Each DOF needs one amplitude and phase (deg) per
        frequency and heading, in that axis order. All entries must be
        finite unmasked real numbers. ``mirror_xz`` is a Python boolean.

        Headings are assumed to be in the *going-to* convention consistent with
        the forecast components (convert with
        :func:`.conventions.heading_going_to_deg` at ingest if the source reports
        "coming-from"). Axes are sorted ascending so the interpolation's
        ``np.interp``/``searchsorted`` assumptions always hold.

        ``mirror_xz`` (default off, #7107 F7) is for a hull symmetric about its
        xz plane with the RAO origin on the centreline. The reflection
        y -> -y sends heading beta to -beta and keeps surge, heave and pitch,
        while sway, roll and yaw change sign (derived here)::

            H(omega, -beta) = +H(omega, beta)   surge, heave, pitch
            H(omega, -beta) = -H(omega, beta)   sway, roll, yaw

        The grid must run from 0 to 180 deg, ends included, so the mirrored grid
        covers -180 to 180 deg without a gap; 180 to 360 deg is then reached by
        the 360 deg shift of :meth:`H`. The symmetry itself is the caller's
        statement about the hull and is not checked.
        """
        if not isinstance(source, RAOSource):
            raise ValueError(f"source must be a RAOSource, got {source!r}")
        if not isinstance(mirror_xz, bool):
            raise ValueError(f"mirror_xz must be True or False, got {mirror_xz!r}")
        rao = displacement_rao
        freqs = non_negative_values("RAO frequencies", rao.frequencies)
        headings = finite_values("RAO headings", rao.headings)
        for name, axis in (("frequencies", freqs), ("headings", headings)):
            if axis.ndim != 1 or not axis.size:
                raise ValueError(f"RAO {name} must be a nonempty vector")
        fo = np.argsort(freqs)                               # ascending order
        ho = np.argsort(headings)
        self.freqs = freqs[fo]
        self.headings = headings[ho]
        self.source = source
        self._H: Dict[str, np.ndarray] = {}
        shape = (freqs.size, headings.size)
        for dof in DOF_NAMES:
            d = rao.get_dof_data(dof)
            amplitude = finite_values(f"RAO {dof} amplitude", d.amplitude)
            phase = finite_values(f"RAO {dof} phase", d.phase)
            if amplitude.shape != shape or phase.shape != shape:
                raise ValueError(f"RAO {dof} amplitude and phase must each have shape {shape}")
            phase_rad = np.deg2rad(normalize_phase_deg(phase, source))
            grid = amplitude * np.exp(1j * phase_rad)
            self._H[dof] = grid[np.ix_(fo, ho)]
        self.mirror_xz = mirror_xz
        if mirror_xz:
            self._mirror()

    def _mirror(self) -> None:
        """Extend a 0-180 deg grid to -180-180 deg by the xz-plane sign rule."""
        h = self.headings
        if not (h.size >= 2 and abs(h[0]) <= 1e-9 and abs(h[-1] - 180.0) <= 1e-9
                and np.all(h >= -1e-9) and np.all(h <= 180.0 + 1e-9)):
            raise ValueError(
                "mirror_xz needs a heading grid from 0 to 180 deg, ends included; "
                f"got [{h[0]:.6g}, {h[-1]:.6g}] deg with {h.size} headings")
        port = np.flatnonzero(h > 1e-9)[::-1]
        self.headings = np.concatenate([-h[port], h])
        for dof, grid in self._H.items():
            sign = -1.0 if dof in _XZ_ODD_DOFS else 1.0
            self._H[dof] = np.concatenate([sign * grid[:, port], grid], axis=1)

    @classmethod
    def from_unified(cls, unified, source: RAOSource, *,
                     mirror_xz: bool = False) -> "GridRAO":
        if not unified.has_displacement():
            raise ValueError("UnifiedRAOData has no displacement RAO")
        return cls(unified.displacement, source, mirror_xz=mirror_xz)

    @classmethod
    def from_file(cls, file_path: str, source: RAOSource, *,
                  mirror_xz: bool = False) -> "GridRAO":
        from digitalmodel.marine_ops.marine_analysis.unified_rao_reader import (
            read_rao_file,
        )
        unified = read_rao_file(file_path)
        return cls.from_unified(unified, source, mirror_xz=mirror_xz)

    def H(self, dof: str, omega: float, heading: float = 0.0) -> complex:
        """Complex transfer at ``omega`` (rad/s) and ``heading`` (deg, going-to).

        Fail-closed (#7107): a frequency outside the grid's frequency range, or a
        heading outside its heading range after a shift of one turn (+/-360 deg),
        raises ``ValueError``. The edge value is not held: a 180 deg component on
        a 0-90 deg grid would otherwise take the 90 deg transfer. Equality with an
        end node is judged to 1e-9 relative to the node value.
        """
        try:
            w = finite("wave frequency", omega)
            h = finite("wave heading", heading)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if np.ma.is_masked(omega) or np.ma.is_masked(heading):
            raise ValueError("wave frequency and heading must be unmasked")
        if not _on_axis(w, self.freqs):
            raise ValueError(
                f"wave frequency {omega!r} rad/s is outside the RAO grid "
                f"[{self.freqs[0]:.6g}, {self.freqs[-1]:.6g}] rad/s (no extrapolation)")
        for cand in (h, h - 360.0, h + 360.0):
            if _on_axis(cand, self.headings):
                break
        else:
            raise ValueError(
                f"wave heading {heading!r} deg is outside the RAO grid "
                f"[{self.headings[0]:.6g}, {self.headings[-1]:.6g}] deg, also after a "
                f"shift of 360 deg (no extrapolation)")
        return _interp_complex(self.freqs, self.headings, self._H[dof], w, cand)


#: DOFs that change sign under the reflection y -> -y (#7107 F7).
_XZ_ODD_DOFS = frozenset({"sway", "roll", "yaw"})


def _on_axis(value: float, axis: np.ndarray) -> bool:
    """True when ``value`` lies within the ascending ``axis``, ends included."""
    return within_limit(float(axis[0]), value) and within_limit(value, float(axis[-1]))


class AnalyticRAO:
    """Closed-form transfer: ``callables[dof](omega, heading) -> complex``.

    Missing DOFs return ``0`` (no response). Amplitudes are motion-per-unit-wave
    (m/m for translations, deg/m for rotations); phase is the canonical lead.
    """

    def __init__(self, callables: Dict[str, Callable[[float, float], complex]]):
        self._c = dict(callables)

    def H(self, dof: str, omega: float, heading: float = 0.0) -> complex:
        """Evaluate a DOF_NAMES entry at nonnegative omega (rad/s) and heading (deg).

        Both coordinates must be finite real scalars. A supplied callable
        must return an unmasked finite real or complex scalar.
        """
        _dof_name(dof)
        omega = non_negative("omega", omega)
        heading = finite("heading", heading)
        if dof not in self._c:
            return 0j
        response = self._c[dof](omega, heading)
        name = f"RAO for {dof}"
        if np.ma.is_masked(response):
            raise ValueError(f"{name} is masked at {omega} rad/s")
        if np.iscomplexobj(response) and np.ndim(response) == 0:
            return complex(finite(name, response.real), finite(name, response.imag))
        # Preserve the original type for real validation. True.real is 1.
        return complex(finite(name, response))
