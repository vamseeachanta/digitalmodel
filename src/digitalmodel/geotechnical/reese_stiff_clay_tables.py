# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Representative k and eps50 for stiff clay, by average undrained strength.

These are the Reese, Cox and Koop (1975) tables that FHWA-SA-91-048 (COM624P
manual, August 1993) prints as Table 3.2 (k) and Table 3.3 (eps50) on page
331, as recorded in ``data/lateral_pile/sources.yml``. The values were first
taken from three public restatements that agree, and were then read first-hand
from the manual (PDF page 353, SHA-256 dbe590e3...c5243a4, read 26 Dec 2026):

- Caltrans, Geotechnical Design Parameters for p-y Curves (September 2026),
  Table 4: eps50 by average su in lbf/ft^2 (citing the LPILE Technical Manual);
- OpenSeesPy documentation, ReeseStiffClayBelowWS: static k and eps50 by
  average su in ton/ft^2 (linking the FHWA manual, p. 328);
- Bentley STAAD Foundation Advanced help, Soil Section page, Tables 1 and 2:
  eps50, static k_s and cyclic k_c by average su in kip/ft^2 (from USACE
  EI 02C097).

Average su bands 0.5-1, 1-2 and 2-4 ton/ft^2 (1000-2000, 2000-4000 and
4000-8000 lbf/ft^2): static k 500, 1000 and 2000 lb/in^3; cyclic k 200, 400
and 800 lb/in^3; eps50 0.007, 0.005 and 0.004. The manual prints the cyclic
k in Table 3.2; of the restatements only the Bentley page has it. The Table
3.2 footnote computes the average shear strength to a depth of 5 pile
diameters, as half the maximum principal stress difference in an
unconsolidated undrained triaxial test; ``table_average_su_kpa`` gives that
average for a layered profile.

The tables give one value per band and are not interpolated. They do not say
which band owns a shared edge (1 and 2 ton/ft^2); this module gives it to the
lower-strength band (assumed). An edge is matched with
``math.isclose(rel_tol=1e-9)``, so a strength built in kPa from decimal steps
counts as on it. Outside 0.5-4 ton/ft^2 the values are not established and
the lookup refuses.

Accepted input: ``average_su_kpa`` a finite positive real scalar (checked with
``digitalmodel.common.validate.positive``) within the table; ``loading`` the
text "static" or "cyclic". Units: kPa in, k in kN/m^3. Conversions use the
exact definitions 1 lbf = 4.4482216152605 N, 1 ft = 0.3048 m, 1 in = 0.0254 m.
"""

from __future__ import annotations

import math

from digitalmodel.common.validate import non_negative, positive

_LBF_N = 4.4482216152605
PSF_KPA = _LBF_N / 0.3048 ** 2 / 1000.0   # 1 lbf/ft^2 in kPa
PCI_KN_M3 = _LBF_N / 0.0254 ** 3 / 1000.0  # 1 lbf/in^3 in kN/m^3

BAND_EDGES_PSF = (1000.0, 2000.0, 4000.0, 8000.0)
K_STATIC_PCI = (500.0, 1000.0, 2000.0)
K_CYCLIC_PCI = (200.0, 400.0, 800.0)
EPS50 = (0.007, 0.005, 0.004)
LOADINGS = ("static", "cyclic")


def _band(average_su_kpa: object) -> int:
    """Index of the su band; a shared edge belongs to the lower band."""
    su = positive("average_su_kpa", average_su_kpa)
    edges = [edge * PSF_KPA for edge in BAND_EDGES_PSF]

    def on(edge: float) -> bool:
        return math.isclose(su, edge, rel_tol=1e-9)

    if not (on(edges[0]) or on(edges[-1]) or edges[0] < su < edges[-1]):
        raise ValueError(
            f"average_su_kpa must be within {edges[0]:.4f}-{edges[-1]:.4f} kPa "
            f"(0.5-4 ton/ft^2); outside it the table values are not established, "
            f"got {su!r}")
    for index, upper in enumerate(edges[1:]):
        if su < upper or on(upper):
            return index
    raise AssertionError("unreachable")  # pragma: no cover


def reese_stiff_clay_k_kn_m3(average_su_kpa: object, *, loading: str = "static") -> float:
    """Representative k (kN/m^3) for stiff clay below water, static or cyclic."""
    if not isinstance(loading, str) or loading not in LOADINGS:
        raise ValueError(f"loading must be 'static' or 'cyclic', got {loading!r}")
    table = K_STATIC_PCI if loading == "static" else K_CYCLIC_PCI
    return table[_band(average_su_kpa)] * PCI_KN_M3


def reese_stiff_clay_eps50(average_su_kpa: object) -> float:
    """Representative eps50 (strain at half the peak deviator stress) for stiff clay."""
    return EPS50[_band(average_su_kpa)]


def table_average_su_kpa(layers: object, *, diameter_m: object) -> float:
    """Average su (kPa) from the mudline to 5 pile diameters (Table 3.2 footnote).

    ``layers`` are mappings with ``top_m``, ``bottom_m`` and ``su_kpa``, in
    depth order from 0 m and contiguous, each su uniform over its layer. The
    profile must reach 5 b; below that depth the strength does not count.
    """
    b = positive("diameter_m", diameter_m)
    depth = 5.0 * b
    rows = list(layers)  # type: ignore[call-overload]
    if not rows:
        raise ValueError("layers needs at least one layer")
    total = 0.0
    previous = 0.0
    for index, row in enumerate(rows):
        top = non_negative(f"layers[{index}].top_m", row["top_m"])
        bottom = positive(f"layers[{index}].bottom_m", row["bottom_m"])
        su = positive(f"layers[{index}].su_kpa", row["su_kpa"])
        if index == 0 and top != 0.0:
            raise ValueError(f"layers must start at 0 m (the mudline), got top_m {top!r}")
        if not math.isclose(top, previous, rel_tol=0.0, abs_tol=1e-9):
            raise ValueError(f"layers must be contiguous: layer {index} starts at {top!r} m, "
                             f"the layer above ends at {previous!r} m")
        if not bottom > top:
            raise ValueError(f"layers[{index}] bottom_m must exceed top_m")
        total += su * max(0.0, min(bottom, depth) - top)
        previous = bottom
    if previous < depth and not math.isclose(previous, depth, rel_tol=1e-9):
        raise ValueError(f"profile ends at {previous!r} m, above 5 b = {depth!r} m; the "
                         f"Table 3.2 average is not established")
    return total / depth
