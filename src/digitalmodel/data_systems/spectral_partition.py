# ABOUTME: Wind-sea and swell significant heights from NDBC spectral density files (#7313).
# ABOUTME: NDBC's WVHT = 4 sqrt(m0) applied to each part of the spectrum, split at a caller frequency.
"""Wind-sea and swell heights from NDBC nondirectional spectra (#7313).

NDBC computes significant wave height as ``WVHT = 4 sqrt(m0)``, with
``m0 = sum S(f) df`` over the bands of the nondirectional spectrum, and states
that it estimates wind-sea and swell heights "by applying the above process to
the respective wind-sea and swell portions of the wave spectrum" (NDBC, "How are
significant wave height, dominant period, average period, and wave steepness
calculated?", https://www.ndbc.noaa.gov/faq/wavecalc.shtml, read 27 Dec 2026).
The same page gives the summation range, 0.0325 to 0.485 Hz, with bandwidths
from 0.005 Hz at low frequencies to 0.02 Hz at high frequencies, and the peak
period as the reciprocal of the band with the largest density.

``partition_heights`` applies that relation to the bands below and at or above
a separation frequency. The separation frequency is a caller input: NDBC's own
rule for choosing it is not established here (the page does not state it).
A band is assigned whole, by its centre, to swell (centre < separation) or
wind sea (centre >= separation).

``ndbc_band_edges`` rebuilds contiguous band edges from the band centres in the
file header, each centre in the middle of its band. Starting at 0.030 Hz, the
2023 header of station 44008 gives 0.005 Hz bands to 0.095 Hz, 0.01 Hz bands to
0.355 Hz and 0.02 Hz bands to 0.495 Hz. The edges are inferred, not read: the
test that checks them is the reproduction of NDBC's reported WVHT for the same
hours from the held stdmet extract.

``read_ndbc_swden`` reads an NDBC historical spectral density file
(``<station>w<year>.txt``). The 0.0200 Hz column lies below NDBC's summation
range and is returned in ``excluded_centres_hz``, not summed.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any, Sequence

_ROOT = Path(__file__).resolve().parents[3]

NDBC_44008_SWDEN_20230101 = (
    _ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008w2023_swden_20230101.txt"
)
"""1 Jan 2023 rows of NDBC 44008w2023.txt.gz (spectral density, m2/Hz), header kept.

Source: https://www.ndbc.noaa.gov/data/historical/swden/44008w2023.txt.gz,
fetched 27 Dec 2026, sha256 74d80d82e57f62d68c4d9cdc3b67496987961ae621a297e1fb554c229622edeb,
United States Government work, public domain.
"""

NDBC_LOWEST_SUMMED_HZ = 0.0325
"""Lowest band centre in NDBC's WVHT summation (wavecalc page above)."""

NDBC_FIRST_LOWER_EDGE_HZ = 0.030
"""Lower edge of the 0.0325 Hz band: 0.0325 - 0.005 / 2 (0.005 Hz low-frequency bandwidth)."""

_MISSING = 999.0


def ndbc_band_edges(centres_hz: Sequence[float],
                    first_lower_edge_hz: float = NDBC_FIRST_LOWER_EDGE_HZ) -> list[float]:
    """Contiguous band edges with each centre in the middle of its band."""
    edges = [float(first_lower_edge_hz)]
    for centre in centres_hz:
        upper = 2.0 * float(centre) - edges[-1]
        if not upper > float(centre) > edges[-1]:
            raise ValueError(
                f"band centre {centre} Hz cannot lie in the middle of a band starting at "
                f"{edges[-1]:.6g} Hz")
        edges.append(upper)
    return edges


def read_ndbc_swden(path: str | Path,
                    first_lower_edge_hz: float = NDBC_FIRST_LOWER_EDGE_HZ) -> dict[str, Any]:
    """Read an NDBC historical spectral density file (``#YY MM DD hh mm`` then centres).

    A record with any 999.00 density is kept with ``density_m2_per_hz`` None.
    """
    lines = Path(path).read_text(encoding="utf-8").splitlines()
    header = lines[0].split()
    if header[:5] != ["#YY", "MM", "DD", "hh", "mm"]:
        raise ValueError(f"{path}: not an NDBC spectral density header")
    all_centres = [float(x) for x in header[5:]]
    keep = [i for i, c in enumerate(all_centres) if c >= NDBC_LOWEST_SUMMED_HZ]
    centres = [all_centres[i] for i in keep]
    records = []
    for line in lines[1:]:
        parts = line.split()
        if not parts or parts[0].startswith("#"):
            continue
        if len(parts) != 5 + len(all_centres):
            raise ValueError(f"{path}: row has {len(parts)} fields, header {5 + len(all_centres)}")
        yy, mo, dd, hh, mm = parts[:5]
        values = [float(parts[5 + i]) for i in keep]
        density = None if any(v >= _MISSING for v in values) else values
        records.append({"time_utc": f"{yy}-{mo}-{dd}T{hh}:{mm}:00Z",
                        "density_m2_per_hz": density})
    return {
        "centres_hz": centres,
        "edges_hz": ndbc_band_edges(centres, first_lower_edge_hz),
        "excluded_centres_hz": [c for c in all_centres if c < NDBC_LOWEST_SUMMED_HZ],
        "records": records,
    }


def _part(centres: Sequence[float], widths: Sequence[float],
          density: Sequence[float]) -> tuple[float, float | None]:
    m0 = sum(s * w for s, w in zip(density, widths))
    if not centres or max(density) <= 0.0:
        return m0, None
    peak = max(range(len(density)), key=lambda i: density[i])
    return m0, 1.0 / centres[peak]


def partition_heights(centres_hz: Sequence[float], density_m2_per_hz: Sequence[float], *,
                      separation_frequency_hz: float,
                      edges_hz: Sequence[float]) -> dict[str, Any]:
    """Total, swell and wind-sea Hs (4 sqrt(m0)) and peak periods of one spectrum."""
    if len(edges_hz) != len(centres_hz) + 1:
        raise ValueError("edges_hz must hold one more value than centres_hz")
    if len(density_m2_per_hz) != len(centres_hz):
        raise ValueError("density_m2_per_hz must hold one value per band")
    if any(s < 0.0 for s in density_m2_per_hz):
        raise ValueError("spectral density must not be negative")
    if not separation_frequency_hz > 0.0:
        raise ValueError("separation_frequency_hz must be positive")
    widths = [edges_hz[i + 1] - edges_hz[i] for i in range(len(centres_hz))]
    swell = [i for i, c in enumerate(centres_hz) if c < separation_frequency_hz]
    wind = [i for i, c in enumerate(centres_hz) if c >= separation_frequency_hz]

    def pick(index: list[int]) -> tuple[float, float | None]:
        return _part([centres_hz[i] for i in index], [widths[i] for i in index],
                     [density_m2_per_hz[i] for i in index])

    m0_swell, tp_swell = pick(swell)
    m0_wind, tp_wind = pick(wind)
    m0_total, tp_total = pick(list(range(len(centres_hz))))
    return {
        "hs_total_m": 4.0 * math.sqrt(m0_total),
        "hs_swell_m": 4.0 * math.sqrt(m0_swell),
        "hs_wind_sea_m": 4.0 * math.sqrt(m0_wind),
        "tp_total_s": tp_total,
        "tp_swell_s": tp_swell,
        "tp_wind_sea_s": tp_wind,
        "separation_frequency_hz": float(separation_frequency_hz),
        "separation_basis": "caller_frequency",
        "method": ("NDBC WVHT = 4 sqrt(m0), m0 = sum S(f) df, applied to each part "
                   "(https://www.ndbc.noaa.gov/faq/wavecalc.shtml)"),
        "not_established": ["NDBC's rule for the wind-sea/swell separation frequency"],
    }
