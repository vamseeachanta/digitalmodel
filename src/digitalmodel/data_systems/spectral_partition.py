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

``read_ndbc_data_spec`` reads an NDBC realtime spectral file
(``<station>.data_spec``), whose rows carry the separation frequency NDBC
reports for the hour (``Sep_Freq``; "the frequency that separates wind waves
(WWH, WWP, WWD) from swell waves (SWH, SWP, SWD)", 9.999 when missing; NDBC
measurement descriptions, https://www.ndbc.noaa.gov/faq/measdes.shtml, section
"Spectral Wave Data", read 27 Dec 2026). The file prints frequencies to 0.001 Hz,
so the caller gives the band centres (for example from a historical header of the
same station) and the reader checks each against the printed value.
``compare_reported_split`` splits those spectra at the reported frequency and
counts the hours whose WVHT, SwH and WWH equal NDBC's ``<station>.spec`` values at
their 0.1 m print step. For the held 44008 excerpt they do not all agree, so the
rule NDBC uses to choose Sep_Freq, and the reason for the difference, stay not
established; the reported frequency itself is read, not derived.

``read_ndbc_swden`` reads an NDBC historical spectral density file
(``<station>w<year>.txt``). The 0.0200 Hz column lies below NDBC's summation
range and is returned in ``excluded_centres_hz``, not summed.
"""

from __future__ import annotations

import math
from numbers import Integral
from pathlib import Path
from typing import Any, Sequence

from digitalmodel.common import validate

_ROOT = Path(__file__).resolve().parents[3]

NDBC_44008_SWDEN_20230101 = (
    _ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008w2023_swden_20230101.txt"
)
"""1 Jan 2023 rows of NDBC 44008w2023.txt.gz (spectral density, m2/Hz), header kept.

Source: https://www.ndbc.noaa.gov/data/historical/swden/44008w2023.txt.gz,
fetched 27 Dec 2026, sha256 74d80d82e57f62d68c4d9cdc3b67496987961ae621a297e1fb554c229622edeb,
United States Government work, public domain.
"""

NDBC_44008_DATA_SPEC_20261227 = (
    _ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_data_spec_20261227.txt"
)
"""First 24 rows (04:20 to 15:50 UTC, 27 Dec 2026) of NDBC realtime 44008.data_spec, header kept.

Source: https://www.ndbc.noaa.gov/data/realtime2/44008.data_spec, fetched 27 Dec 2026
16:37 UTC, sha256 of the whole file e59525639cfa583f860bad972a444dbf2937ce078b278c7166b0ec7dbfeeceb0
(the realtime file is replaced as new hours arrive), United States Government work,
public domain.
"""

NDBC_44008_SPEC_20261227 = (
    _ROOT / "data" / "wave_scatter" / "series" / "ndbc_44008_spec_20261227.txt"
)
"""First 24 rows (04:10 to 15:40 UTC, 27 Dec 2026) of NDBC realtime 44008.spec, headers kept.

Source: https://www.ndbc.noaa.gov/data/realtime2/44008.spec, fetched 27 Dec 2026
16:37 UTC, sha256 of the whole file 0f0a8a1f22d282500cc15bed25e0e06e7509cd07aeb575a12a1e9f11cdafab13,
United States Government work, public domain.
"""

NDBC_SEP_FREQ_MISSING = 9.999
"""Value NDBC inserts when Sep_Freq is missing (measdes page above)."""

NDBC_LOWEST_SUMMED_HZ = 0.0325
"""Lowest band centre in NDBC's WVHT summation (wavecalc page above)."""

NDBC_HIGHEST_SUMMED_HZ = 0.485
"""Highest band centre in NDBC's WVHT summation (wavecalc page above)."""

NDBC_FIRST_LOWER_EDGE_HZ = 0.030
"""Lower edge of the 0.0325 Hz band: 0.0325 - 0.005 / 2 (0.005 Hz low-frequency bandwidth)."""

_MISSING = 999.0


def _numbers(name: str, values: Sequence[float]) -> list[float]:
    try:
        return [validate.real(name, value) for value in values]
    except TypeError as exc:
        raise ValueError(f"{name} must contain real numbers") from exc


def _lines(path: str | Path) -> list[str]:
    lines = Path(path).read_text(encoding="utf-8").splitlines()
    if not lines:
        raise ValueError(f"{path}: empty NDBC file")
    return lines


def _density(values: list[float]) -> list[float] | None:
    if any(not math.isfinite(v) or v < 0 for v in values):
        raise ValueError("spectral density must be finite and non-negative")
    return None if any(v >= _MISSING for v in values) else values


def ndbc_band_edges(centres_hz: Sequence[float],
                    first_lower_edge_hz: float = NDBC_FIRST_LOWER_EDGE_HZ) -> list[float]:
    """Contiguous band edges with each centre in the middle of its band."""
    try:
        edges = [validate.non_negative("first_lower_edge_hz", first_lower_edge_hz)]
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    for centre in _numbers("centres_hz", centres_hz):
        upper = 2.0 * centre - edges[-1]
        if not upper > centre > edges[-1]:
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
    lines = _lines(path)
    header = lines[0].split()
    if header[:5] != ["#YY", "MM", "DD", "hh", "mm"]:
        raise ValueError(f"{path}: not an NDBC spectral density header")
    all_centres = [float(x) for x in header[5:]]
    if not all(math.isfinite(c) for c in all_centres):
        raise ValueError(f"{path}: centres_hz must be finite")
    keep = [i for i, c in enumerate(all_centres) if c >= NDBC_LOWEST_SUMMED_HZ]
    keep = [i for i in keep if all_centres[i] <= NDBC_HIGHEST_SUMMED_HZ]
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
        density = _density(values)
        records.append({"time_utc": f"{yy}-{mo}-{dd}T{hh}:{mm}:00Z",
                        "density_m2_per_hz": density})
    return {
        "centres_hz": centres,
        "edges_hz": ndbc_band_edges(centres, first_lower_edge_hz),
        "excluded_centres_hz": [c for i, c in enumerate(all_centres) if i not in keep],
        "records": records,
    }


def read_ndbc_data_spec(path: str | Path, *, centres_hz: Sequence[float],
                        first_lower_edge_hz: float = NDBC_FIRST_LOWER_EDGE_HZ
                        ) -> dict[str, Any]:
    """Read an NDBC realtime spectral file: per row, time, Sep_Freq and densities.

    ``centres_hz`` are the band centres at full precision; each must lie within
    0.0005 Hz of the frequency the file prints for that band. A Sep_Freq of 9.999
    is returned as None; a record with any 999 density has ``density_m2_per_hz`` None.
    """
    centres = _numbers("centres_hz", centres_hz)
    lines = _lines(path)
    if lines[0].split()[:6] != ["#YY", "MM", "DD", "hh", "mm", "Sep_Freq"]:
        raise ValueError(f"{path}: not an NDBC realtime spectral (data_spec) header")
    records = []
    for line in lines[1:]:
        parts = line.split()
        if not parts or parts[0].startswith("#"):
            continue
        pairs = parts[6:]
        if len(pairs) != 2 * len(centres):
            raise ValueError(f"{path}: row has {len(pairs) // 2} bands, centres_hz {len(centres)}")
        values = [float(v) for v in pairs[0::2]]
        printed = [float(f.strip("()")) for f in pairs[1::2]]
        for centre, freq in zip(centres, printed):
            if abs(centre - freq) > 0.0005 + 1e-9:
                raise ValueError(
                    f"{path}: printed frequency {freq} Hz does not match band centre {centre} Hz")
        yy, mo, dd, hh, mm = parts[:5]
        sep = validate.positive("separation_frequency_hz", float(parts[5]))
        records.append({
            "time_utc": f"{yy}-{mo}-{dd}T{hh}:{mm}:00Z",
            "separation_frequency_hz": None if sep >= NDBC_SEP_FREQ_MISSING else sep,
            "density_m2_per_hz": _density(values),
        })
    return {"centres_hz": centres,
            "edges_hz": ndbc_band_edges(centres, first_lower_edge_hz),
            "records": records}


def _read_ndbc_spec_summary(path: str | Path) -> dict[str, dict[str, float | None]]:
    lines = _lines(path)
    names = lines[0].lstrip("#").split()
    if names[:5] != ["YY", "MM", "DD", "hh", "mm"] or not {"WVHT", "SwH", "WWH"} <= set(names):
        raise ValueError(f"{path}: not an NDBC realtime wave summary (spec) header")
    out = {}
    for line in lines[1:]:
        parts = line.split()
        if not parts or parts[0].startswith("#"):
            continue
        if len(parts) != len(names):
            raise ValueError(f"{path}: row has {len(parts)} fields, header {len(names)}")
        row = dict(zip(names, parts))
        key = "{}-{}-{}T{}:{}:00Z".format(*parts[:5])
        heights = {k: (None if row[k] == "MM" else validate.non_negative(k, float(row[k])))
                   for k in ("WVHT", "SwH", "WWH")}
        if key in out and out[key] != heights:
            raise ValueError(f"{path}: conflicting heights at {key}")
        out[key] = heights
    return out


def _minus_minutes(time_utc: str, minutes: int) -> str:
    from datetime import datetime, timedelta
    try:
        t = datetime.strptime(time_utc, "%Y-%m-%dT%H:%M:%SZ") - timedelta(minutes=minutes)
    except OverflowError as exc:
        raise ValueError("spec_lag_minutes moves the record outside the date range") from exc
    return t.strftime("%Y-%m-%dT%H:%M:%SZ")


def _print_step(value: float) -> float:
    # NDBC prints heights to 0.1 m; half-up rounding of the computed value
    # Remove sub-picometre band-edge roundoff before deciding a half step.
    return math.floor(round(value * 10.0, 12) + 0.5) / 10.0


def compare_reported_split(spectra: dict[str, Any], spec_path: str | Path, *,
                           spec_lag_minutes: int) -> dict[str, Any]:
    """Split each spectrum at its reported Sep_Freq and compare with NDBC's spec row.

    The spec row taken is the one ``spec_lag_minutes`` before the spectral row
    (10 min for the held 44008 files: every spectral row at :20 and :50 has a
    summary row at :10 and :40). A record without Sep_Freq, densities or a
    summary row is listed in ``unpaired_times_utc``.
    """
    if (isinstance(spec_lag_minutes, bool) or not isinstance(spec_lag_minutes, Integral)
            or spec_lag_minutes < 0):
        raise ValueError("spec_lag_minutes must be a non-negative integer")
    spec_lag_minutes = int(spec_lag_minutes)
    summary = _read_ndbc_spec_summary(spec_path)
    matched = {"WVHT": 0, "SwH": 0, "WWH": 0}
    rows, unpaired = [], []
    for rec in spectra["records"]:
        reported = summary.get(_minus_minutes(rec["time_utc"], spec_lag_minutes))
        if (rec["separation_frequency_hz"] is None or rec["density_m2_per_hz"] is None
                or reported is None or None in reported.values()):
            unpaired.append(rec["time_utc"])
            continue
        split = partition_heights(spectra["centres_hz"], rec["density_m2_per_hz"],
                                  separation_frequency_hz=rec["separation_frequency_hz"],
                                  edges_hz=spectra["edges_hz"])
        computed = {"WVHT": split["hs_total_m"], "SwH": split["hs_swell_m"],
                    "WWH": split["hs_wind_sea_m"]}
        for key in matched:
            matched[key] += _print_step(computed[key]) == reported[key]
        rows.append({"time_utc": rec["time_utc"],
                     "separation_frequency_hz": rec["separation_frequency_hz"],
                     "computed_m": computed, "reported_m": reported})
    paired = len(rows)
    reproduced = paired > 0 and all(v == paired for v in matched.values())
    return {
        "paired": paired,
        "unpaired_times_utc": unpaired,
        "matched_at_print_step": matched,
        "rows": rows,
        "status": "reproduced" if reproduced else "not_reproduced",
        "separation_basis": "ndbc_reported_sep_freq",
        "not_established": [
            "NDBC's rule for choosing Sep_Freq",
            "why the split of the printed spectrum differs from NDBC's SwH and WWH",
        ],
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
    centres_hz = _numbers("centres_hz", centres_hz)
    density_m2_per_hz = _numbers("density_m2_per_hz", density_m2_per_hz)
    edges_hz = _numbers("edges_hz", edges_hz)
    if edges_hz and edges_hz[0] < 0:
        raise ValueError("edges_hz must start at a non-negative frequency")
    try:
        separation_frequency_hz = validate.finite("separation_frequency_hz", separation_frequency_hz)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if len(edges_hz) != len(centres_hz) + 1:
        raise ValueError("edges_hz must hold one more value than centres_hz")
    if len(density_m2_per_hz) != len(centres_hz):
        raise ValueError("density_m2_per_hz must hold one value per band")
    if len(centres_hz) == 0:
        raise ValueError("centres_hz must contain at least one band")
    if any(not math.isfinite(c) or c <= 0.0 for c in centres_hz):
        raise ValueError("centres_hz must be finite and positive")
    if not all(math.isfinite(edge) for edge in edges_hz):
        raise ValueError("edges_hz must be finite")
    for i, centre in enumerate(centres_hz):
        if not edges_hz[i] < centre < edges_hz[i + 1]:
            raise ValueError(f"edges_hz must strictly bracket centres_hz[{i}]")
    if any(not math.isfinite(s) or s < 0.0 for s in density_m2_per_hz):
        raise ValueError("density_m2_per_hz must be finite and non-negative")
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
