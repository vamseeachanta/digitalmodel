"""
Extractor for analysis results from OrcaFlex models.
"""
# #5219: routed through the orcaflex_api gate instead of `import OrcFxAPI`, so
# importing this module never loads the binding before
# orcaflex_api.configure() can select the OrcaFlex version.
from digitalmodel.solvers.orcaflex.orcaflex_api import available as _orcfxapi_available
from digitalmodel.solvers.orcaflex.orcaflex_api import lazy_api as _orcfxapi_lazy_api

import numpy as np
from ..models.results import StaticResultsData, DynamicResultsData, EnvelopeData, TimeSeriesData
from .model_units import compound, model_units

ofx = _orcfxapi_lazy_api() if _orcfxapi_available() else None


def extract_static_results(
    line: 'ofx.OrcaFlexLineObject', force_units: str = None, length_units: str = None
) -> StaticResultsData:
    """Extracts equilibrium results.

    Values are in the model's units. Units come from the caller or the model
    general data; a unit given by neither is reported as ``"unknown"``.
    """
    if ofx is None:
        raise ImportError("OrcFxAPI is required for extraction.")

    arc_lengths = list(line.NodeArclengths)
    
    # End tensions
    end_tensions = {
        "End A": line.StaticResult("Effective Tension", ofx.oeArcLength(arc_lengths[0])),
        "End B": line.StaticResult("Effective Tension", ofx.oeArcLength(arc_lengths[-1]))
    }
    
    # Static profiles
    te_s = [line.StaticResult("Effective Tension", ofx.oeArcLength(s)) for s in arc_lengths]
    bm_s = [line.StaticResult("Bend Moment", ofx.oeArcLength(s)) for s in arc_lengths]

    units = model_units(_line_model(line), force=force_units, length=length_units)

    return StaticResultsData(
        end_tensions_kn=end_tensions,
        tension_profile={"arc_length": arc_lengths, "tension": te_s},
        bm_profile={"arc_length": arc_lengths, "bm": bm_s},
        force_units=units["force"],
        length_units=units["length"],
    )


def extract_dynamic_results(
    line: 'ofx.OrcaFlexLineObject', period: int = None,
    force_units: str = None, length_units: str = None,
) -> DynamicResultsData:
    """Extracts dynamic envelopes and key time histories using vectorized calls.

    Units come from the caller or the model general data; a unit given by
    neither is reported as ``"unknown"``.
    """
    if ofx is None:
        raise ImportError("OrcFxAPI is required for extraction.")
    
    if period is None:
        period = ofx.pnDynamic

    model = line.model
    units = model_units(model, force=force_units, length=length_units)
    force_u = units["force"]
    moment_u = compound(force_u, times=units["length"])
    arc_lengths = list(line.NodeArclengths)
    
    # Vectorized RangeGraph extraction
    rg_te = line.RangeGraph("Effective Tension", period)
    te_s, te_max, te_min = range_graph_envelope(rg_te, arc_lengths, "Effective Tension")

    rg_bm = line.RangeGraph("Bend Moment", period)
    bm_s, bm_max, bm_min = range_graph_envelope(rg_bm, arc_lengths, "Bend Moment")

    # Envelopes
    envelopes = [
        EnvelopeData(id="te_envelope", label="Effective Tension",
                     arc_length=te_s, max_values=te_max, min_values=te_min, units=force_u,
                     length_units=units["length"]),
        EnvelopeData(id="bm_envelope", label="Bending Moment",
                     arc_length=bm_s, max_values=bm_max, min_values=bm_min, units=moment_u,
                     length_units=units["length"])
    ]

    # Governing location for tension: the arc length of the largest maximum
    # tension, read on the range graph's own arc-length axis.
    governing_idx = int(np.argmax(te_max))
    governing_s = te_s[governing_idx]
    
    # Extract time history at governing location
    times = list(model.SampleTimes(period))
    te_ts = list(line.TimeHistory("Effective Tension", period, objectExtra=ofx.oeArcLength(governing_s)))
    length_label = "" if units["length"] == "unknown" else units["length"]
    
    time_series = [
        TimeSeriesData(id="te_governing", label=f"Te @ {governing_s:.1f}{length_label}",
                       t=times, values=te_ts, units=force_u, arc_length_m=governing_s,
                       length_units=units["length"])
    ]

    return DynamicResultsData(
        ramp_end_time_s=model.general.RampDuration,
        time_series=time_series,
        envelopes=envelopes
    )


def range_graph_envelope(rg: object, node_arc_lengths: list, label: str):
    """Return ``(arc_length, max, min)`` of a range graph, checked.

    The arc-length axis is the range graph's own ``X``. When ``X`` gives no
    values, the node arc lengths are used, and only when their count equals
    the number of range graph points. A count mismatch or a missing or
    non-finite value raises ``ValueError``: a NaN maximum would otherwise be
    taken as the governing point by ``numpy.argmax``, and a shorter axis
    would pair a value with the wrong arc length.
    """
    try:
        x = [float(v) for v in rg.X]
    except (AttributeError, TypeError):
        x = []
    maxima = [float(v) for v in rg.Max]
    minima = [float(v) for v in rg.Min]
    if not x:
        x = [float(v) for v in node_arc_lengths]
    if not maxima or not (len(x) == len(maxima) == len(minima)):
        raise ValueError(
            f"{label} range graph has {len(maxima)} maxima and {len(minima)} minima "
            f"against {len(x)} arc lengths; the envelope cannot be placed on the line"
        )
    bad = [s for s, hi, lo in zip(x, maxima, minima)
           if not (np.isfinite(s) and np.isfinite(hi) and np.isfinite(lo))]
    if bad:
        raise ValueError(
            f"{label} range graph has a missing or non-finite value at arc length {bad[0]}"
        )
    return x, maxima, minima


def _line_model(line: object):
    try:
        return line.model
    except Exception:
        return None
