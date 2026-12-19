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
    te_max = list(rg_te.Max)
    te_min = list(rg_te.Min)
    
    rg_bm = line.RangeGraph("Bend Moment", period)
    bm_max = list(rg_bm.Max)
    bm_min = list(rg_bm.Min)
    
    # Envelopes
    envelopes = [
        EnvelopeData(id="te_envelope", label="Effective Tension", 
                     arc_length=arc_lengths, max_values=te_max, min_values=te_min, units=force_u,
                     length_units=units["length"]),
        EnvelopeData(id="bm_envelope", label="Bending Moment", 
                     arc_length=arc_lengths, max_values=bm_max, min_values=bm_min, units=moment_u,
                     length_units=units["length"])
    ]
    
    # Find governing location for tension
    governing_idx = int(np.argmax(te_max))
    governing_s = arc_lengths[governing_idx]
    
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


def _line_model(line: object):
    try:
        return line.model
    except Exception:
        return None
