"""
Extractor for structural geometry from OrcaFlex models.
"""
# #5219: routed through the orcaflex_api gate instead of `import OrcFxAPI`, so
# importing this module never loads the binding before
# orcaflex_api.configure() can select the OrcaFlex version.
from digitalmodel.solvers.orcaflex.orcaflex_api import available as _orcfxapi_available
from digitalmodel.solvers.orcaflex.orcaflex_api import lazy_api as _orcfxapi_lazy_api

import math

from ..models.geometry import GeometryData, LineProfileData, KeyPointData

ofx = _orcfxapi_lazy_api() if _orcfxapi_available() else None


def extract_geometry(line: 'ofx.OrcaFlexLineObject') -> GeometryData:
    """Extracts static geometry and profiles from an OrcaFlex line."""
    if ofx is None:
        raise ImportError("OrcFxAPI is required for extraction.")

    model = line.model
    arc_lengths = list(line.NodeArclengths)
    
    # Extract static shape
    x_s = [line.StaticResult("X", ofx.oeArcLength(s)) for s in arc_lengths]
    y_s = [line.StaticResult("Y", ofx.oeArcLength(s)) for s in arc_lengths]
    z_s = [line.StaticResult("Z", ofx.oeArcLength(s)) for s in arc_lengths]

    # A NaN coordinate makes min() order-dependent, so the lowest node could
    # be missed or misplaced without a message. Refuse it instead.
    if not arc_lengths:
        raise ValueError(f"Line {getattr(line, 'Name', '?')} has no nodes")
    for name, values in (("arc length", arc_lengths), ("X", x_s), ("Y", y_s), ("Z", z_s)):
        for s, v in zip(arc_lengths, values):
            if not math.isfinite(float(v)):
                raise ValueError(
                    f"Line {getattr(line, 'Name', '?')}: static {name} is missing or "
                    f"non-finite at arc length {s}"
                )

    # Identify basic key points
    key_points = [
        KeyPointData(label="End A", arc_length_m=arc_lengths[0], x=x_s[0], y=y_s[0], z=z_s[0]),
        KeyPointData(label="End B", arc_length_m=arc_lengths[-1], x=x_s[-1], y=y_s[-1], z=z_s[-1]),
    ]
    
    # The lowest node is reported as such. It is not the touchdown point:
    # touchdown needs seabed contact, which this extractor does not read.
    low_idx = z_s.index(min(z_s))
    if 0 < low_idx < len(z_s) - 1:
        key_points.append(KeyPointData(
            label="Lowest node (static)",
            arc_length_m=arc_lengths[low_idx],
            x=x_s[low_idx], y=y_s[low_idx], z=z_s[low_idx]
        ))

    return GeometryData(
        water_depth_m=model.environment.WaterDepth,
        line_profile=LineProfileData(arc_length=arc_lengths, x=x_s, y=y_s, z=z_s),
        key_points=key_points
    )
