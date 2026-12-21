"""The same module as ``digitalmodel.gis.layers.raster_layer``.

This path stays importable for existing callers; the code lives in one place.
"""

import sys

from digitalmodel.gis.layers import raster_layer

sys.modules[__name__] = raster_layer
