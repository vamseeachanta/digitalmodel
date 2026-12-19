"""Parametric CAD generators for standard and generic part families.

``generate(family, **params)`` builds a solid with build123d (optional dependency,
imported only when a part is built); ``expected_volume(family, **params)`` gives the
closed-form volume without the kernel. Standard sizes come from ``standards``.
"""

from .families import GENERATORS, expected_volume, generate
from .standards import heavy_hex_nut_dims, weld_neck_dims

__all__ = ["GENERATORS", "expected_volume", "generate", "heavy_hex_nut_dims", "weld_neck_dims"]
