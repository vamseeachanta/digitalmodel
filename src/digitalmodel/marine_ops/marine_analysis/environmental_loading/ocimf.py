"""Deprecated alias of the canonical OCIMF environmental loading module.

The implementation lives in
``digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf``.
This path previously held a duplicated copy of that module (#1823); importing
it now returns the canonical module object, so classes, functions and module
attributes are identical under both paths. New code should import from
``marine_engineering``.
"""

import sys
import warnings

from digitalmodel.marine_ops.marine_engineering.environmental_loading import (
    ocimf as _canonical,
)

warnings.warn(
    "digitalmodel.marine_ops.marine_analysis.environmental_loading.ocimf is "
    "deprecated; import from "
    "digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf",
    DeprecationWarning,
    stacklevel=2,
)

sys.modules[__name__] = _canonical
