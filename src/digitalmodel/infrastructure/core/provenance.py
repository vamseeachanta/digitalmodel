"""The same module as ``digitalmodel.infrastructure.persistence.provenance``.

This path stays importable for existing callers; the code lives in one place.
"""

import sys

from digitalmodel.infrastructure.persistence import provenance

sys.modules[__name__] = provenance
