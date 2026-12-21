"""The same module as ``digitalmodel.infrastructure.persistence.cache``.

This path stays importable for existing callers; the code lives in one place.
"""

import sys

from digitalmodel.infrastructure.persistence import cache

sys.modules[__name__] = cache
