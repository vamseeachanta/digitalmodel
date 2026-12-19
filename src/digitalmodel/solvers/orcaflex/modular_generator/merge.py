"""Name-keyed list merge with whole-object replacement.

The rule and its code are in ``solvers/orcaflex/model_merge.py`` (#4962). How a
list without ``Name`` entries is treated (replaced whole) is a local
convenience; whether OrcaFlex does the same is not established.
"""

from __future__ import annotations

from ..model_merge import merge_named_objects as merge_named_lists

__all__ = ["merge_named_lists"]
