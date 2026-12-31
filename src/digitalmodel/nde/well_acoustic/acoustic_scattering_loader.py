# ABOUTME: AcousticScatteringLoader — streams acoustic scattering simulation windows
# ABOUTME: from The Well datasets for subsea NDE validation benchmarking.
# ABOUTME: Dataset attribution: The Well — CC BY 4.0, Polymathic AI.

"""
Acoustic scattering dataset loader backed by The Well (Polymathic AI).

The Well provides physics-accurate PDE simulation datasets. The acoustic
scattering family models pressure wave propagation around obstacles —
directly applicable to ultrasonic NDE of subsea structures.

Dataset variants
----------------
basic        acoustic_scattering_discontinuous — two smoothly varying media,
                                                one discontinuous interface
maze         acoustic_scattering_maze         — labyrinthine obstacle geometries
inclusions   acoustic_scattering_inclusions   — multi-scatter inclusions fields

Attribution
-----------
The Well dataset — CC BY 4.0, Polymathic AI
https://github.com/PolymathicAI/the_well

Install
-------
pip install the_well

If the_well is not installed, WELL_AVAILABLE is False and stream_sample raises
RuntimeError with a clear install hint, but all other digitalmodel modules
continue to function normally.
"""

from __future__ import annotations

import numbers
from typing import Any

import numpy as np

# ---------------------------------------------------------------------------
# Optional dependency guard
# ---------------------------------------------------------------------------

try:
    from the_well.data import WellDataset  # type: ignore[import-untyped]

    WELL_AVAILABLE: bool = True
except ImportError:
    WELL_AVAILABLE = False
    WellDataset = None  # type: ignore[assignment,misc]


# ---------------------------------------------------------------------------
# Attribution constant (CC BY 4.0 — must be preserved in all derivative files)
# ---------------------------------------------------------------------------

THE_WELL_ATTRIBUTION: str = (
    "The Well dataset — CC BY 4.0, Polymathic AI"
    " (https://github.com/PolymathicAI/the_well)"
)

# ---------------------------------------------------------------------------
# Variant mapping
# ---------------------------------------------------------------------------

VARIANT_DATASET_MAP: dict[str, str] = {
    "basic": "acoustic_scattering_discontinuous",
    "maze": "acoustic_scattering_maze",
    "inclusions": "acoustic_scattering_inclusions",
}

VALID_VARIANTS = frozenset(VARIANT_DATASET_MAP.keys())

# Upstream README streams from the Hugging Face hub with this base path.
WELL_BASE_PATH: str = "hf://datasets/polymathic-ai/"


# ---------------------------------------------------------------------------
# Loader
# ---------------------------------------------------------------------------


class AcousticScatteringLoader:
    """Stream acoustic scattering simulation windows from The Well.

    Parameters
    ----------
    variant:
        Which acoustic scattering dataset to load.
        One of: ``"basic"``, ``"maze"``, ``"inclusions"``.
        Defaults to ``"basic"``.

    Examples
    --------
    >>> loader = AcousticScatteringLoader(variant="basic")
    >>> sample = loader.stream_sample(n_steps=10)
    >>> len(sample["frames"])
    10
    """

    def __init__(self, variant: str = "basic") -> None:
        if variant not in VALID_VARIANTS:
            raise ValueError(
                f"Unknown variant {variant!r}. "
                f"Valid variants: {sorted(VALID_VARIANTS)}"
            )
        self.variant = variant

    # ------------------------------------------------------------------
    # Public API
    # ------------------------------------------------------------------

    def dataset_kwargs(self, split: str = "train") -> dict[str, Any]:
        """Keyword arguments passed to ``the_well.data.WellDataset``."""
        return {
            "well_base_path": WELL_BASE_PATH,
            "well_dataset_name": VARIANT_DATASET_MAP[self.variant],
            "well_split_name": split,
        }

    def stream_sample(self, n_steps: int = 10) -> dict[str, Any]:
        """Stream up to *n_steps* backend windows from the dataset.

        Parameters
        ----------
        n_steps:
            Number of dataset items to collect. Defaults to 10.
            WellDataset 1.2.0 defaults to one input and one output
            timestep per item. Adjacent windows can overlap.

        Returns
        -------
        dict with keys:
            frames       unmodified backend windows
            variant      the variant name used
            dataset_name the canonical Well dataset name
            n_steps      number of windows collected
            attribution  CC BY 4.0 attribution string

        Raises
        ------
        TypeError
            When *n_steps* is not an integer (bool, float, NaN and
            numpy.timedelta64, NaT included).
        ValueError
            When *n_steps* is less than 1.
        RuntimeError
            When ``the_well`` package is not installed.
        """
        # np.timedelta64 subclasses np.signedinteger, so it passes numbers.Integral;
        # NaT then compares False with every count and the loop reads the whole split.
        if isinstance(n_steps, (bool, np.timedelta64)) or not isinstance(
            n_steps, numbers.Integral
        ):
            raise TypeError(f"n_steps must be an integer, got {n_steps!r}")
        if n_steps < 1:
            raise ValueError(f"n_steps must be at least 1, got {n_steps!r}")
        if not WELL_AVAILABLE:
            raise RuntimeError(
                "the_well package is required for AcousticScatteringLoader. "
                "Install it with: pip install the_well"
            )

        dataset_name = VARIANT_DATASET_MAP[self.variant]
        dataset = WellDataset(**self.dataset_kwargs())

        frames: list[Any] = []
        for frame in dataset:
            frames.append(frame)
            if len(frames) >= n_steps:
                break

        return {
            "frames": frames,
            "variant": self.variant,
            "dataset_name": dataset_name,
            "n_steps": len(frames),
            "attribution": THE_WELL_ATTRIBUTION,
        }
