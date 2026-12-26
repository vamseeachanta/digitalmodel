# ABOUTME: Checks AcousticScatteringLoader against the upstream the_well API:
# ABOUTME: WellDataset keyword names and WELL_DATASETS names (issue #6284).
"""Upstream-contract tests for AcousticScatteringLoader.

The pinned names below are read from the_well 1.2.0 (PyPI):
``the_well/data/datasets.py`` (``WellDataset.__init__``) and
``the_well/data/utils.py`` (``WELL_DATASETS``). The last two tests check the
real package and are skipped when it is not installed.
"""

from __future__ import annotations

import inspect
import math
from pathlib import Path
from unittest.mock import patch

import numpy as np
import pytest

from digitalmodel.nde.well_acoustic import acoustic_scattering_loader as mod

ROOT = Path(__file__).resolve().parents[2]

UPSTREAM_ACOUSTIC_DATASETS = {
    "acoustic_scattering_maze",
    "acoustic_scattering_inclusions",
    "acoustic_scattering_discontinuous",
}


class _UpstreamSignatureWellDataset:
    """Stub with the keyword names of the_well 1.2.0 WellDataset (no **kwargs)."""

    def __init__(
        self,
        path=None,
        normalization_path=None,
        well_base_path=None,
        well_dataset_name=None,
        well_split_name=None,
        include_filters=[],  # noqa: B006 - 1.2.0 uses list defaults
        exclude_filters=[],  # noqa: B006
        use_normalization=False,
        normalization_type=None,
        max_rollout_steps=100,
        n_steps_input=1,
        n_steps_output=1,
        min_dt_stride=1,
        max_dt_stride=1,
        flatten_tensors=True,
        restrict_num_trajectories=None,
        restrict_num_samples=None,
        restriction_seed=0,
        cache_small=True,
        max_cache_size=1e9,
        return_grid=True,
        normalize_time_grid=True,
        boundary_return_type="padding",
        full_trajectory_mode=False,
        start_output_steps_at_t=-1,
        name_override=None,
        transform=None,
        min_std=1e-4,
        storage_options=None,
    ):
        assert path is not None or (
            well_base_path is not None and well_dataset_name is not None
        ), "Must specify path or well_base_path and well_dataset_name"
        self.well_dataset_name = well_dataset_name
        self.well_split_name = well_split_name

    def __iter__(self):
        return iter(range(20))


def _stream(variant: str = "basic", n_steps=3):
    with (
        patch.object(mod, "WELL_AVAILABLE", True),
        patch.object(mod, "WellDataset", _UpstreamSignatureWellDataset),
    ):
        return mod.AcousticScatteringLoader(variant=variant).stream_sample(n_steps)


@pytest.mark.parametrize("variant", sorted(mod.VALID_VARIANTS))
def test_stream_sample_uses_upstream_keywords(variant):
    sample = _stream(variant)
    assert sample["n_steps"] == 3
    assert sample["frames"] == [0, 1, 2]


@pytest.mark.parametrize("variant", sorted(mod.VALID_VARIANTS))
def test_variant_maps_to_upstream_dataset_name(variant):
    assert mod.VARIANT_DATASET_MAP[variant] in UPSTREAM_ACOUSTIC_DATASETS


def test_numpy_integer_n_steps_accepted():
    assert _stream(n_steps=np.int32(4))["n_steps"] == 4


@pytest.mark.parametrize(
    "bad",
    [
        0,
        -1,
        math.nan,
        2.5,
        True,
        "3",
        None,
        np.timedelta64("NaT"),
        np.timedelta64(3, "s"),
    ],
)
def test_invalid_n_steps_rejected(bad):
    with pytest.raises((ValueError, TypeError), match="n_steps"):
        _stream(n_steps=bad)


@pytest.mark.parametrize(
    "bad",
    [
        np.timedelta64("NaT"),
        np.timedelta64(3, "s"),
        np.timedelta64(3),
        np.timedelta64(0),
        np.timedelta64(-1, "D"),
        np.datetime64("2026-12-24"),
        np.float64("nan"),
        np.bool_(True),
        np.array(3),
    ],
)
def test_numpy_non_integer_n_steps_type_error(bad):
    # np.timedelta64 subclasses np.signedinteger, so numbers.Integral accepts it;
    # NaT compares False with every count, so the loop would read the whole split.
    with pytest.raises(TypeError, match="n_steps"):
        _stream(n_steps=bad)


@pytest.mark.parametrize(
    ("count", "expected"),
    [
        (np.int8(1), 1),
        (np.int64(4), 4),
        (np.uint8(20), 20),
        (np.uint64(2**64 - 1), 20),
    ],
)
def test_numpy_integer_n_steps_counts(count, expected):
    # The stub holds 20 items, so a larger request returns all 20.
    assert _stream(n_steps=count)["n_steps"] == expected


def test_numpy_unsigned_zero_n_steps_value_error():
    with pytest.raises(ValueError, match="n_steps"):
        _stream(n_steps=np.uint8(0))


def test_public_text_matches_upstream():
    """Pack row and module docstring describe the 1.2.0 keywords and dataset card."""
    pack = (ROOT / "src/digitalmodel/nde/docs/agent-pack.md").read_text(encoding="utf-8")
    row = next(
        line
        for line in pack.splitlines()
        if line.startswith("| backend compatibility |")
    )
    assert "Code uses dataset_name and split" not in row
    assert "open integration defect" not in row
    assert "well_split_name" in row
    # Upstream card: two smoothly varying sub-domains, one discontinuous interface.
    assert "piecewise-constant" not in mod.__doc__
    assert "two smoothly varying media" in mod.__doc__


def test_real_welldataset_accepts_loader_keywords():
    well_data = pytest.importorskip("the_well.data")
    signature = inspect.signature(well_data.WellDataset.__init__)
    loader = mod.AcousticScatteringLoader()
    signature.bind(None, **loader.dataset_kwargs())


def test_real_well_datasets_contain_mapped_names():
    utils = pytest.importorskip("the_well.data.utils")
    assert set(mod.VARIANT_DATASET_MAP.values()) <= set(utils.WELL_DATASETS)
