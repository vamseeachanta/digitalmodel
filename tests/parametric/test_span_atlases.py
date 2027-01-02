"""Reproduce both published span grids from their registered workflow inputs."""

import pandas as pd
import pytest

from digitalmodel.parametric.atlas import Atlas
from digitalmodel.parametric.build import build_atlas_from_registry
from digitalmodel.parametric.refresh import DEFAULT_ATLAS_ROOT


@pytest.mark.parametrize("workflow, rows, holdouts, max_error", [
    ("free-span-f105", 7 * 5 * 4 * 5, 17, 0.04071853),
    ("span-rectification", 5 * 5, 8, 0.00638707),
])
def test_span_atlas_matches_registry_rebuild(tmp_path, workflow, rows, holdouts, max_error):
    rebuilt = build_atlas_from_registry(workflow, atlas_root=tmp_path)
    published = Atlas.load(DEFAULT_ATLAS_ROOT, rebuilt.basename)

    assert published.surrogate_spec() == rebuilt.surrogate_spec()
    assert len(published.grid) == rows
    pd.testing.assert_frame_equal(published.grid, rebuilt.grid, rtol=1e-12, atol=0)
    for atlas in (published, rebuilt):
        assert atlas.validation["n_holdout"] == holdouts
        assert atlas.validation["undefined_errors"] == 0
        assert atlas.max_rel_error == pytest.approx(max_error, abs=5e-9)
        assert atlas.max_rel_error < atlas.validation["threshold"] == 0.10
        assert atlas.validation["passes"] is True
