# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""F14 (#7109): an unhashable VLP regime is an unknown regime, not a TypeError."""

import pytest

from digitalmodel.production_engineering.method_selector import (
    assess_vlp_selection,
    select_vlp_correlation,
)


@pytest.mark.parametrize("regime", [["screening"], {"screening": 1}, {"screening"}])
def test_unhashable_regime_is_refused_as_unknown(regime):
    with pytest.raises(ValueError, match="Unknown VLP regime"):
        select_vlp_correlation(regime, {"phase": "oil"})
    with pytest.raises(ValueError, match="Unknown VLP regime"):
        assess_vlp_selection(regime, {"phase": "oil"})
