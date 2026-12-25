"""Water labels for the buoyancy helpers (#6055).

Before the fix any label but the exact string "saltwater" fell through to
fresh water (62.4 lb/ft3) with no warning. Sea water is 64 lb/ft3 and fresh
water 62.4 lb/ft3 (USNA EN400, Ch. 1-2).
"""

import numpy as np
import pytest

from digitalmodel.naval_architecture.fundamentals import (
    displaced_volume_to_weight_lt,
)
from digitalmodel.naval_architecture.hydrostatics import (
    buoyant_force,
    submerged_volume,
)

SALT_LABELS = ["saltwater", "seawater", "SALTWATER", "Sea Water", " sea ", "salt", "sw"]
FRESH_LABELS = ["freshwater", "FreshWater", "fresh water", "fresh", "fw"]
BAD_LABELS = ["brackish", "", "salt-ish", "water", None, float("nan"), np.int32(1), 1]


@pytest.mark.parametrize("label", SALT_LABELS)
def test_salt_synonyms_use_sea_water(label):
    assert buoyant_force(1000.0, water=label) == pytest.approx(64000.0)
    assert submerged_volume(1000.0, water=label) == pytest.approx(35000.0)
    assert displaced_volume_to_weight_lt(35000.0, water=label) == pytest.approx(1000.0)


@pytest.mark.parametrize("label", FRESH_LABELS)
def test_fresh_synonyms_use_fresh_water(label):
    assert buoyant_force(1000.0, water=label) == pytest.approx(62400.0)
    assert submerged_volume(1000.0, water=label) == pytest.approx(1000.0 * 2240.0 / 62.4)
    assert displaced_volume_to_weight_lt(35000.0, water=label) == pytest.approx(975.0)


@pytest.mark.parametrize("label", BAD_LABELS)
def test_unrecognised_label_is_refused(label):
    for call in (
        lambda: buoyant_force(1000.0, water=label),
        lambda: submerged_volume(1000.0, water=label),
        lambda: displaced_volume_to_weight_lt(35000.0, water=label),
    ):
        with pytest.raises(ValueError, match="water"):
            call()


def test_defaults_unchanged():
    assert buoyant_force(1000.0) == pytest.approx(64000.0)
    assert submerged_volume(1000.0) == pytest.approx(35000.0)
    assert displaced_volume_to_weight_lt(35000.0) == pytest.approx(1000.0)


def test_numpy_volume_and_label_together():
    assert buoyant_force(np.float64(1000.0), water=np.str_("seawater")) == pytest.approx(64000.0)
    assert submerged_volume(np.int32(1000), water="sea") == pytest.approx(35000.0)
    with pytest.raises(ValueError):
        buoyant_force(float("nan"), water="seawater")
