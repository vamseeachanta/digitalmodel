# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""estimate_opex accepts a host-type string as estimate_capex does (#7104, F1)."""

import pytest

from digitalmodel.field_development.capex_estimator import estimate_capex
from digitalmodel.field_development.concept_selection import HostType
from digitalmodel.field_development.opex_estimator import estimate_opex


def test_string_host_type_gives_the_enum_result():
    by_name = estimate_opex("TLP", 100_000, 5)
    by_enum = estimate_opex(HostType.TLP, 100_000, 5)
    assert by_name == by_enum
    assert by_name.host_type is HostType.TLP
    # The CAPEX estimator already coerces the same string.
    assert estimate_capex("TLP", 100_000, 900).host_type is HostType.TLP


def test_unknown_host_type_raises_value_error_like_capex():
    with pytest.raises(ValueError, match="not a valid HostType"):
        estimate_capex("Barge", 100_000, 900)
    with pytest.raises(ValueError, match="not a valid HostType"):
        estimate_opex("Barge", 100_000, 5)
