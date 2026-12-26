"""fatpack as a cross-check-only counting path (#5772).

The fatpack path must satisfy the counting contract on every contract signal
and give the same (range, mean, count) table as the production pyLife path.
It is never a production path. Tests that run fatpack skip when it is absent.
"""

import numpy as np
import pytest

from digitalmodel.fatigue.counting_contract import (
    CONTRACT_EXACT,
    CONTRACT_SIGNALS,
    COUNTING_PATHS,
    CROSS_CHECK_PATHS,
    ResidualPolicy,
    check_counting_contract,
    check_exact_distribution,
)


def test_fatpack_is_registered_as_cross_check_only():
    path = CROSS_CHECK_PATHS["fatpack_core"]
    assert path.residual_policy is ResidualPolicy.RETAIN
    assert path.contract_status == "cross-check only"
    assert "fatpack_core" not in COUNTING_PATHS
    assert path.damage_entry_points == ()


def test_registering_the_path_does_not_import_fatpack():
    import sys

    if "fatpack" in sys.modules:
        pytest.skip("fatpack already imported by another test")
    assert CROSS_CHECK_PATHS["fatpack_core"].module == "fatpack"
    assert "fatpack" not in sys.modules


def _aggregate(result):
    table = {}
    for r, m, c in zip(result.ranges, result.means, result.counts):
        key = (round(float(r), 9), round(float(m), 9))
        table[key] = table.get(key, 0.0) + float(c)
    return table


def test_hand_derived_astm_table():
    pytest.importorskip("fatpack")
    result = CROSS_CHECK_PATHS["fatpack_core"].count(CONTRACT_EXACT["signal"])
    assert check_exact_distribution(result, CONTRACT_EXACT["expected"]) == []


@pytest.mark.parametrize("signal_key", sorted(CONTRACT_SIGNALS))
def test_contract_and_agreement_with_pylife(signal_key):
    pytest.importorskip("fatpack")
    signal = CONTRACT_SIGNALS[signal_key]
    ours = COUNTING_PATHS["pylife_4pt"].count(signal)
    theirs = CROSS_CHECK_PATHS["fatpack_core"].count(signal)
    assert check_counting_contract(theirs, signal, ResidualPolicy.RETAIN) == []
    assert np.sum(theirs.counts) == pytest.approx(np.sum(ours.counts), abs=1e-9)
    assert _aggregate(theirs) == pytest.approx(_aggregate(ours), abs=1e-9)


def test_short_signal_gives_empty_count():
    pytest.importorskip("fatpack")
    result = CROSS_CHECK_PATHS["fatpack_core"].count([1.0])
    assert result.ranges.size == 0
