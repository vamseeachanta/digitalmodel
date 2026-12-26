"""Hand-checked two-barrier check per well state on synthetic states (#3831)."""

import datetime

import numpy as np
import pytest

from digitalmodel.well.barriers.two_barrier import (
    BarrierElement, BarrierEnvelope, TwoBarrierCriteria, WellState,
    assess_well_states,
)

CRIT = TwoBarrierCriteria(2, "synthetic screening criteria")


def env(name, *elements):
    return BarrierEnvelope(name, tuple(BarrierElement(e, ok) for e, ok in elements))


DRILLING = WellState("drilling", (
    env("primary", ("mud column", True)),
    env("secondary", ("casing", True), ("casing cement", True), ("BOP", True)),
))


def test_two_independent_verified_envelopes_pass():
    r = assess_well_states([DRILLING], CRIT)
    assert r.passes and r.failed_states == ()
    s = r.states[0]
    assert s.passes and s.defects == () and s.qualified_envelopes == ("primary", "secondary")
    assert s.rejected_envelopes == () and s.shared_elements == ()


def test_unverified_element_rejects_envelope_and_state():
    state = WellState("production", (
        env("primary", ("tubing", True), ("DHSV", False)),
        env("secondary", ("casing", True), ("wellhead", True)),
    ))
    r = assess_well_states([DRILLING, state], CRIT)
    assert not r.passes and r.failed_states == ("production",)
    s = r.states[1]
    assert s.defects == ("envelope_count",) and s.qualified_envelopes == ("secondary",)
    assert s.rejected_envelopes == (("primary", ("DHSV",)),)


def test_shared_element_is_not_independent():
    # Casing sits in both envelopes: two envelopes but one common element.
    state = WellState("shut-in", (
        env("primary", ("tubing", True), ("casing", True)),
        env("secondary", ("casing", True), ("wellhead", True)),
    ))
    s = assess_well_states([state], CRIT).states[0]
    assert not s.passes and s.defects == ("shared_element",)
    assert s.shared_elements == ("casing",)


def test_single_envelope_fails_and_one_required_passes():
    state = WellState("tripping", (env("primary", ("mud column", True)),))
    assert assess_well_states([state], CRIT).states[0].defects == ("envelope_count",)
    one = TwoBarrierCriteria(np.int32(1), "caller policy for this state")
    assert assess_well_states([state], one).passes


def test_extra_rejected_envelope_does_not_fail_qualified_pair():
    state = WellState("drilling", DRILLING.envelopes + (env("tertiary", ("cap", False)),))
    s = assess_well_states([state], CRIT).states[0]
    assert s.passes and s.rejected_envelopes == (("tertiary", ("cap",)),)


def test_numpy_bool_verified_accepted():
    state = WellState("w", (env("a", ("x", np.bool_(True))), env("b", ("y", np.True_))))
    assert assess_well_states([state], CRIT).passes


BAD_COUNT = [0, -1, 2.5, 2.0, True, np.bool_(True), float("nan"), float("inf"), None,
             "2", 2 + 0j, datetime.timedelta(1), datetime.datetime(2026, 1, 1)]


@pytest.mark.parametrize("bad", BAD_COUNT)
def test_criteria_refuse_bad_count(bad):
    with pytest.raises((TypeError, ValueError)):
        TwoBarrierCriteria(bad, "basis")


@pytest.mark.parametrize("basis", ["", "  ", None, 3])
def test_criteria_require_basis(basis):
    with pytest.raises(ValueError):
        TwoBarrierCriteria(2, basis)


@pytest.mark.parametrize("bad", [1, 0, None, "True", float("nan"), 1.0, 1 + 0j,
                                 np.int32(1), datetime.timedelta(0)])
def test_element_refuses_non_boolean_verified(bad):
    with pytest.raises(ValueError):
        BarrierElement("casing", bad)


@pytest.mark.parametrize("name", ["", " ", None, 3, float("nan"), True])
def test_names_must_be_text(name):
    with pytest.raises(ValueError):
        BarrierElement(name, True)
    with pytest.raises(ValueError):
        BarrierEnvelope(name, (BarrierElement("x", True),))
    with pytest.raises(ValueError):
        WellState(name, (env("a", ("x", True)),))


def test_malformed_structures_refused():
    with pytest.raises(ValueError):
        BarrierEnvelope("a", ())                                   # no element
    with pytest.raises(ValueError):
        BarrierEnvelope("a", (("x", True),))                       # not an element
    with pytest.raises(ValueError):
        BarrierEnvelope("a", (BarrierElement("x", True),) * 2)     # duplicate element
    with pytest.raises(ValueError):
        WellState("s", ())                                         # no envelope
    with pytest.raises(ValueError):
        WellState("s", (env("a", ("x", True)), env("a", ("y", True))))  # duplicate
    with pytest.raises(ValueError):
        WellState("s", ("primary",))
    with pytest.raises(ValueError):
        assess_well_states([], CRIT)
    with pytest.raises(ValueError):
        assess_well_states([DRILLING, DRILLING], CRIT)             # duplicate state
    with pytest.raises(ValueError):
        assess_well_states(["drilling"], CRIT)
    with pytest.raises(TypeError):
        assess_well_states([DRILLING], (2, "basis"))


# --- Follow-up to PR 6915 (after-merge read) ---------------------------------

def test_element_unverified_in_one_envelope_is_unverified_in_all():
    # Casing is unverified in B, so the same casing cannot qualify A: only C
    # qualifies, 1 < 2 required.
    state = WellState("s", (
        env("A", ("tubing", True), ("casing", True)),
        env("B", ("casing", False), ("wellhead", True)),
        env("C", ("BOP", True), ("mud", True)),
    ))
    s = assess_well_states([state], CRIT).states[0]
    assert not s.passes and s.defects == ("envelope_count",)
    assert s.qualified_envelopes == ("C",)
    assert s.rejected_envelopes == (("A", ("casing",)), ("B", ("casing",)))


def test_conflicting_numpy_bool_flags_also_reject():
    state = WellState("s", (
        env("A", ("casing", np.True_)), env("B", ("casing", np.False_), ("x", True)),
    ))
    s = assess_well_states([state], TwoBarrierCriteria(np.int64(1), "b")).states[0]
    assert not s.passes and s.qualified_envelopes == ()
    assert s.defects == ("envelope_count",)


def test_extra_overlapping_envelope_does_not_fail_required_one():
    one = TwoBarrierCriteria(1, "caller policy")
    alone = WellState("s", (env("B", ("casing", True), ("BOP", True)),))
    assert assess_well_states([alone], one).passes
    more = WellState("s", alone.envelopes + (env("C", ("casing", True), ("wellhead", True)),))
    s = assess_well_states([more], one).states[0]
    assert s.passes and s.defects == () and s.independent_envelopes == ("B",)
    assert s.shared_elements == ("casing",)          # still reported


def test_disjoint_pair_passes_despite_third_overlapping_envelope():
    state = WellState("s", (
        env("A", ("mud", True)),
        env("B", ("casing", True), ("BOP", True)),
        env("C", ("casing", True), ("wellhead", True)),
    ))
    s = assess_well_states([state], CRIT).states[0]
    assert s.passes and s.defects == () and s.independent_envelopes == ("A", "B")
    without_c = WellState("s", state.envelopes[:2])
    assert assess_well_states([without_c], CRIT).passes


def test_disjoint_set_found_when_not_first_in_order():
    # A overlaps B and C; B and C are disjoint: the search must skip A.
    state = WellState("s", (
        env("A", ("casing", True), ("BOP", True)),
        env("B", ("casing", True)),
        env("C", ("BOP", True)),
    ))
    s = assess_well_states([state], CRIT).states[0]
    assert s.passes and s.independent_envelopes == ("B", "C")


def test_shared_element_only_when_no_disjoint_set():
    # Three qualified envelopes, each pair shares one name: no disjoint pair.
    state = WellState("s", (
        env("A", ("x", True), ("y", True)),
        env("B", ("y", True), ("z", True)),
        env("C", ("z", True), ("x", True)),
    ))
    s = assess_well_states([state], CRIT).states[0]
    assert not s.passes and s.defects == ("shared_element",)
    assert s.shared_elements == ("x", "y", "z") and s.independent_envelopes == ()
    three = TwoBarrierCriteria(np.uint8(3), "b")
    four = TwoBarrierCriteria(4, "b")
    assert assess_well_states([state], three).states[0].defects == ("shared_element",)
    assert assess_well_states([state], four).states[0].defects == ("envelope_count",)


def test_huge_numpy_required_is_count_defect_without_search():
    big = TwoBarrierCriteria(np.uint64(np.iinfo(np.uint64).max), "b")
    s = assess_well_states([DRILLING], big).states[0]
    assert s.defects == ("envelope_count",) and s.independent_envelopes == ()
