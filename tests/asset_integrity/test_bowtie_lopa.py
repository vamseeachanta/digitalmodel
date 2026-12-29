"""Bow-tie LOPA tests (#3841); every PFD and frequency is an invented example input.

Hand calculations (per year unless stated):

Base case (issue #3841 first slice), top event loss of containment:
    T1 overpressure, F = 0.1; alarm + operator PFD 0.1 (PT-1, operator);
       high-pressure trip SIF PFD 0.01 (PT-2, LS-1, SDV-1)
       f_T1 = 0.1 x 0.1 x 0.01 = 1.0e-4
    T2 corrosion leak, F = 0.02; inspection PFD 0.1
       f_T2 = 0.02 x 0.1 = 2.0e-3
    f_top = 1.0e-4 + 2.0e-3 = 2.1e-3; T2 share = 2.0e-3 / 2.1e-3 = 95.24 %
    C1 jet fire: ignition 0.1 (modifier, not a barrier); gas detection + ESD 0.1
       f_C1 = 2.1e-3 x 0.1 x 0.1 = 2.1e-5

Shared transmitter (PT-1 on alarm and SIF): only the SIF (lower PFD) is credited.
    f_T1 = 0.1 x 0.01 = 1.0e-3; f_top = 3.0e-3; f_C1 = 3.0e-3 x 0.1 x 0.1 = 3.0e-5

Second threat set (T2 with F = 0.05):
    f_T1 = 1.0e-4; f_T2 = 0.05 x 0.1 = 5.0e-3; f_top = 5.1e-3
    T2 share = 5.0e-3 / 5.1e-3 = 98.04 %; f_C1 = 5.1e-3 x 0.1 x 0.1 = 5.1e-5
    f_tol = 1e-5: required PFD = 1e-5 / 5.1e-5 = 0.19608 >= 0.1, so
    classify_sil gives SIL.NONE: risk reduction of 5.1 is needed, below the
    SIL 1 band (RRF 10 to 100); a SIF is still needed (required PFD < 1).

Required SIL (issue second test): T1 without SIF, 0.1 x 0.1 = 1.0e-2;
    f_tol = 5e-5 -> required PFD = 5e-5 / 1e-2 = 5.0e-3 -> SIL 2 band [1e-3, 1e-2).
    1oo1, lambda_du = 2e-6 /h, ti = 8760 h: PFDavg = 2e-6 x 8760 / 2 = 8.76e-3
       > 5.0e-3 -> fail (although SIL 2 by band).
    ti = 4380 h: PFDavg = 4.38e-3 <= 5.0e-3 -> pass;
       f_T1 = 0.1 x 0.1 x 4.38e-3 = 4.38e-5.

BPCS cap: IEC 61511-1 (2016) BPCS layer RRF <= 10, so a claimed PFD 0.01 is
    credited at 0.1: f_T1 = 0.1 x 0.1 = 1.0e-2.
"""

from __future__ import annotations

import datetime
import math
from pathlib import Path

import numpy as np
import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.asset_integrity.safety_case import (
    BowTie,
    MajorAccidentHazard,
    analyse_bowtie,
    load_lopa_criteria,
    required_sif,
    to_major_accident_hazard,
)
from digitalmodel.subsea.hipps.sil_analysis import SIL, pfd_avg_1oo1

EXAMPLE = (
    Path(__file__).resolve().parents[2]
    / "examples"
    / "asset_integrity"
    / "bowtie_loss_of_containment.yml"
)
BASIS = "Invented example input, not cited failure data"


def base_data(t2_frequency: float = 0.02, alarm_elements=("PT-1", "operator")):
    return {
        "top_event": "Loss of containment (invented example)",
        "threats": [
            {
                "threat_id": "T1",
                "description": "Overpressure",
                "frequency_per_year": 0.1,
                "frequency_basis": BASIS,
            },
            {
                "threat_id": "T2",
                "description": "Corrosion leak",
                "frequency_per_year": t2_frequency,
                "frequency_basis": BASIS,
            },
        ],
        "consequences": [
            {
                "consequence_id": "C1",
                "description": "Jet fire",
                "modifiers": [
                    {"name": "Ignition", "probability": 0.1, "basis": BASIS}
                ],
            }
        ],
        "barriers": [
            {
                "barrier_id": "B1",
                "name": "High-pressure alarm and operator response",
                "side": "preventive",
                "path": "T1",
                "pfd": 0.1,
                "pfd_basis": BASIS,
                "elements": list(alarm_elements),
            },
            {
                "barrier_id": "B2",
                "name": "High-pressure trip SIF",
                "side": "preventive",
                "path": "T1",
                "pfd": 0.01,
                "pfd_basis": BASIS,
                "elements": ["PT-2", "LS-1", "SDV-1"],
            },
            {
                "barrier_id": "B3",
                "name": "Inspection programme",
                "side": "preventive",
                "path": "T2",
                "pfd": 0.1,
                "pfd_basis": BASIS,
            },
            {
                "barrier_id": "B4",
                "name": "Gas detection and ESD",
                "side": "mitigative",
                "path": "C1",
                "pfd": 0.1,
                "pfd_basis": BASIS,
                "elements": ["GD-1", "ESD-LS", "ESDV-1"],
            },
        ],
    }


def credit(result, barrier_id):
    return next(c for c in result.barrier_credits if c.barrier_id == barrier_id)


# -- item 2: LOPA arithmetic --------------------------------------------------


def test_issue_first_slice_hand_values():
    """f_T1 = 1.0e-4, f_T2 = 2.0e-3, f_top = 2.1e-3 (T2 95.24 %), f_C1 = 2.1e-5."""
    result = analyse_bowtie(BowTie.model_validate(base_data()))
    t1, t2 = result.threats
    assert t1.frequency_per_year == pytest.approx(1.0e-4)
    assert t2.frequency_per_year == pytest.approx(2.0e-3)
    assert result.top_event_frequency_per_year == pytest.approx(2.1e-3)
    assert t2.share == pytest.approx(2.0e-3 / 2.1e-3)
    assert round(100 * t2.share, 2) == 95.24
    assert t1.share + t2.share == pytest.approx(1.0)
    assert result.governing_threat_id == "T2"
    (c1,) = result.consequences
    assert c1.frequency_per_year == pytest.approx(2.1e-5)
    assert c1.modifier_product == pytest.approx(0.1)
    assert [c.barrier_id for c in result.barrier_credits if c.credited] == [
        "B1",
        "B2",
        "B3",
        "B4",
    ]
    assert result.unprotected_paths == ()


def test_second_threat_set_share_and_consequence():
    """F2 = 0.05: f_T2 = 5.0e-3, f_top = 5.1e-3, share 98.04 %, f_C1 = 5.1e-5."""
    result = analyse_bowtie(BowTie.model_validate(base_data(t2_frequency=0.05)))
    assert result.threats[1].frequency_per_year == pytest.approx(5.0e-3)
    assert result.top_event_frequency_per_year == pytest.approx(5.1e-3)
    assert round(100 * result.threats[1].share, 2) == 98.04
    assert result.consequences[0].frequency_per_year == pytest.approx(5.1e-5)


def test_modifiers_are_not_reported_as_barriers():
    """Ignition 0.1 is an enabling condition: kept apart from barrier credits."""
    result = analyse_bowtie(BowTie.model_validate(base_data()))
    c1 = result.consequences[0]
    assert [m.name for m in c1.modifiers] == ["Ignition"]
    assert c1.credited_barrier_ids == ("B4",)
    assert "Ignition" not in {c.name for c in result.barrier_credits}


# -- item 3: independence and credit rules ------------------------------------


def test_shared_element_credits_lower_pfd_only():
    """PT-1 on both: SIF 0.01 credited, alarm not; f_T1 1e-3, f_top 3e-3, f_C1 3e-5."""
    data = base_data(alarm_elements=("PT-1", "operator"))
    data["barriers"][1]["elements"] = ["PT-1", "LS-1", "SDV-1"]
    result = analyse_bowtie(BowTie.model_validate(data))
    alarm, sif = credit(result, "B1"), credit(result, "B2")
    assert sif.credited and sif.credited_pfd == 0.01
    assert not alarm.credited and alarm.credited_pfd is None
    assert alarm.shared_elements == ("PT-1",)
    assert alarm.conflicts_with == "B2"
    assert "PT-1" in alarm.reason
    assert result.threats[0].frequency_per_year == pytest.approx(1.0e-3)
    assert result.top_event_frequency_per_year == pytest.approx(3.0e-3)
    assert result.consequences[0].frequency_per_year == pytest.approx(3.0e-5)


def test_shared_valve_across_top_event_counts_once():
    """PR #8750 hand case: 0.1/yr × 0.01 = 0.001/yr, so PFD ≤ 1e-4/0.001."""
    data = base_data()
    data["threats"] = data["threats"][:1]
    data["consequences"][0].update(
        modifiers=[], tolerable_frequency_per_year=1e-4, tolerable_basis=BASIS
    )
    _, trip, _, isolation = data["barriers"]
    isolation.update(pfd=0.01, elements=["SDV-1"])
    data["barriers"] = [isolation, trip]

    result = analyse_bowtie(BowTie.model_validate(data))
    assert credit(result, "B2").credited
    mitigation = credit(result, "B4")
    assert not mitigation.credited
    assert mitigation.shared_elements == ("SDV-1",)
    assert mitigation.conflicts_with == "B2"
    (path,) = result.consequences
    assert path.unprotected
    assert path.frequency_per_year == pytest.approx(1e-3)
    assert path.sif_requirement.sif_needed
    assert path.sif_requirement.required_pfd == 0.1
    assert path.sif_requirement.check(0.1).meets
    assert not path.sif_requirement.check(0.1001).meets


def test_independent_mitigation_still_credited_after_shared_valve():
    """Only B2 and B4 count, even though the dependent B5 claims a lower PFD."""
    data = base_data()
    data["threats"] = data["threats"][:1]
    _, trip, _, isolation = data["barriers"]
    shared = dict(isolation, barrier_id="B5", elements=["SDV-1", "GD-1"], pfd=0.01)
    data["barriers"] = [trip, shared, isolation]
    result = analyse_bowtie(BowTie.model_validate(data))
    assert credit(result, "B5").conflicts_with == "B2"
    (path,) = result.consequences
    assert path.credited_barrier_ids == ("B4",)
    # 0.1/yr × 0.01 trip × 0.1 ignition × 0.1 independent isolation.
    assert path.frequency_per_year == pytest.approx(1e-5)


def test_mitigation_cannot_reuse_failed_initiator():
    """A failed valve cannot isolate. Only ignition reduces 0.1/yr to 0.01/yr."""
    data = base_data()
    data["threats"] = data["threats"][:1]
    data["threats"][0]["initiating_elements"] = ["ESDV-1"]
    data["barriers"] = data["barriers"][-1:]
    result = analyse_bowtie(BowTie.model_validate(data))
    mitigation = credit(result, "B4")
    assert not mitigation.credited
    assert mitigation.shared_elements == ("ESDV-1",)
    assert "initiating cause" in mitigation.reason
    assert result.consequences[0].frequency_per_year == pytest.approx(0.01)


def test_same_valve_in_both_trips_withholds_isolation_credit():
    data = base_data()
    data["barriers"][2].update(name="T2 trip", elements=["SDV-1"])
    data["barriers"][-1]["elements"] = ["SDV-1"]
    result = analyse_bowtie(BowTie.model_validate(data))
    assert credit(result, "B4").conflicts_with == "B2, B3"
    assert not credit(result, "B4").credited
    # Only ignition reduces the combined top-event rate.
    assert result.top_event_frequency_per_year == pytest.approx(2.1e-3)
    assert result.consequences[0].frequency_per_year == pytest.approx(2.1e-4)


@pytest.mark.parametrize("reverse", [False, True])
def test_sum_mitigated_threats_before_checking_target(reverse):
    """SDV-1 has already failed on T1 but can still isolate T2."""
    data = base_data()
    data["threats"][0]["frequency_per_year"] = 0.8
    data["barriers"][-1]["elements"] = ["SDV-1"]
    data["consequences"][0].update(
        tolerable_frequency_per_year=9e-5, tolerable_basis=BASIS
    )
    if reverse:
        data["threats"].reverse()
    result = analyse_bowtie(BowTie.model_validate(data))
    # T1 contributes 0.8 × 0.1 × 0.01 × 0.1 = 8e-5/yr.
    # T2 contributes 0.02 × 0.1 × 0.1 × 0.1 = 2e-5/yr.
    (path,) = result.consequences
    assert path.frequency_per_year == pytest.approx(1e-4)
    assert path.sif_requirement.sif_needed
    assert path.sif_requirement.required_pfd == pytest.approx(0.9)
    assert path.sif_requirement.check(0.9).meets
    assert not path.sif_requirement.check(0.91).meets
    isolation = credit(result, "B4")
    assert isolation.credited_pfd is None
    assert dict(isolation.credited_pfd_by_threat) == {"T1": None, "T2": 0.1}
    assert isolation.conflicts_with == "B2"
    hazard = to_major_accident_hazard(
        result, "C1", hazard_id="LOC-JF", fatalities_per_event=1.0,
        consequence_basis=BASIS, responsible_roles=("Process safety engineer",),
    )
    assert "Gas detection and ESD (T2 only)" in hazard.barriers


def shared_sdv_data():
    """One SDV-1 closes on the T1 trip, the T2 trip and the ESD isolation."""
    return {
        "top_event": "LOC",
        "threats": [
            {"threat_id": "T1", "description": "Blocked outlet",
             "frequency_per_year": 0.1, "frequency_basis": BASIS},
            {"threat_id": "T2", "description": "CV fails open",
             "frequency_per_year": 0.2, "frequency_basis": BASIS},
        ],
        "consequences": [
            {"consequence_id": "C1", "description": "Jet fire",
             "modifiers": [{"name": "Ignition", "probability": 0.1, "basis": BASIS}],
             "tolerable_frequency_per_year": 1e-5, "tolerable_basis": BASIS},
        ],
        "barriers": [
            {"barrier_id": "P1", "name": "HP trip T1", "side": "preventive",
             "path": "T1", "pfd": 0.01, "pfd_basis": BASIS,
             "elements": ["PT-1", "SDV-1"]},
            {"barrier_id": "P2", "name": "HP trip T2", "side": "preventive",
             "path": "T2", "pfd": 0.01, "pfd_basis": BASIS,
             "elements": ["PT-2", "SDV-1"]},
            {"barrier_id": "M1", "name": "ESD isolation", "side": "mitigative",
             "path": "C1", "pfd": 0.1, "pfd_basis": BASIS,
             "elements": ["GD-1", "SDV-1"]},
        ],
    }


def test_shared_sdv_uncredited_on_every_threat_gives_one_record():
    """M1 is not credited on T1 (P1 holds SDV-1) nor on T2 (P2 holds it).

    f_top = 0.1 x 0.01 + 0.2 x 0.01 = 3.0e-3/yr; f_C1 = 3.0e-3 x 0.1
    = 3.0e-4/yr; required PFD = 1e-5 / 3.0e-4 = 0.0333 (SIL 1).
    """
    result = analyse_bowtie(BowTie.model_validate(shared_sdv_data()))
    assert result.top_event_frequency_per_year == pytest.approx(3.0e-3)
    path = result.consequences[0]
    assert path.frequency_per_year == pytest.approx(3.0e-4)
    assert path.unprotected
    assert path.sif_requirement.required_pfd == pytest.approx(1 / 30)
    assert path.sif_requirement.sil == SIL.SIL1
    m1 = credit(result, "M1")
    assert not m1.credited
    assert m1.shared_elements == ("SDV-1",)
    assert m1.conflicts_with == "P1, P2"
    assert m1.reason == (
        "T1: not credited: shares SDV-1 with credited P1; "
        "T2: not credited: shares SDV-1 with credited P2"
    )


@pytest.mark.parametrize("order", [("SDV-1", "SDV-2"), ("SDV-2", "SDV-1")])
def test_mitigation_conflicts_name_the_barrier_holding_each_valve(order):
    """M1 needs SDV-1 and SDV-2. On T1 they are held by P1 and P3, on T2
    by P2 and P4. Each valve is attributed to its own holder.

    f_T1 = 0.1 x 0.01 x 0.01 = 1e-5/yr; f_T2 = 0.2 x 0.01 x 0.01 = 2e-5/yr;
    f_top = 3e-5/yr; M1 not credited, so f_C1 = 3e-5 x 0.1 = 3.0e-6/yr.
    """
    data = shared_sdv_data()
    p1, p2, mitigation = data["barriers"]
    data["barriers"] += [
        dict(p1, barrier_id="P3", elements=["SDV-2"]),
        dict(p2, barrier_id="P4", elements=["SDV-2"]),
    ]
    mitigation["elements"] = list(order)
    result = analyse_bowtie(BowTie.model_validate(data))
    assert result.top_event_frequency_per_year == pytest.approx(3.0e-5)
    assert result.consequences[0].frequency_per_year == pytest.approx(3.0e-6)
    m1 = credit(result, "M1")
    assert not m1.credited
    assert set(m1.conflicting_barrier_ids) == {"P1", "P2", "P3", "P4"}
    assert set(m1.conflicts_with.split(", ")) == {"P1", "P2", "P3", "P4"}
    t1, t2 = m1.reason.split("; ")
    for text, holders in ((t1, {"SDV-1": "P1", "SDV-2": "P3"}),
                          (t2, {"SDV-1": "P2", "SDV-2": "P4"})):
        for valve, holder in holders.items():
            assert f"{valve} with credited {holder}" in text
        assert text.count("with credited") == 2


@pytest.mark.parametrize("reverse", [False, True])
def test_consequence_coverage_follows_each_threat(reverse):
    data = shared_sdv_data()
    _, p2, m1 = data["barriers"]
    p2["elements"] = ["SDV-2"]
    if reverse:
        data["threats"].reverse()

    # Only T2 can use M1. (0.001 + 0.002 x 0.1) x 0.1 = 0.00012/yr.
    partial = analyse_bowtie(BowTie.model_validate(data))
    (path,) = partial.consequences
    assert path.frequency_per_year == pytest.approx(1.2e-4)
    assert path.credited_barrier_ids == ()
    assert path.unprotected and partial.unprotected_paths == ("C1",)

    # Only T1 can use M2. (0.001 x 0.1 + 0.002 x 0.1) x 0.1 = 0.00003/yr.
    data["barriers"].append(
        dict(m1, barrier_id="M2", name="Second ESD", elements=["SDV-2"])
    )
    result = analyse_bowtie(BowTie.model_validate(data))
    (covered,) = result.consequences
    assert covered.frequency_per_year == pytest.approx(3e-5)
    assert covered.credited_barrier_ids == ()
    assert not covered.unprotected
    assert result.unprotected_paths == ()
    assert path.unprotected_threat_ids == ("T1",)
    assert covered.unprotected_threat_ids == ()
    assert dict(credit(result, "M1").credited_pfd_by_threat) == {"T1": None, "T2": 0.1}
    assert dict(credit(result, "M2").credited_pfd_by_threat) == {"T1": 0.1, "T2": None}


@pytest.mark.parametrize("bad", [np.timedelta64(1), np.complex128(1 + 2j)])
def test_analysis_refuses_numeric_coercion_before_credit(bad):
    data = shared_sdv_data()
    data["barriers"][0]["pfd"] = bad
    with pytest.raises(ValidationError, match="pfd"):
        analyse_bowtie(data)
    criteria = load_lopa_criteria().model_dump()
    criteria["values"]["bpcs_max_rrf"]["value"] = bad
    with pytest.raises(ValidationError, match="bpcs_max_rrf"):
        analyse_bowtie(shared_sdv_data(), criteria)


def test_uncredited_bpcs_mitigation_for_different_reasons_is_merged():
    """M1 (BPCS, claimed PFD 0.01 below the cap) fails on T1 as part of the
    cause and on T2 because P2 holds SDV-1: no credit either way, one record.

    f_top = 0.1 + 0.2 x 0.01 = 0.102/yr; f_C1 = 0.102 x 0.1 = 1.02e-2/yr.
    """
    data = shared_sdv_data()
    del data["barriers"][0]
    data["threats"][0]["initiating_elements"] = ["SDV-1"]
    data["barriers"][-1] |= {"bpcs": True, "pfd": 0.01}
    result = analyse_bowtie(BowTie.model_validate(data))
    assert result.consequences[0].frequency_per_year == pytest.approx(1.02e-2)
    m1 = credit(result, "M1")
    assert not m1.credited
    assert m1.conflicts_with == "P2"
    assert "T1: not credited: shares SDV-1 with the initiating cause" in m1.reason


def test_shared_element_on_mitigative_path():
    """Two mitigative barriers share ESD-LS: only PFD 0.05 credited.

    f_C1 = 2.1e-3 x 0.1 x 0.05 = 1.05e-5 (not 2.1e-3 x 0.1 x 0.05 x 0.1).
    """
    data = base_data()
    data["barriers"].append(
        {
            "barrier_id": "B5",
            "name": "Deluge",
            "side": "mitigative",
            "path": "C1",
            "pfd": 0.05,
            "pfd_basis": BASIS,
            "elements": ["ESD-LS", "DV-1"],
        }
    )
    result = analyse_bowtie(BowTie.model_validate(data))
    assert result.consequences[0].frequency_per_year == pytest.approx(1.05e-5)
    assert not credit(result, "B4").credited
    assert credit(result, "B4").shared_elements == ("ESD-LS",)


def test_barrier_sharing_initiating_cause_element_not_credited():
    """Alarm uses the failed control loop BPCS-1: not credited.

    f_T1 = 0.1 x 0.01 = 1.0e-3.
    """
    data = base_data(alarm_elements=("BPCS-1", "operator"))
    data["threats"][0]["initiating_elements"] = ["BPCS-1"]
    result = analyse_bowtie(BowTie.model_validate(data))
    alarm = credit(result, "B1")
    assert not alarm.credited
    assert alarm.shared_elements == ("BPCS-1",)
    assert "initiating cause" in alarm.reason
    assert result.threats[0].frequency_per_year == pytest.approx(1.0e-3)


def test_bpcs_credit_capped_at_rrf_10():
    """Claimed BPCS PFD 0.01 is credited at 0.1: f_T1 = 0.1 x 0.1 = 1.0e-2."""
    data = base_data()
    data["barriers"] = [
        {
            "barrier_id": "B1",
            "name": "BPCS high-pressure trip",
            "side": "preventive",
            "path": "T1",
            "pfd": 0.01,
            "pfd_basis": BASIS,
            "bpcs": True,
        }
    ]
    result = analyse_bowtie(BowTie.model_validate(data))
    b1 = credit(result, "B1")
    assert b1.credited and b1.capped
    assert b1.credited_pfd == pytest.approx(0.1)
    assert "IEC 61511-1" in b1.reason
    assert result.threats[0].frequency_per_year == pytest.approx(1.0e-2)


def test_lopa_criteria_file_is_cited():
    """BPCS RRF limit 10 -> minimum creditable PFD 1/10 = 0.1."""
    criteria = load_lopa_criteria()
    cap = criteria.require("bpcs_max_rrf")
    assert cap.value == 10.0
    assert cap.citation.standard == "IEC 61511-1"
    assert cap.citation.clause.strip()
    assert criteria.bpcs_min_pfd == pytest.approx(0.1)


def test_unprotected_path_and_governing_threat_reported():
    """T2 and C1 without barriers: f_T2 = 0.02 governs; f_top = 0.0201."""
    data = base_data()
    data["barriers"] = data["barriers"][:2]
    result = analyse_bowtie(BowTie.model_validate(data))
    assert set(result.unprotected_paths) == {"T2", "C1"}
    assert result.threats[1].unprotected
    assert result.top_event_frequency_per_year == pytest.approx(0.0201)
    assert result.governing_threat_id == "T2"
    # f_C1 = 0.0201 x 0.1 = 2.01e-3 (modifier only, no barrier)
    assert result.consequences[0].frequency_per_year == pytest.approx(2.01e-3)


# -- item 4: required SIL ------------------------------------------------------


def test_required_sif_issue_second_test():
    """T1 without SIF: 1e-2; f_tol 5e-5 -> PFD 5e-3 -> SIL 2; 8760 h fails, 4380 h passes."""
    data = base_data()
    del data["barriers"][1]
    result = analyse_bowtie(BowTie.model_validate(data))
    f_without = result.threats[0].frequency_per_year
    assert f_without == pytest.approx(1.0e-2)
    req = required_sif(5e-5, f_without)
    assert req.required_pfd == pytest.approx(5.0e-3)
    assert req.sif_needed
    assert req.sil is SIL.SIL2
    pfd_8760 = pfd_avg_1oo1(2e-6, 8760.0)
    assert pfd_8760 == pytest.approx(8.76e-3)
    assert not req.check(pfd_8760).meets
    assert req.check(pfd_8760).sil is SIL.SIL2
    assert req.check(pfd_avg_1oo1(2e-6, 4380.0)).meets


def test_required_pfd_below_sil1_band():
    """f_tol 1e-5 / f_C1 5.1e-5 = 0.19608 -> SIL.NONE but a SIF is still needed."""
    data = base_data(t2_frequency=0.05)
    data["consequences"][0]["tolerable_frequency_per_year"] = 1e-5
    data["consequences"][0]["tolerable_basis"] = "Invented example criterion"
    result = analyse_bowtie(BowTie.model_validate(data))
    req = result.consequences[0].sif_requirement
    assert req.required_pfd == pytest.approx(1e-5 / 5.1e-5)
    assert round(req.required_pfd, 4) == 0.1961
    assert req.sif_needed
    assert req.sil is SIL.NONE
    assert "below the SIL 1 band" in req.message


def test_no_sif_needed_when_required_pfd_at_least_one():
    """f_tol 1e-4 / f_C1 2.1e-5 = 4.76 >= 1 -> no SIF needed."""
    data = base_data()
    data["consequences"][0]["tolerable_frequency_per_year"] = 1e-4
    data["consequences"][0]["tolerable_basis"] = "Invented example criterion"
    req = analyse_bowtie(BowTie.model_validate(data)).consequences[0].sif_requirement
    assert req.required_pfd == pytest.approx(1e-4 / 2.1e-5)
    assert not req.sif_needed
    assert req.sil is None
    assert req.message == "no SIF needed"


def test_required_pfd_band_edge_and_beyond_sil4():
    """1e-2 is the SIL 1 lower edge (classify_sil: lower <= PFD); 1e-6 is beyond SIL 4."""
    assert required_sif(1e-4, 1e-2).sil is SIL.SIL1
    beyond = required_sif(1e-8, 1e-2)
    assert beyond.required_pfd == pytest.approx(1e-6)
    assert beyond.sil is SIL.SIL4
    assert "beyond SIL 4" in beyond.message


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf])
def test_required_sif_refuses_bad_frequencies(bad):
    with pytest.raises(ValueError):
        required_sif(bad, 1e-2)
    with pytest.raises(ValueError):
        required_sif(1e-5, bad)


# -- item 5: SIF reliability link and MAH hand-off -----------------------------


def test_sif_barrier_takes_pfd_from_reliability_data():
    """1oo1, 2e-6 /h, 4380 h: PFD 4.38e-3; f_T1 = 0.1 x 0.1 x 4.38e-3 = 4.38e-5."""
    data = base_data()
    sif = data["barriers"][1]
    del sif["pfd"]
    sif["sif"] = {
        "architecture": "1oo1",
        "lambda_du_per_hour": 2e-6,
        "proof_test_interval_hours": 4380.0,
    }
    result = analyse_bowtie(BowTie.model_validate(data))
    assert credit(result, "B2").credited_pfd == pytest.approx(4.38e-3)
    assert result.threats[0].frequency_per_year == pytest.approx(4.38e-5)


def test_sif_barrier_1oo2():
    """1oo2, 2e-6 /h, 8760 h, beta 0.1:
    (0.9 x 2e-6)^2 x 8760^2 / 3 + 0.1 x 2e-6 x 8760 / 2
    = 8.2876e-5 + 8.76e-4 = 9.5888e-4.
    """
    data = base_data()
    sif = data["barriers"][1]
    del sif["pfd"]
    sif["sif"] = {
        "architecture": "1oo2",
        "lambda_du_per_hour": 2e-6,
        "proof_test_interval_hours": 8760.0,
        "beta": 0.1,
    }
    bowtie = BowTie.model_validate(data)
    assert bowtie.barriers[1].pfd_value == pytest.approx(9.5888e-4, rel=1e-4)


def test_hand_off_to_major_accident_hazard():
    """f_C1 = 2.1e-5 and the credited barrier names go into the register record."""
    result = analyse_bowtie(BowTie.model_validate(base_data()))
    hazard = to_major_accident_hazard(
        result,
        "C1",
        hazard_id="LOC-JF",
        fatalities_per_event=2.0,
        consequence_basis="Invented example consequence",
        responsible_roles=("Process safety engineer",),
    )
    assert isinstance(hazard, MajorAccidentHazard)
    assert hazard.frequency_per_year == pytest.approx(2.1e-5)
    # 2.1e-5 x 2.0 = 4.2e-5 fatalities/year
    assert hazard.expected_fatalities_per_year == pytest.approx(4.2e-5)
    assert hazard.barriers == (
        "High-pressure alarm and operator response",
        "High-pressure trip SIF",
        "Inspection programme",
        "Gas detection and ESD",
    )
    assert "Ignition" in hazard.frequency_basis
    with pytest.raises(ValueError, match="unknown consequence"):
        to_major_accident_hazard(
            result,
            "C9",
            hazard_id="x",
            fatalities_per_event=1.0,
            consequence_basis="x",
            responsible_roles=("x",),
        )


# -- item 1: refusals ----------------------------------------------------------


@pytest.mark.parametrize("pfd", [0.0, -0.1, 1.5, math.nan, math.inf])
def test_refuses_pfd_outside_zero_one(pfd):
    data = base_data()
    data["barriers"][0]["pfd"] = pfd
    with pytest.raises(ValidationError):
        BowTie.model_validate(data)


def test_pfd_of_one_is_allowed_and_gives_no_reduction():
    """PFD 1 is in (0, 1]: f_T1 = 0.1 x 1 x 0.01 = 1.0e-3."""
    data = base_data()
    data["barriers"][0]["pfd"] = 1.0
    result = analyse_bowtie(BowTie.model_validate(data))
    assert result.threats[0].frequency_per_year == pytest.approx(1.0e-3)


@pytest.mark.parametrize(
    "side, path", [("preventive", "T9"), ("preventive", "C1"), ("mitigative", "T1")]
)
def test_refuses_unknown_or_wrong_side_path(side, path):
    data = base_data()
    data["barriers"][0].update(side=side, path=path)
    with pytest.raises(ValidationError, match="path"):
        BowTie.model_validate(data)


@pytest.mark.parametrize(
    "collection, index, field",
    [
        ("barriers", 0, "pfd_basis"),
        ("threats", 0, "frequency_basis"),
        ("consequences", 0, None),
    ],
)
def test_refuses_missing_basis(collection, index, field):
    data = base_data()
    if field is None:
        data["consequences"][0]["modifiers"][0]["basis"] = "  "
    else:
        data[collection][index][field] = ""
    with pytest.raises(ValidationError):
        BowTie.model_validate(data)
    if field is not None:
        del data[collection][index][field]
        with pytest.raises(ValidationError):
            BowTie.model_validate(data)


def test_refuses_tolerable_frequency_without_basis():
    data = base_data()
    data["consequences"][0]["tolerable_frequency_per_year"] = 1e-5
    with pytest.raises(ValidationError, match="tolerable_basis"):
        BowTie.model_validate(data)


def test_refuses_duplicate_ids_and_unknown_fields():
    data = base_data()
    data["barriers"][1]["barrier_id"] = "B1"
    with pytest.raises(ValidationError, match="unique"):
        BowTie.model_validate(data)
    data = base_data()
    data["barriers"][0]["credit"] = 10
    with pytest.raises(ValidationError):
        BowTie.model_validate(data)


def test_refuses_both_or_neither_pfd_and_sif():
    data = base_data()
    data["barriers"][1]["sif"] = {
        "architecture": "1oo1",
        "lambda_du_per_hour": 2e-6,
        "proof_test_interval_hours": 4380.0,
    }
    with pytest.raises(ValidationError, match="exactly one"):
        BowTie.model_validate(data)
    del data["barriers"][1]["sif"]
    del data["barriers"][1]["pfd"]
    with pytest.raises(ValidationError, match="exactly one"):
        BowTie.model_validate(data)


def test_refuses_non_positive_threat_frequency_and_bad_modifier():
    data = base_data()
    data["threats"][0]["frequency_per_year"] = -0.1
    with pytest.raises(ValidationError):
        BowTie.model_validate(data)
    data = base_data()
    data["consequences"][0]["modifiers"][0]["probability"] = 1.2
    with pytest.raises(ValidationError):
        BowTie.model_validate(data)


# -- YAML / JSON boundary and shipped example ----------------------------------


def test_example_yaml_reproduces_first_slice(tmp_path):
    bowtie = BowTie.from_file(EXAMPLE)
    result = analyse_bowtie(bowtie)
    assert result.top_event_frequency_per_year == pytest.approx(2.1e-3)
    assert result.consequences[0].frequency_per_year == pytest.approx(2.1e-5)
    # f_tol 1e-5 / 2.1e-5 = 0.47619 -> SIL.NONE band, SIF needed
    req = result.consequences[0].sif_requirement
    assert req.required_pfd == pytest.approx(1e-5 / 2.1e-5)
    json_path = tmp_path / "bowtie.json"
    json_path.write_text(bowtie.model_dump_json(), encoding="utf-8")
    assert BowTie.from_file(json_path) == bowtie


def test_yaml_duplicate_key_refused(tmp_path):
    path = tmp_path / "dup.yml"
    text = yaml.safe_dump(base_data(), sort_keys=False)
    path.write_text(text + "top_event: again\n", encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate"):
        BowTie.from_file(path)


def test_bpcs_rrf_clause_uses_2016_numbering():
    """#6192: in IEC 61511-1:2016 the BPCS protection layer is clause 9.3.

    9.4.2 is the edition 1 (2003) number; in 2016, 9.4 is common cause failure.
    """
    cap = load_lopa_criteria().require("bpcs_max_rrf")
    assert cap.citation.edition == "2016"
    assert cap.citation.clause.split()[0] == "9.3"
    if "9.4.2" in cap.citation.clause:
        assert "edition 1" in cap.citation.clause


def test_decimal_frequency_ratio_on_sil_boundary():
    # 10^-6 / 10^-4 = 10^-2 exactly, the inclusive SIL 1 lower edge.
    req = required_sif(1e-6, 1e-4)
    assert req.sil is SIL.SIL1
    assert req.check(0.01).meets
    assert not req.check(math.nextafter(0.01, math.inf)).meets


@pytest.mark.parametrize("bad", [True, None, "0.01"])
def test_sif_check_requires_numeric_pfd(bad):
    with pytest.raises(ValueError, match="pfd"):
        required_sif(1, 1).check(bad)


@pytest.mark.parametrize("bad", [None, "1e-4"])
def test_frequency_type_refused_before_division(bad):
    with pytest.raises(ValueError, match="tolerable_frequency"):
        required_sif(bad, 1)


def test_bpcs_limit_cannot_imply_probability_above_one():
    from digitalmodel.asset_integrity.safety_case import LopaCriteria

    data = load_lopa_criteria().model_dump()
    data["values"]["bpcs_max_rrf"]["value"] = 0.5  # 1 / 0.5 = 2
    with pytest.raises(ValueError, match="bpcs_max_rrf"):
        LopaCriteria.model_validate(data)


def test_copied_barrier_cannot_zero_a_threat():
    model = BowTie.model_validate(base_data())
    bad = model.barriers[0].model_copy(update={"pfd": 0})
    with pytest.raises(ValueError, match="pfd"):
        analyse_bowtie(model.model_copy(update={"barriers": (bad,)}))


def test_numpy_flag_is_not_a_barrier_probability():
    import numpy as np

    data = base_data()
    data["barriers"][0]["pfd"] = np.bool_(True)
    with pytest.raises(ValueError, match="pfd"):
        BowTie.model_validate(data)


def test_missing_bowtie():
    with pytest.raises(ValueError):
        analyse_bowtie(None)


def test_required_pfd_ignores_caller_decimal_precision():
    # 1e-6 / 8.5e-5 = 1/85 = 0.0117647...; PFD 0.01195 gives
    # 0.01195 * 8.5e-5 = 1.01575e-6 /year, above the 1e-6 /year target.
    from decimal import localcontext

    with localcontext() as ctx:
        ctx.prec = 2
        req = required_sif(1e-6, 8.5e-5)
    assert req.required_pfd == 1 / 85
    assert not req.check(0.01195).meets


def test_required_pfd_ignores_caller_inexact_trap():
    # 1e-6 / 3e-5 = 1/30 has no finite decimal form.
    from decimal import Inexact, localcontext

    with localcontext() as ctx:
        ctx.traps[Inexact] = True
        req = required_sif(1e-6, 3e-5)
    assert req.required_pfd == 1 / 30  # 0.0333, inside SIL 1 (0.01 to 0.1)
    assert req.sil is SIL.SIL1


@pytest.mark.parametrize(
    "bad",
    [
        np.timedelta64(1, "s"),
        np.bool_(True),
        np.ma.masked,
        1 + 0j,
        "",
        "abc",
        None,
        float("nan"),
        datetime.timedelta(seconds=1),
        datetime.datetime(2026, 1, 1),
    ],
    ids=[
        "timedelta64", "np_bool", "masked", "complex", "empty", "text", "none",
        "nan", "timedelta", "datetime",
    ],
)
def test_sif_inputs_refuse_non_real_values(bad):
    with pytest.raises(ValueError, match="tolerable_frequency"):
        required_sif(bad, 1e-4)
    with pytest.raises(ValueError, match="frequency_without_sif"):
        required_sif(1e-6, bad)
    with pytest.raises(ValueError, match="pfd"):
        required_sif(1e-6, 1e-4).check(bad)


def test_sif_inputs_accept_numpy_integers():
    req = required_sif(np.int32(1), np.int64(10))
    assert req.required_pfd == 0.1
    assert req.check(np.float32(0.05)).meets


@pytest.mark.parametrize("target", [1e-5, 1e-6, 1e-7])
def test_displayed_pfd_limit_passes_the_numeric_check(target):
    req = required_sif(target, 1.5e-5)
    limit = float(req.message.split("<= ")[1])
    assert req.check(limit).meets
    assert limit == req.required_pfd
    if target == 1e-6:
        assert not req.check(0.0667).meets


def test_initiating_conflict_preserves_both_valve_holders():
    data = shared_sdv_data()
    data["threats"][0]["initiating_elements"] = ["GD-1"]
    result = analyse_bowtie(BowTie.model_validate(data))
    m1 = credit(result, "M1")
    assert m1.conflicting_barrier_ids == ("P1", "P2")
    assert m1.conflicts_with == "P1, P2"
    assert m1.shared_elements == ("GD-1", "SDV-1")
    assert m1.reason == (
        "T1: not credited: shares GD-1 with the initiating cause and SDV-1 with credited P1; "
        "T2: not credited: shares SDV-1 with credited P2"
    )
    assert result.consequences[0].frequency_per_year == pytest.approx((0.1 + 0.2) * 0.01 * 0.1)
