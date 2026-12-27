"""FE acceptance by value (#6789).

All criteria below are FIXTURES: synthetic limits with a fixture citation,
not values from any standard. The weld row is the one sourced example.
"""

import math
from decimal import localcontext

import numpy as np
import pytest

from digitalmodel.structural.fe.acceptance import (
    Criterion,
    Exclusion,
    assess_stresses,
    mesh_convergence,
)


def _crit(
    limit=200.0, lo=25.0, hi=100.0, comparator="<=", quantity="von_mises", unit="MPa"
):
    return Criterion(
        quantity, limit, unit, comparator, "FIXTURE", "fixture 1.1", "fixture", lo, hi
    )


# Fixture table: fine mesh [0, 25) mm allows 240 MPa; coarse [25, 100) mm allows 200 MPa.
TABLE = [_crit(240.0, 0.0, 25.0), _crit(200.0, 25.0, 100.0)]


def _row(value, h=50.0, location="P1", quantity="von_mises", unit="MPa"):
    return {
        "location": location,
        "quantity": quantity,
        "value": value,
        "unit": unit,
        "mesh_size_mm": h,
    }


def test_utilisation_equals_hand_value_and_equality_boundary():
    out = assess_stresses(
        [_row(150.0), _row(200.0, location="P2"), _row(200.0001, location="P3")], TABLE
    )
    utils = [r["utilisation"] for r in out["rows"]]
    assert utils[0] == pytest.approx(0.75)  # 150 / 200
    assert utils[1] == 1.0  # equality boundary passes under "<="
    assert [r["status"] for r in out["rows"]] == ["PASS", "PASS", "FAIL"]
    assert out["status"] == "FAIL"
    strict = assess_stresses([_row(200.0)], [_crit(comparator="<")])
    assert strict["rows"][0]["status"] == "FAIL"  # equality fails under "<"
    cited = out["rows"][0]["criterion"]
    assert (cited["standard"], cited["clause"], cited["edition"]) == (
        "FIXTURE",
        "fixture 1.1",
        "fixture",
    )


def test_weld_check_by_value_aisc_360_16_j2():
    # AISC 360-16 J2.4 / Table J2.5 fillet weld: Fnw = 0.60 F_EXX, Omega = 2.00 (assumed:
    # confirmed from an AISC research report summary, Table J2.5 itself not read here).
    # E70 electrode F_EXX = 70 ksi = 482.6 MPa (70 x 6.894757): 0.60 * 482.6 / 2.00 = 144.78 MPa.
    weld = Criterion(
        "weld_throat_stress",
        144.78,
        "MPa",
        "<=",
        "AISC 360",
        "J2.4, Table J2.5",
        "2016",
        0.0,
        1e9,
    )
    out = assess_stresses([_row(100.0, quantity="weld_throat_stress")], [weld])
    assert out["rows"][0]["utilisation"] == pytest.approx(100.0 / 144.78)  # 0.6907
    assert out["status"] == "PASS"


def test_same_stress_two_mesh_sizes_pick_matching_allowable():
    out = assess_stresses([_row(220.0, h=10.0), _row(220.0, h=50.0)], TABLE)
    fine, coarse = out["rows"]
    assert fine["criterion"]["limit"] == 240.0 and fine["utilisation"] == pytest.approx(
        220 / 240
    )
    assert coarse["criterion"]["limit"] == 200.0 and coarse[
        "utilisation"
    ] == pytest.approx(1.1)
    assert (fine["status"], coarse["status"]) == ("PASS", "FAIL")


def test_mesh_or_quantity_without_criterion_is_not_evaluated():
    out = assess_stresses([_row(10.0, h=150.0), _row(10.0, quantity="tresca")], TABLE)
    assert [r["status"] for r in out["rows"]] == ["NOT_EVALUATED", "NOT_EVALUATED"]
    assert all(r["utilisation"] is None for r in out["rows"])
    assert out["status"] == "NOT_EVALUATED"


@pytest.mark.parametrize("bad", [math.nan, math.inf, None, True, np.bool_(True), "200"])
def test_non_finite_or_non_numeric_inputs_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        assess_stresses([_row(bad)], TABLE)
    with pytest.raises((TypeError, ValueError)):
        _crit(limit=bad)
    with pytest.raises((TypeError, ValueError)):
        assess_stresses([_row(150.0, h=bad)], TABLE)


def test_wrong_unit_empty_and_ambiguous_inputs_refused():
    with pytest.raises(ValueError, match="unit"):
        assess_stresses([_row(150.0, unit="ksi")], TABLE)
    with pytest.raises(ValueError, match="unit"):
        _crit(unit="psi")
    with pytest.raises(ValueError):
        _crit(comparator=">=")
    with pytest.raises(ValueError):
        _crit(limit=0.0)
    with pytest.raises(ValueError, match="empty"):
        assess_stresses([], TABLE)
    with pytest.raises(ValueError, match="ambiguous"):
        assess_stresses([_row(150.0)], [_crit(), _crit(180.0, 40.0, 60.0)])


def test_numpy_scalars_accepted():
    out = assess_stresses(
        [_row(np.float32(150.0), h=np.int64(50))], [_crit(np.float64(200.0))]
    )
    assert out["rows"][0]["utilisation"] == pytest.approx(0.75)


def test_exclusion_needs_reason_and_is_listed():
    for reason in ("", "   ", None):
        with pytest.raises(ValueError, match="reason"):
            Exclusion("corner C1", 400.0, reason)
    record = Exclusion("corner C1", 400.0, "re-entrant corner singularity")
    out = assess_stresses(
        [_row(150.0), _row(400.0, location="corner C1")], TABLE, exclusions=[record]
    )
    assert out["rows"][1]["status"] == "EXCLUDED"
    assert out["rows"][1]["exclusion_reason"] == "re-entrant corner singularity"
    assert out["exclusions"] == [
        {
            "location": "corner C1",
            "value": 400.0,
            "reason": "re-entrant corner singularity",
        }
    ]
    assert out["status"] == "PASS"
    with pytest.raises(ValueError, match="matches no"):
        assess_stresses([_row(150.0)], TABLE, exclusions=[record])


def _ladder(fine_value):
    rows = [
        _row(180.0, h=50.0),
        _row(190.0, h=25.0),
        _row(fine_value, h=12.5),
        _row(400.0, h=12.5, location="corner C1"),
    ]
    ex = [Exclusion("corner C1", 400.0, "re-entrant corner singularity")]
    return assess_stresses(rows, TABLE, exclusions=ex)


def test_governing_change_over_two_percent_flags_refine():
    # Hand: |195 - 190| / 195 = 2.564 % > 2 %; the excluded 400 MPa peak does not govern.
    conv = mesh_convergence(_ladder(195.0), "von_mises")
    assert conv["governing"] == [(50.0, 180.0), (25.0, 190.0), (12.5, 195.0)]
    assert conv["change_pct"] == pytest.approx(500 / 195)
    assert conv["verdict"] == "refine"
    # Hand GCI (Roache, Fs 1.25): r = 2, p = ln(10/5)/ln 2 = 1, GCI_fine = 1.25 * (5/195) / (2 - 1) = 3.205 %.
    assert conv["gci_fine_pct"] == pytest.approx(1.25 * 5 / 195 * 100)
    # Hand: |193.5 - 190| / 193.5 = 1.809 % <= 2 %.
    assert mesh_convergence(_ladder(193.5), "von_mises")["verdict"] == "converged"


def test_convergence_needs_two_mesh_levels():
    with pytest.raises(ValueError, match="two mesh"):
        mesh_convergence(assess_stresses([_row(150.0)], TABLE), "von_mises")


def test_empty_criteria_refused():
    with pytest.raises(ValueError, match="empty"):
        assess_stresses([_row(100)], [])


def test_overlaps_refused_even_outside_sampled_range():
    with pytest.raises(ValueError, match="ambiguous"):
        assess_stresses([_row(100, h=10)], [*TABLE, _crit(lo=50)])


def test_one_exclusion_cannot_hide_multiple_results():
    record = Exclusion("P1", 400, "corner")
    rows = [_row(100), _row(400)]
    with pytest.raises(ValueError, match="ambiguous"):
        assess_stresses([*rows, _row(400, h=10)], TABLE, [record])


def test_conflicting_exclusion_reasons_refused():
    records = [Exclusion("P1", 400, reason) for reason in ("corner", "other")]
    with pytest.raises(ValueError, match="ambiguous"):
        assess_stresses([_row(100), _row(400)], TABLE, records)


def test_empty_text_is_not_an_exclusion_table():
    with pytest.raises(ValueError, match="exclusions"):
        assess_stresses([_row(100)], TABLE, "")


@pytest.mark.parametrize("field", ["unit", "comparator"])
def test_array_is_not_a_text_field(field):
    with pytest.raises(ValueError, match=field):
        _crit(**{field: np.array(["MPa" if field == "unit" else "<="])})


def test_conversion_cannot_round_an_overload_into_a_pass():
    # The two consecutive integers have the same binary64 representation.
    bound = 2**53
    with pytest.raises(ValueError, match="value"):
        assess_stresses([_row(bound + 1)], [_crit(bound)])


def test_conversion_cannot_round_a_mesh_into_range():
    bound = 2**53
    with pytest.raises(ValueError, match="mesh_min_mm"):
        assess_stresses([_row(1, h=bound)], [_crit(lo=bound + 1, hi=2 * bound)])


@pytest.mark.parametrize("stress,limit", [(1e308, 0.001), (1e-300, 1e300)])
def test_unrepresentable_utilisation_refused(stress, limit):
    with pytest.raises(ValueError, match="utilisation"):
        assess_stresses([_row(stress)], [_crit(limit)])


def test_unrepresentable_change_refused():
    out = assess_stresses([_row(1e308), _row(1e-300, h=25)], TABLE)
    with pytest.raises(ValueError, match="change"):
        mesh_convergence(out, "von_mises")


@pytest.mark.parametrize(
    "field,bad",
    [
        ("value", math.nan),
        ("value", math.inf),
        ("value", True),
        ("mesh_size_mm", False),
        ("mesh_size_mm", math.nan),
        ("unit", "ksi"),
        ("status", None),
        ("status", "EXCLUDED"),
    ],
)
def test_convergence_rechecks_assessment_rows(field, bad):
    out = _ladder(190)
    out["rows"][1][field] = bad
    with pytest.raises((ValueError, TypeError), match=field):
        mesh_convergence(out, "von_mises")


def test_excluding_entire_finest_level_cannot_certify_coarser_pair():
    out = assess_stresses(
        [_row(190), _row(190, h=25), _row(400, h=10)],
        TABLE,
        [Exclusion("P1", 400, "corner")],
    )
    with pytest.raises(ValueError, match="mesh"):
        mesh_convergence(out, "von_mises")


def test_exact_two_percent_change_and_just_above():
    # (0.100 - 0.098) / 0.100 = 2% exactly on the decimal inputs.
    for coarse, verdict in [(0.098, "converged"), (math.nextafter(0.098, 0), "refine")]:
        out = assess_stresses([_row(coarse), _row(0.1, h=25)], TABLE)
        assert mesh_convergence(out, "von_mises")["verdict"] == verdict


def test_change_just_above_limit_is_independent_of_decimal_context():
    out = assess_stresses([_row(0.09799), _row(0.1, h=25)], TABLE)
    with localcontext() as ctx:
        ctx.prec = 2
        result = mesh_convergence(out, "von_mises")
    assert result["change_pct"] == pytest.approx(2.01)
    assert result["verdict"] == "refine"


def test_gci_cannot_skip_a_fully_excluded_third_level():
    rows = [_row(180), _row(400, h=30), _row(190, h=25), _row(195, h=12.5)]
    out = assess_stresses(rows, TABLE, [Exclusion("P1", 400, "corner")])
    result = mesh_convergence(out, "von_mises")
    assert result["verdict"] == "refine"
    assert result["gci_fine_pct"] is None
    assert "not established" in result["gci_note"]


def test_oscillatory_gci_keeps_the_two_mesh_verdict():
    # (99**p + 1.2**p) / (1.2**p + 1) = 2. GCI = 125 / (1.2**p - 1).
    out = assess_stresses([_row(0, h=99), _row(2, h=1.2), _row(1, h=1)], TABLE)
    result = mesh_convergence(out, "von_mises")
    assert result["verdict"] == "refine" and result["change_pct"] == 100
    assert result["gci_fine_pct"] == pytest.approx(2767.11068)


def test_gci_overflow_keeps_the_two_mesh_verdict(monkeypatch):
    def overflow(*args):
        raise OverflowError("GCI overflow")

    monkeypatch.setattr("digitalmodel.structural.fe.acceptance.grid_convergence", overflow)
    out = assess_stresses([_row(0, h=99), _row(2, h=1.2), _row(1, h=1)], TABLE)
    result = mesh_convergence(out, "von_mises")
    assert result["verdict"] == "refine" and result["change_pct"] == 100
    assert result["gci_fine_pct"] is None
    assert "not established" in result["gci_note"]
