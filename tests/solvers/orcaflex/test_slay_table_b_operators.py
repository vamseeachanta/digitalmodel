# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Table B reference checks use the shared absolute_residual operator (#8429).

The lift-off arc tolerance (5 m) and the departure angle tolerance (3 deg)
are the static-QA workflow values of #2560. They are maintainer-adopted,
not taken from a published standard. Hand check: |60.3 - 55.3| = 5 m and
|24.1 - 21.1| = 3 deg lie on the limits and pass; 5.001 m and 3.001 deg fail.
"""

import datetime
import json
import math

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.modular_generator.slay_probe import (
    TABLE_B_CRITERIA,
    evaluate_static_acceptance,
)


def readings(**changes):
    data = dict(
        diameter=0.762, radius=150,
        wire_length=10, end_a_reaction=1, last_support_force=0,
        grounded_tension=[0, 1], overbend_strain=0.002,
        lift_off_arc=55.3, departure_angle=21.1,
        reference=dict(lift_off_arc=55.3, departure_angle=21.1),
    )
    data.update(changes)
    return data


def status(row, **changes):
    return evaluate_static_acceptance(**readings(**changes))["rows"][row]["status"]


@pytest.mark.parametrize("row, unit, limit", [("lift_off_arc", "m", "5"),
                                               ("departure_angle", "deg", "3")])
def test_rows_record_operator_comparator_unit_and_source(row, unit, limit):
    result = evaluate_static_acceptance(**readings())
    record = result["rows"][row]["criterion"]
    assert record == TABLE_B_CRITERIA[row].to_record()
    assert record["operator"] == "absolute_residual"
    assert record["comparator"] == "<="
    assert record["response_unit"] == unit
    assert record["limit"] == {"value": limit, "unit": unit}
    assert "#2560" in record["source"]
    assert result["rows"][row]["edge_rel_tol"] == 0
    assert result["rows"][row]["edge_abs_tol"] == 1e-12
    json.dumps(result, allow_nan=False)


@pytest.mark.parametrize("row, reading, expected", [
    ("lift_off_arc", 60.3, "PASS"), ("lift_off_arc", 50.3, "PASS"),
    ("lift_off_arc", 60.300000001, "FAIL"), ("lift_off_arc", 50.299999999, "FAIL"),
    ("lift_off_arc", 55.3 + 5.001, "FAIL"), ("lift_off_arc", 55.3 - 5.001, "FAIL"),
    ("departure_angle", 24.1, "PASS"), ("departure_angle", 18.1, "PASS"),
    ("departure_angle", 24.100000001, "FAIL"), ("departure_angle", 18.099999999, "FAIL"),
    ("departure_angle", 21.1 + 3.001, "FAIL"), ("departure_angle", 21.1 - 3.001, "FAIL"),
])
def test_limit_edges_both_sides(row, reading, expected):
    assert status(row, **{row: reading}) == expected


@pytest.mark.parametrize("row, limit", [("lift_off_arc", 5), ("departure_angle", 3)])
def test_absolute_round_off_boundary(row, limit):
    reference = dict(lift_off_arc=0, departure_angle=0)
    edge = limit + 1e-12
    assert status(row, reference=reference, **{row: edge}) == "PASS"
    assert status(row, reference=reference, **{row: math.nextafter(edge, math.inf)}) == "FAIL"


def test_round_off_on_the_limit_counts_as_on_it():
    # A readback angle from atan2 carries float round-off: 24.000000000000004.
    angle = math.degrees(math.atan2(math.tan(math.radians(24)), 1))
    assert angle != 24
    data = dict(departure_angle=angle, reference=dict(lift_off_arc=55.3, departure_angle=21))
    assert status("departure_angle", **data) == "PASS"
    data["departure_angle"] = 24 + 1e-6
    assert status("departure_angle", **data) == "FAIL"


def test_numpy_scalars_are_accepted():
    data = readings(lift_off_arc=np.int32(60), departure_angle=np.float32(21.0),
                    wire_length=np.int64(10), grounded_tension=np.array([0, 1], np.int32),
                    reference=dict(lift_off_arc=np.int32(55), departure_angle=21.0))
    result = evaluate_static_acceptance(**data)
    assert result["counts"] == {"passed": 6, "failed": 0, "not_evaluated": 3}


BAD = [True, np.bool_(False), None, float("nan"), float("inf"), 1 + 0j, "55",
       datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.timedelta64(1, "s")]


@pytest.mark.parametrize("field", ["wire_length", "end_a_reaction", "last_support_force",
                                   "overbend_strain", "diameter", "radius",
                                   "lift_off_arc", "departure_angle"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_every_scalar_input_refuses_non_real_values(field, bad):
    with pytest.raises(ValueError):
        evaluate_static_acceptance(**readings(**{field: bad}))


@pytest.mark.parametrize("name", ["lift_off_arc", "departure_angle"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_reference_values_refuse_non_real_values(name, bad):
    data = readings()
    data["reference"][name] = bad
    with pytest.raises(ValueError):
        evaluate_static_acceptance(**data)


def test_missing_reference_value_is_refused():
    data = readings()
    del data["reference"]["departure_angle"]
    with pytest.raises(ValueError):
        evaluate_static_acceptance(**data)


@pytest.mark.parametrize("bad", [[0, True], [np.bool_(True)], [0, float("nan")], [1 + 0j],
                                 np.ma.array([0.0, 1.0], mask=[False, True]),
                                 [np.timedelta64(1, "s")]], ids=repr)
def test_grounded_tension_refuses_non_real_entries(bad):
    with pytest.raises(ValueError):
        evaluate_static_acceptance(**readings(grounded_tension=bad))


@pytest.mark.parametrize("tension, expected", [([0], "PASS"), ([5, 0, -1], "FAIL"),
                                               ([-1, 5], "FAIL"), ([5, -1], "FAIL")])
def test_grounded_tension_first_last_and_single_entry(tension, expected):
    assert status("grounded_tension", grounded_tension=tension) == expected
