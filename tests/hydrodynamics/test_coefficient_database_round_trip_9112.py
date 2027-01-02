"""#9112: frequency keys must not collide, and a coupled 6x6 matrix survives storage."""

import json

import numpy as np
import pytest

from digitalmodel.hydrodynamics.coefficient_database import CoefficientDatabase


def _coupled(scale: float) -> np.ndarray:
    """A symmetric 6x6 matrix with surge-pitch and sway-roll coupling."""
    matrix = np.diag([1.0, 2.0, 3.0, 4.0, 5.0, 6.0]) * scale
    matrix[0, 4] = matrix[4, 0] = -0.37 * scale
    matrix[1, 3] = matrix[3, 1] = 0.123456789012 * scale
    return matrix


def test_two_frequencies_1e7_apart_are_refused_not_merged():
    db = CoefficientDatabase()
    db.store("v", 1.0, _coupled(1.0), _coupled(1.0))
    with pytest.raises(ValueError, match="collides"):
        db.store("v", 1.0000001, _coupled(9.0), _coupled(9.0))
    # The first matrix is untouched and no phantom frequency was added.
    assert db.get_frequencies("v").tolist() == [1.0]
    np.testing.assert_array_equal(db.get_matrix("v", 1.0, "damping"), _coupled(1.0))


def test_frequency_within_float_noise_is_the_same_frequency():
    # 0.1 * 3 is 0.30000000000000004: the same frequency, so it replaces.
    db = CoefficientDatabase()
    db.store("v", 0.3, _coupled(1.0), _coupled(1.0))
    db.store("v", 0.1 * 3, _coupled(2.0), _coupled(2.0))
    assert db.get_frequencies("v").tolist() == [0.3]
    np.testing.assert_array_equal(db.get_matrix("v", 0.3, "added_mass"), _coupled(2.0))


@pytest.mark.parametrize("neighbor", [False, True])
def test_replacement_across_rounding_boundary_survives_reload(tmp_path, neighbor):
    db = CoefficientDatabase()
    original, replacement, other = 1.0000004998, 1.0000005002, 1.0000005998
    db.store("v", original, _coupled(1.0))
    if neighbor:
        db.store("v", other, _coupled(9.0))
    db.store("v", replacement, _coupled(2.0))

    path = tmp_path / "db.json"
    db.save_to_file(str(path))
    loaded = CoefficientDatabase()
    loaded.load_from_file(str(path))
    for source in (db, loaded):
        for frequency in (replacement, original):
            actual = source.get_matrix("v", frequency, "added_mass", interpolate=False)
            np.testing.assert_array_equal(actual, _coupled(2.0))
        if neighbor:
            np.testing.assert_array_equal(source.get_matrix("v", other, "added_mass"), _coupled(9.0))


def test_rounded_key_does_not_replace_interpolation():
    db = CoefficientDatabase()
    db.store("v", 1.0, _coupled(1.0))
    db.store("v", 1.000001, _coupled(9.0))
    # A quarter step from 1 to 9 gives 3, even though the key rounds down.
    np.testing.assert_allclose(db.get_matrix("v", 1.00000025, "added_mass"), _coupled(3.0))
    with pytest.raises(ValueError, match="No exact match"):
        db.get_matrix("v", 1.00000025, "added_mass", interpolate=False)


def test_signed_zero_reads_the_replacement():
    db = CoefficientDatabase()
    db.store("v", 0.0, _coupled(1.0))
    db.store("v", -0.0, _coupled(2.0))
    np.testing.assert_array_equal(db.get_matrix("v", -0.0, "added_mass"), _coupled(2.0))


def test_frequencies_one_key_step_apart_are_kept():
    db = CoefficientDatabase()
    db.store("v", 1.0, _coupled(1.0), _coupled(1.0))
    db.store("v", 1.000001, _coupled(2.0), _coupled(2.0))
    assert db.get_frequencies("v").tolist() == [1.0, 1.000001]
    np.testing.assert_array_equal(db.get_matrix("v", 1.000001, "damping"), _coupled(2.0))


def test_coupled_matrix_and_missing_entry_survive_save_and_load(tmp_path):
    db = CoefficientDatabase()
    db.store("v", 0.5, added_mass=_coupled(1.0), damping=_coupled(0.1))
    db.store("v", 1.5, added_mass=_coupled(2.0))  # damping missing here
    path = tmp_path / "db.json"
    db.save_to_file(str(path))
    loaded = CoefficientDatabase()
    loaded.load_from_file(str(path))
    assert loaded.get_frequencies("v").tolist() == [0.5, 1.5]
    np.testing.assert_array_equal(loaded.get_matrix("v", 0.5, "added_mass"), _coupled(1.0))
    np.testing.assert_array_equal(loaded.get_matrix("v", 1.5, "added_mass"), _coupled(2.0))
    np.testing.assert_array_equal(loaded.get_matrix("v", 0.5, "damping"), _coupled(0.1))
    assert "1.500000" not in loaded.data["v"]["damping"]


def test_load_refuses_a_file_whose_frequencies_share_a_key(tmp_path):
    path = tmp_path / "db.json"
    row = _coupled(1.0).tolist()
    path.write_text(json.dumps({"v": {
        "frequencies_rad_s": [1.0, 1.0000001],
        "added_mass": {"1.000000": row}, "damping": {"1.000000": row},
    }}))
    with pytest.raises(ValueError, match="collides"):
        CoefficientDatabase().load_from_file(str(path))


@pytest.mark.parametrize("frequency", [
    True, np.bool_(True), None, float("nan"), float("inf"), -0.1, 1 + 0j,
    "1.0", np.datetime64("2026-01-01"), np.timedelta64(1, "s"),
])
def test_store_refuses_bad_frequency(frequency):
    with pytest.raises((TypeError, ValueError)):
        CoefficientDatabase().store("v", frequency, _coupled(1.0))


@pytest.mark.parametrize("matrix", [
    np.eye(6, dtype=bool), np.eye(6) * (1 + 1j), np.full((6, 6), np.nan),
    np.ma.masked_array(np.eye(6), mask=np.eye(6, dtype=bool)), np.eye(5),
    np.full((6, 6), "1.0"), np.full((6, 6), np.inf),
])
def test_store_refuses_bad_matrix(matrix):
    with pytest.raises((TypeError, ValueError)):
        CoefficientDatabase().store("v", 1.0, matrix)


@pytest.mark.parametrize("vessel", [None, 1, "", True])
def test_store_refuses_bad_vessel_name(vessel):
    with pytest.raises((TypeError, ValueError)):
        CoefficientDatabase().store(vessel, 1.0, _coupled(1.0))


def test_numpy_integer_frequency_and_matrix_are_accepted():
    db = CoefficientDatabase()
    db.store("v", np.int32(2), np.eye(6, dtype=np.int32))
    assert db.get_frequencies("v").tolist() == [2.0]
    assert type(db.get_frequencies("v")[0]) is np.float64
    np.testing.assert_array_equal(db.get_matrix("v", 2.0, "added_mass"), np.eye(6))


def test_list_matrix_is_stored_as_float():
    db = CoefficientDatabase()
    db.store("v", 1.0, _coupled(1.0).tolist())
    np.testing.assert_array_equal(db.get_matrix("v", 1.0, "added_mass"), _coupled(1.0))
