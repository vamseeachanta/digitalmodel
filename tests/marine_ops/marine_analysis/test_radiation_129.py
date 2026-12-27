"""Finite-band radiation impedance, AQWA block and CSV round trips."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.marine_analysis import hydrodynamic_coefficients as analysis
from digitalmodel.marine_ops.marine_engineering import hydrodynamic_coefficients as engineering


@pytest.fixture(params=[analysis, engineering])
def hydro(request):
    return request.param


@pytest.mark.parametrize("w, mass, k", [
    (np.arange(1, 101) / 10, 10000, 2000),
    (np.array([0.5, 1, 1.5, 2]), 100, 10),
    (np.array([0.1, 0.3, 1, 1.4, 3]), 100, 10),
])
def test_causal_kernel(hydro, w, mass, k):
    # Laplace transform of k(1-t) exp(-t) for t >= 0.
    z = k * 1j * w / (1 + 1j * w)**2
    check = hydro.KramersKronigValidator.validate_pair
    ok, error = check(w, mass + z.imag / w, z.real)
    assert ok and error < 1e-7
    assert not check(w, mass - z.imag / w, z.real)[0]


def test_missing_damping(hydro):
    with pytest.raises(ValueError):
        hydro.KramersKronigValidator.validate_pair(
            np.arange(1, 5) / 10, np.full(4, 100), np.array([0, np.nan, 0, 0])
        )


def test_roll_ratio(hydro):
    db = hydro.CoefficientDatabase()
    db.get_damping = lambda *args: 2e9
    ratio = db.calculate_critical_damping_ratio
    inertia = np.int64(10**10)
    assert ratio(inertia, inertia, 1, "Roll") == pytest.approx(0.1)


@pytest.mark.parametrize("m,k", [(np.nan, 1), (-1, 1), (1, 0), (1, np.inf)])
def test_undefined_ratio(hydro, m, k):
    db = hydro.CoefficientDatabase()
    db.get_damping = lambda *args: 2e9
    with pytest.raises(ValueError):
        db.calculate_critical_damping_ratio(m, k, 1, "Roll")


def matrix(scale):
    return "".join(f"{i} " + " ".join(map(str, row)) + "\n"
                   for i, row in enumerate(np.eye(6, dtype=int) * scale, 1))


def test_frequency_blocks(hydro, tmp_path):
    path = tmp_path / "blocks.lis"
    path.write_text("FREQUENCY = 5.00E-01 RAD/S\nADDED MASS MATRIX\n\n" + matrix(300)
                    + "\nDAMPING MATRIX\n" + matrix(3)
                    + "\nFREQUENCY = 1.0\nADDED MASS MATRIX\n" + matrix(310)
                    + "\nFREQUENCY = 0.7\nDAMPING MATRIX\n" + matrix(4))
    parser = hydro.AQWAParser(path)
    db = parser.parse()
    assert db.added_mass_matrices[0.5].matrix[2, 2] == 300
    assert db.damping_matrices[0.5].matrix[2, 2] == 3
    assert db.added_mass_matrices[1].matrix[2, 2] == 310
    quality = parser.validate_data_quality()
    assert quality["n_frequencies"] == 3
    assert quality["missing_added_mass"] == [0.7]
    assert quality["missing_damping"] == [1]


@pytest.mark.parametrize("rows", [matrix(20).replace("3 0 0 20", "3 0 0 NaN"),
                                  matrix(20).rsplit("6 ", 1)[0]])
def test_partial_matrix(hydro, rows):
    lines = rows.splitlines()
    with pytest.raises(ValueError):
        hydro.AQWADataExtractor.extract_matrix_from_lines(lines, 0, len(lines))


def test_csv_round_trip(hydro, tmp_path):
    db = hydro.CoefficientDatabase()
    for freq, a, b in [(0.50001, 100, 10), (0.50004, 120, 30)]:
        db.added_mass_matrices[freq] = hydro.FrequencyDependentMatrix(freq, a*np.eye(6), "added_mass")
        db.damping_matrices[freq] = hydro.FrequencyDependentMatrix(freq, b*np.eye(6), "damping")
    db.export_to_csv(tmp_path)
    assert len(list(tmp_path.glob("*.csv"))) == 4
    saved = db.from_csv(tmp_path)
    assert saved.get_added_mass(0.50001, 0, 0) == 100
    assert saved.get_damping(0.50004, 0, 0) == 30
    with pytest.raises(FileExistsError):
        db.export_to_csv(tmp_path)


def test_dof_order(hydro, tmp_path):
    names = hydro.DOF_NAMES
    for kind, scale in [("added_mass", 100), ("damping", 10)]:
        frame = pd.DataFrame(np.diag(np.arange(1, 7)*scale), index=names, columns=names)
        for w in [1, 2]:
            frame.iloc[::-1, [2, 1, 0, 3, 4, 5]].to_csv(tmp_path / f"{kind}_omega_{w}.csv")
    db = hydro.CoefficientDatabase.from_csv(tmp_path)
    assert db.get_added_mass(1, "Heave", "Heave") == 300
    assert db.get_damping(1, "Heave", "Heave") == 30
