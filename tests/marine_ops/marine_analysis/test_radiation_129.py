"""Finite-band radiation impedance, AQWA block and CSV round trips."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.marine_analysis import hydrodynamic_coefficients as analysis
from digitalmodel.marine_ops.marine_engineering import hydrodynamic_coefficients as engineering
from digitalmodel.marine_ops.marine_engineering.hydrodynamic_coefficients import workflow


@pytest.fixture(params=[analysis, engineering])
def hydro(request):
    return request.param


@pytest.mark.parametrize("damping_grid", [(1, 1.5), (0.5, 1)])
def test_workflow_preserves_previous_result(tmp_path, damping_grid):
    names = engineering.DOF_NAMES
    for kind, grid, values in (("added_mass", (0.5, 1), (300, 310)),
                               ("damping", damping_grid, (5, 30))):
        for frequency, scale in zip(grid, values):
            frame = pd.DataFrame(scale * np.eye(6), index=names, columns=names)
            frame.to_csv(tmp_path / f"{kind}_omega_{frequency}.csv")
    previous = tmp_path / "case_hydro_coefficients.csv"
    previous.write_bytes(b"previous successful result\n")
    query = {"frequency_rad_s": 0.5, "dof_i": "Heave", "dof_j": "Heave"}
    check = {}
    settings = {"data_dir": tmp_path, "output_dir": tmp_path,
                "query_points": [query], "causality_check": check}
    cfg = {"basename": "case", "hydro_coefficients": settings}
    if damping_grid != (0.5, 1):
        with pytest.warns(UserWarning, match="do not match"):
            with pytest.raises(ValueError, match="Unpaired frequencies"):
                workflow.router(cfg)
        assert previous.read_bytes() == b"previous successful result\n"
        return

    for target, field in ((check, "tolerance"), (query, "frequency_rad_s")):
        for bad in (0, True, np.bool_(True), np.ma.masked, np.nan, None, np.inf,
                    np.timedelta64(1, "s"), np.datetime64("2020-01-01"), 1+0j, "1_0"):
            target[field] = bad
            with pytest.raises((TypeError, ValueError)):
                workflow.router(cfg)
            assert previous.read_bytes() == b"previous successful result\n"
        target[field] = np.int32(1)

    frame["Heave"] = np.nan
    path = tmp_path / "damping_omega_1.csv"
    frame.to_csv(path)
    with pytest.raises(ValueError):
        workflow.router(cfg)
    assert previous.read_bytes() == b"previous successful result\n"
    frame["Heave"] = [0, 0, 30, 0, 0, 0]
    frame.to_csv(path)
    workflow.router(cfg)
    saved = pd.read_csv(previous)
    assert saved[["frequency_rad_s", "added_mass", "damping"]].values.tolist() == [[1, 310, 30]]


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


@pytest.mark.parametrize("declaration,reason", [
    ("FREQUENCY = ", "frequency"), ("FREQUENCY = 0.5000", "Duplicate"),
    ("FREQUENCY = 5D-1", "Duplicate"),
])
def test_matrix_key_reuse(tmp_path, declaration, reason):
    path = tmp_path / "repeated.lis"
    first = "ADDED MASS MATRIX\n" + matrix(300) + "\nDAMPING MATRIX\n" + matrix(30)
    second = "ADDED MASS MATRIX\n" + matrix(100) + "\nDAMPING MATRIX\n" + matrix(10)
    path.write_text("\n" * 5 + "FREQUENCY = 0.5\n" + first + "\n" + declaration
                    + "\n" + second, encoding="utf-8")
    parser = analysis.AQWAParser(path)
    for read in (parser.parse, parser.validate_data_quality):
        with pytest.raises(ValueError, match=reason):
            read()


def test_repeated_damping_key(tmp_path):
    path = tmp_path / "damping.lis"
    text = ("FREQUENCY = 0.5\nADDED MASS MATRIX\n" + matrix(300)
            + "FREQUENCY = 5.0E-1\nDAMPING MATRIX\n" + matrix(30))
    path.write_text(text, encoding="utf-8")
    db = analysis.AQWAParser(path).parse()
    assert db.get_added_mass(0.5, 2, 2) == 300
    assert db.get_damping(0.5, 2, 2) == 30
    path.write_text(text + "DAMPING MATRIX\n" + matrix(10), encoding="utf-8")
    with pytest.raises(ValueError, match="Duplicate.*damping"):
        analysis.AQWAParser(path).parse()


def test_frequency_declaration_domain():
    extract = analysis.AQWADataExtractor.extract_frequency
    lines = ["header", "FREQUENCY = 5D-1 RAD/S"]
    assert extract(["header"]) is None
    assert extract(lines, np.int32(1)) == 0.5
    for token in ("", "NaN", "inf", "-1", "0_5", "False", "1j", "2020-01-01", "bad"):
        with pytest.raises(ValueError, match="frequency"):
            extract([f"FREQUENCY = {token}\n", *lines])
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2020-01-01"), 1+0j, "bad", -1, 0.5):
        with pytest.raises((TypeError, ValueError)):
            extract(lines, bad)
        if not isinstance(bad, str):
            with pytest.raises((TypeError, ValueError)):
                extract([bad])


def test_batch_matrix_collision(tmp_path):
    paths = [tmp_path / "first.lis", tmp_path / "second.lis"]
    for path, scale in zip(paths, (300, 100)):
        path.write_text("FREQUENCY = 0.5\nADDED MASS MATRIX\n" + matrix(scale)
                        + "DAMPING MATRIX\n" + matrix(30), encoding="utf-8")
    with pytest.raises(ValueError, match="Duplicate.*added_mass"):
        analysis.AQWAParser.batch_parse(paths, tmp_path)
    assert not list(tmp_path.glob("*.csv"))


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


def test_unpaired_lookups(tmp_path):
    path = tmp_path / "unpaired.lis"
    path.write_text("FREQUENCY = 0.5\nADDED MASS MATRIX\n" + matrix(300)
                    + "DAMPING MATRIX\n" + matrix(3)
                    + "FREQUENCY = 1.0\nADDED MASS MATRIX\n" + matrix(310)
                    + "DAMPING MATRIX\n" + matrix(5)
                    + "FREQUENCY = 1.5\nDAMPING MATRIX\n" + matrix(7))
    db = analysis.AQWAParser(path).parse()
    db.export_to_csv(tmp_path)
    for source in ("lis", "csv"):
        database = db if source == "lis" else analysis.CoefficientDatabase.from_csv(tmp_path)
        np.testing.assert_array_equal(database.frequencies, [0.5, 1, 1.5])
        assert database.get_added_mass(0.5, np.int32(2), "Heave") == 300
        assert database.get_added_mass_matrix(0.75)[2, 2] == (300 + 310) / 2
        assert database.get_damping(0.75, 2, 2) == (3 + 5) / 2
        assert database.get_damping_matrix(1.5)[2, 2] == 7
        with pytest.raises(ValueError, match="1.5"):
            database.validate_causality(2, 2)


def test_single_mass_without_damping():
    db = analysis.CoefficientDatabase()
    db.added_mass_matrices[1] = analysis.FrequencyDependentMatrix(1, np.eye(6), "added_mass")
    db.frequencies = np.array([1])
    assert db.get_added_mass(np.int32(1), 0, 0) == 1
    with pytest.raises(ValueError, match="interpolat"):
        db.get_added_mass(2, 0, 0)
    with pytest.raises(ValueError, match="damping"):
        db.get_damping(1, 0, 0)


def test_dc_mass_cannot_be_screened():
    w = np.arange(5) / 2
    # Z = 10 s / (1 + s)^2, A_inf = 100. The analytic DC mass is 110.
    mass = 100 + 10 * (1 - w**2) / (1 + w**2)**2
    damping = 20 * w**2 / (1 + w**2)**2
    for dc in (110, 50, 900, -1e6):
        mass[0] = dc
        with pytest.raises(ValueError, match="positive"):
            analysis.KramersKronigValidator.validate_pair(w, mass, damping)


def test_radiation_input_domains():
    check = analysis.KramersKronigValidator.validate_pair
    w = np.arange(1, 5, dtype=np.int32)
    assert check(w, [100]*4, [0]*4, np.int32(1)) == (True, 0)
    db = analysis.CoefficientDatabase()
    db.frequencies = w
    for freq in w:
        for kind, records in [("added_mass", db.added_mass_matrices),
                              ("damping", db.damping_matrices)]:
            records[freq] = analysis.FrequencyDependentMatrix(freq, np.eye(6), kind)
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2020-01-01"), 1+0j, "bad"):
        for index in range(4):
            args = [w, [100]*4, [0]*4, 0.1]
            args[index] = [1, bad, 3, 4] if index < 3 else bad
            with pytest.raises((ValueError, TypeError)):
                check(*args)
        for lookup in (db.get_damping, db.get_added_mass):
            for args in [(bad, 0, 0), (1, bad, 0), (1, 0, bad)]:
                with pytest.raises((ValueError, TypeError)):
                    lookup(*args)
        for args in [(bad, 0), (0, bad), (0, 0, bad)]:
            with pytest.raises((ValueError, TypeError)):
                db.validate_causality(*args)
        for args in [(bad, 1), (1, bad)]:
            with pytest.raises((ValueError, TypeError)):
                db.calculate_critical_damping_ratio(*args, 1, "Roll")
    with pytest.raises(ValueError):
        check(w, np.ma.array(w, mask=[0, 1, 0, 0]), w)


@pytest.mark.parametrize("kind", ["added_mass", "damping"])
def test_csv_numeric_aliases(tmp_path, kind):
    names = analysis.DOF_NAMES
    scale = 100 if kind == "added_mass" else 10
    old = pd.DataFrame(scale * np.eye(6), index=names, columns=names)
    legacy = tmp_path / f"{kind}_omega_0.5000.csv"
    old.to_csv(legacy)
    db = analysis.CoefficientDatabase()
    db.added_mass_matrices[0.5] = analysis.FrequencyDependentMatrix(0.5, 120*np.eye(6), "added_mass")
    db.damping_matrices[0.5] = analysis.FrequencyDependentMatrix(0.5, 30*np.eye(6), "damping")
    with pytest.raises(FileExistsError):
        db.export_to_csv(tmp_path)
    assert list(tmp_path.iterdir()) == [legacy]
    pd.testing.assert_frame_equal(pd.read_csv(legacy, index_col=0), old)


@pytest.mark.parametrize("kind", ["added_mass", "damping"])
def test_csv_duplicate_frequency(tmp_path, kind):
    names = analysis.DOF_NAMES
    for suffix, value in [("0.5000", 10), ("5e-1", 30)]:
        frame = pd.DataFrame(value*np.eye(6), index=names, columns=names)
        frame.to_csv(tmp_path / f"{kind}_omega_{suffix}.csv")
    with pytest.raises(ValueError, match="Duplicate"):
        analysis.CoefficientDatabase.from_csv(tmp_path)


def test_csv_export_domains(tmp_path):
    db = analysis.CoefficientDatabase()
    record = analysis.FrequencyDependentMatrix(np.int32(1), np.eye(6), "added_mass")
    for bad in (True, np.bool_(False), np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2020-01-01"), 1+0j, "bad", -1, np.inf):
        db.added_mass_matrices = {bad: record}
        with pytest.raises((TypeError, ValueError)):
            db.export_to_csv(tmp_path)
    db.added_mass_matrices = {np.int32(1): record}
    record.matrix = np.ma.masked_all((6, 6))
    with pytest.raises((TypeError, ValueError)):
        db.export_to_csv(tmp_path)
    assert not list(tmp_path.iterdir())
    record.matrix = np.eye(6)
    db.export_to_csv(tmp_path)
    assert (tmp_path / "added_mass_omega_1.0.csv").is_file()


def test_csv_boolean_column(tmp_path):
    names = analysis.DOF_NAMES
    frame = pd.DataFrame(np.eye(6), index=names, columns=names)
    frame["Yaw"] = True
    path = tmp_path / "damping_omega_1.csv"
    frame.to_csv(path)
    with pytest.raises((TypeError, ValueError)):
        analysis.CoefficientDatabase.from_csv(tmp_path)
    frame["Yaw"] = np.nan
    frame.to_csv(path)
    with pytest.raises(ValueError):
        analysis.CoefficientDatabase.from_csv(tmp_path)
