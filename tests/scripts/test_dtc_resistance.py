"""Check the DTC force comparison independently of a live OpenFOAM run."""

import gzip

import pytest

from scripts.reusable import dtc_resistance as dtc


def test_archived_dtc_windows(tmp_path, monkeypatch):
    monkeypatch.setenv("TMPDIR", str(tmp_path))
    forces, cycles = dtc.archived_history()
    # el Moctar et al., Table 4 at 1.668 m/s, and the retained 4,000-row CSV.
    assert dtc.TANK_N == 31.83
    assert dtc.compare(forces, 400) == pytest.approx(
        dict(
            previous_N=32.140072,
            total_N=31.7447595,
            pressure_N=5.9461629,
            viscous_N=25.7985985,
            drift_pct=1.22996769,
            scatter_pct=0.96950541,
            error_pct=-0.267799246,
        )
    )
    assert cycles["settling_verdict"] == "not settled"
    assert cycles["envelope_period"] == 1549
    assert dtc.compare(forces, 1549)["drift_pct"] == pytest.approx(2.80435651)
    assert -2 * cycles["central_value"]["total"]["mean"] == pytest.approx(31.513528)
    assert 2 * cycles["central_value"]["total"]["standard_error"] == pytest.approx(
        0.4966034
    )


@pytest.mark.parametrize(
    "row, column, replacement, error",
    [
        (0, 4, "viscous_x", "columns"),
        (3999, 0, "3998", "expected iterations 1 through 4000"),
        (4000, 7, "nan", "non-finite"),
        (3900, 4, "0", "sum"),
    ],
)
def test_bad_history(tmp_path, row, column, replacement, error):
    with gzip.open(dtc.ARCHIVE / "forces.csv.gz", "rt") as stream:
        rows = [line.strip().split(",") for line in stream]
    rows[row][column] = replacement
    path = tmp_path / "force.dat"
    path.write_text("# " + "\n".join(" ".join(fields) for fields in rows))
    with pytest.raises(ValueError, match=error):
        dtc.read_history(path)


def test_wrong_template(tmp_path):
    (tmp_path / "Allrun").write_text("modified")
    with pytest.raises(ValueError, match="mismatch in Allrun"):
        dtc.native_history(tmp_path)


@pytest.fixture(scope="module")
def archived_forces(tmp_path_factory):
    with pytest.MonkeyPatch.context() as mp:
        mp.setenv("TMPDIR", str(tmp_path_factory.mktemp("archive")))
        return dtc.archived_history()[0]


@pytest.mark.parametrize("width", [float("nan"), 400.0, "400", True, None])
def test_window_width_must_be_a_whole_row_count(archived_forces, width):
    # Second read, point 2: NaN raised TypeError from slicing instead.
    with pytest.raises(ValueError, match="whole number of rows"):
        dtc.compare(archived_forces, width)


@pytest.mark.parametrize(
    "factor, reason", [(1e-3, "kN"), (0.5, "no doubling"), (2.0, "doubled twice")]
)
def test_wrong_units_or_half_model_factor_are_rejected(archived_forces, factor, reason):
    # Second read, point 3: kN printed error_pct = -99.90 with no warning.
    with pytest.raises(ValueError, match="units .* doubled once"):
        dtc.compare(archived_forces * factor, 400)


def test_archive_needs_tmpdir(monkeypatch):
    # Second read, point 4: a bare KeyError without TMPDIR.
    monkeypatch.delenv("TMPDIR", raising=False)
    with pytest.raises(SystemExit, match="set TMPDIR"):
        dtc.archived_history()
