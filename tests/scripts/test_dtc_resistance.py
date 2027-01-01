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
