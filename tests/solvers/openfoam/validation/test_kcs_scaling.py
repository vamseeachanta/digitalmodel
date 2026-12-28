"""KCS fixed-bare reference, row A of kcs_resistance_efd.yaml."""

from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.common.validate import non_negative_values
from digitalmodel.solvers.openfoam.validation import kcs_scaling as study


def test_recorded_kcs_diagnostics():
    """Pin the original reduction (ef7d0a280e). Native readings remain assumed."""
    import csv
    import json

    folder = study.ROOT / "docs/domains/openfoam/kcs-scaling"
    rows = json.loads((folder / "trend.json").read_text())
    with (folder / "trend.csv").open(newline="") as stream:
        exported = list(csv.DictReader(stream))
    cases = ["kcs_1x", "kcs_2x", "kcs_block"]
    assert [row["case"] for row in rows] == cases
    assert [row["case"] for row in exported] == cases
    expected = {
        "p_rgh_peak": [0.000387971, 0.000386619, 0.0040453],
        "k_peak": [8.60562e-05, 8.3676e-05, 0.00042888],
        "omega_peak": [6.21329e-06, 6.44043e-06, 3.88045e-05],
        "scatter_pct": [2.554920790620472, 2.834719594718895, 0.16354722018362278],
        "period_steps": [1360.0, 1316.0, 1660.0],
        "y_plus_min": [8.646302, 15.27997, 18.18564],
        "y_plus_mean": [263.3377, 703.4432, 808.6169],
        "y_plus_max": [4310.28, 12010.28, 6152.916],
        "solver_s": [715.0, 718.0, 676.0],
        "allrun_s": [748, 751, 680],
        "hull_faces": [3532, 3532, 1148],
        "patch_area_m2": [9.513220915251313, 38.05938513476591, 9.424699009535388],
        "displacement_m3": [1.6421628804618122, 13.137061775451906, 1.6389814614600593],
    }
    for field, values in expected.items():
        recorded = non_negative_values(field, [row[field] for row in rows])
        assert recorded.tolist() == values, field
        assert [row[field] for row in exported] == [str(v) for v in values], field


def test_retained_traces_alone_rule_out_refinement():
    """Use only equal-size Ct bins and the fixed bare tank reference to reject."""
    import json

    folder = study.ROOT / "docs/domains/openfoam/kcs-scaling"
    manifest = json.loads((folder / "manifest.json").read_text())
    rows = json.loads((folder / "trend.json").read_text())
    tank = study.ship.load_referent().ct
    assert manifest["tank_ct"] == tank
    cases = ["kcs_1x", "kcs_2x", "kcs_block"]
    for case, run, row in zip(cases, manifest["runs"], rows, strict=True):
        assert run["case"] == row["case"] == case
        key = "ct_40_step_means_from_1201"
        bins = non_negative_values(key, run[key])
        assert bins.shape == (20,)
        previous, final = bins.reshape(2, 10).mean(axis=1)
        drift = 100 * abs(final / previous - 1)
        assert final == pytest.approx(row["ct"], abs=1e-15)
        assert drift == pytest.approx(row["drift_pct"], abs=1e-11)

        # Within-bin variance is non-negative, so this bounds the raw scatter.
        lower_bound = 100 * bins[10:].std() / final
        assert lower_bound <= row["scatter_pct"]
        if case != "kcs_block":
            assert drift > 0.2
            assert lower_bound > 1.0
        if case != "kcs_2x":
            error = 100 * (final / tank - 1)
            assert error == pytest.approx(row["tank_error_pct"], abs=1e-11)
            assert abs(error) > 3.0
        assert row["status"] == "FAIL"


def test_resistance_reference_is_the_integral_variables_table():
    rows = study.ship.load_fixture()["reference_rows"]
    row = next(r for r in rows if r["id"] == study.ship.REFERENT_ROW_ID)
    table = row["reference_table"]
    assert "unnumbered integral variables" in table["page"].lower()
    assert "1.1-1" not in table["page"]
    assert table["url"].endswith("/Detail/KCS/kcs_integral_variables_table.htm")
    assert study.ship.load_referent().ct == 3.56e-3


def test_scale():
    a, b = study.configuration(1), study.configuration(2)
    assert b.froude == pytest.approx(a.froude)
    assert b.nu == pytest.approx(1.14180438e-6)
    assert b.wetted_surface == pytest.approx(4 * 9.4379)
    assert b.reynolds == pytest.approx(39597979.75)


def test_force_control(tmp_path):
    path = tmp_path / "force.dat"
    case = study.configuration(1)
    half = -0.25 * 998.8 * 9.4379 * 2.1962**2
    for ct, expected in [(0.00356, True), (0.00392, False)]:
        cv = 0.00283
        path.write_text(
            "".join(
                f"{i} {ct * half} 0 0 {(ct - cv) * half} 0 0 {cv * half} 0 0\n"
                for i in range(1, 2001)
            )
        )
        row = study.force_screen(path, case)
        assert row["tank_ok"] is expected
        assert row["cf_ittc57"] == pytest.approx(0.00283, abs=0.000005)
        assert row["cv_ok"]
        assert row["tank_error_pct"] == pytest.approx(100 * (ct / 0.00356 - 1))


def test_residual_window():
    header = "# Time p_rgh_initial k_initial omega_initial\n"
    history = header + "".join(
        f"{i} {0.02 if i == 1901 else 1e-6} 1e-7 2e-7\n" for i in range(1, 2001)
    )
    assert study.residual_peaks(history)["p_rgh"] == 0.02
    with pytest.raises(ValueError, match="Incomplete"):
        study.residual_peaks(history.rsplit("\n", 2)[0])
    with pytest.raises(ValueError, match="Invalid"):
        study.residual_peaks(history.replace("0.02", "nan"))


def test_missing_initial_column_cannot_pass_as_final(passing_row):
    header = "# Time p_rgh_initial k_initial omega_initial omega_final\n"
    history = header + "".join(f"{i} 1e-5 1e-5\t0.01\t1e-7\n" for i in range(1, 2001))
    peaks = study.residual_peaks(history)
    assert study.failures(dict(passing_row, omega_peak=peaks["omega"])) == ["omega"]
    with pytest.raises(ValueError, match="field count"):
        study.residual_peaks(history.replace("\t0.01\t", "\t\t"))


@pytest.mark.parametrize("iteration", [1, 1901, 2000])
@pytest.mark.parametrize("omega", ["", "0.01 1e-5"])
def test_residual_row_must_match_full_header(iteration, omega):
    header = "# Time p_rgh_initial k_initial omega_initial omega_final\n"
    history = header + "".join(
        f"{i} 1e-5 1e-5\t{omega if i == iteration else '0.01'}\t1e-7\n"
        for i in range(1, 2001)
    )
    with pytest.raises(ValueError, match=f"field count.*{iteration}\\b"):
        study.residual_peaks(history)


def test_residual_history_requires_text():
    for value in (
        False,
        np.bool_(True),
        np.int32(1),
        np.ma.masked,
        np.ma.array(1, mask=True),
        float("nan"),
        None,
        timedelta(0),
        np.timedelta64(1, "s"),
        datetime(2000, 1, 1),
        np.datetime64("NaT"),
        0j,
        b"# Time",
    ):
        with pytest.raises(TypeError, match="text"):
            study.residual_peaks(value)


def test_residual_history_requires_one_unambiguous_header():
    header = "# Time p_rgh_initial k_initial omega_initial\n"
    rows = "".join(f"{i} 0 0 0\n" for i in range(1, 2001))
    for text in (
        "",
        "malformed",
        rows,
        rows + header,
        header + header + rows,
        header.replace("omega_initial", "omega_final") + rows,
        header.rstrip() + " Time\n" + rows.replace(" 0\n", " 0 0\n"),
        header.rstrip() + " omega_initial\n" + rows.replace(" 0\n", " 0 0\n"),
    ):
        with pytest.raises(ValueError, match="header"):
            study.residual_peaks(text)


@pytest.mark.parametrize(
    "bad", ["nan", "inf", "-1", "null", "False", "0j", "bad", "0_0"]
)
def test_invalid_initial_residual_before_peak_window(bad):
    header = "# Time p_rgh_initial k_initial omega_initial\n"
    history = (
        header + f"1 0 {bad} 0\n" + "".join(f"{i} 0 0 0\n" for i in range(2, 2001))
    )
    with pytest.raises(ValueError, match="k_initial"):
        study.residual_peaks(history)


@pytest.fixture
def passing_row():
    return dict(
        mesh_ok=True,
        settling="settled",
        drift_pct=0.2,
        scatter_pct=1.0,
        p_rgh_peak=1e-4,
        k_peak=1e-4,
        omega_peak=1e-4,
        cv_ok=True,
        lpp_m=7.2786,
        tank_ok=True,
        pressure_ok=True,
    )


def test_unsettled_trace_is_not_a_pass(passing_row):
    # A quiet window cannot compensate for missing pressure cycles.
    row = dict(passing_row, settling="not settled")
    assert study.failures(row) == ["cycle settling"]
    row.update(settling="settled", k_peak=0.000100001)
    assert study.failures(row) == ["k"]
    row.update(k_peak=0.0001)
    assert study.failures(row) == []
    with pytest.raises(ValueError, match="settling"):
        study.failures(dict(row, settling="unknown"))


@pytest.mark.parametrize(
    ("key", "failure"),
    [
        ("mesh_ok", "checkMesh"),
        ("cv_ok", "ITTC"),
        ("tank_ok", "tank"),
        ("pressure_ok", "pressure"),
    ],
)
def test_checks_require_boolean_results(passing_row, key, failure):
    assert study.failures({**passing_row, key: False}) == [failure]
    for value in (float("nan"), None, 1, np.int32(1), np.bool_(True), "False"):
        with pytest.raises(ValueError, match=key):
            study.failures({**passing_row, key: value})


def test_only_double_length_can_omit_tank_checks(passing_row):
    row = dict(passing_row, tank_ok=False, pressure_ok=False)
    assert study.failures(row) == ["tank", "pressure"]
    for length in (None, float("nan"), 7.28, np.int32(1)):
        with pytest.raises((TypeError, ValueError), match="lpp_m"):
            study.failures(dict(row, lpp_m=length))
    row = dict(passing_row, lpp_m=14.5572, tank_ok=None, pressure_ok=None)
    assert study.failures(row) == []
    assert study.failures({k: v for k, v in row.items() if v is not None}) == []
    with pytest.raises(ValueError, match="cv_ok"):
        study.failures(dict(row, cv_ok=float("nan")))


def test_missing_screen_columns_are_rejected(passing_row):
    for key in passing_row:
        with pytest.raises((TypeError, ValueError), match=key):
            study.failures({k: v for k, v in passing_row.items() if k != key})


@pytest.mark.parametrize(
    "key", ["drift_pct", "scatter_pct", "p_rgh_peak", "k_peak", "omega_peak"]
)
def test_metrics_require_non_negative_real_values(passing_row, key):
    assert study.failures({**passing_row, key: np.int32(0)}) == []
    with pytest.raises(ValueError, match=key):
        study.failures({**passing_row, key: -1})


@pytest.mark.parametrize(
    "value",
    [
        False,
        np.bool_(False),
        np.ma.masked,
        np.ma.array(0, mask=True),
        float("nan"),
        float("inf"),
        None,
        timedelta(0),
        np.timedelta64(0, "s"),
        datetime(2000, 1, 1),
        np.datetime64("NaT"),
        0j,
        "0",
        "bad",
    ],
)
def test_invalid_values_are_rejected_in_every_field(passing_row, value):
    with pytest.raises((TypeError, ValueError), match="row"):
        study.failures(value)
    for key in passing_row:
        if value is False and isinstance(passing_row[key], bool):
            continue
        with pytest.raises((TypeError, ValueError), match=key):
            study.failures({**passing_row, key: value})


def test_structured_cutout():
    # Recreate the graded block before deformation, without an OpenFOAM install.
    from digitalmodel.solvers.openfoam.validation import kcs_block_mesh as block

    def axis(origin, *segments):
        steps = []
        for length, n, ratio in segments:
            weights = np.geomspace(1, ratio, n)
            steps.extend(length * weights / weights.sum())
        return (origin + np.cumsum([0, *steps])) * study.configuration(1).hull_scale

    x = axis(-26, (25.7, 11, 0.015), (6.65, 60, 1), (9.65, 9, 35))
    y = axis(-19, (18.4, 11, 0.012), (0.6, 10, 1))
    z = axis(-16, (15.764, 12, 0.012), (0.48, 8, 1), (0.18, 3, 1), (3.576, 9, 20))
    grid = np.stack(np.meshgrid(z, y, x, indexing="ij")[::-1], axis=-1)
    ref = study.geometry.build_kcs_model_surface()
    place = study.ship.hull_placement(study.configuration(1))
    ts = np.asarray(
        study.geometry.transform_surface(
            ref.triangles, mirror_x=True, translate=place["translate"]
        )
    )
    solid = block.solid_cells(grid, ts)
    assert (~solid).sum() == 51910
    faces = block.shell(solid)
    assert faces.shape == (1148, 4)
    fitted = block.fit(grid, faces, ts)
    assert np.allclose(fitted[:, -1, :, 1], 0)
    tris = (
        fitted.reshape(-1, 3)[faces][:, [[0, 1, 2], [2, 3, 0]]]
        .reshape(-1, 3, 3)
        .tolist()
    )
    area = 2 * study.geometry.wetted_surface_area(tris, place["waterline_z"])
    volume = 2 * study.geometry.enclosed_volume(tris, place["waterline_z"])
    assert area == pytest.approx(9.5609, rel=0.05)
    assert volume == pytest.approx(1.649, rel=0.05)


def test_published_traces(tmp_path, monkeypatch):
    import csv
    import json

    from scripts.reusable import kcs_scaling as runner

    folder = study.ROOT / "docs/domains/openfoam/kcs-scaling"
    manifest = json.loads((folder / "manifest.json").read_text())
    rows = json.loads((folder / "trend.json").read_text())
    assert manifest["scaling"] == "FAIL"
    assert manifest["grid_convergence_index"] is None
    assert rows[1]["tank_error_pct"] is None
    assert len(rows) == 3
    with (folder / "trend.csv").open() as stream:
        for row, record, evidence in zip(
            rows, csv.DictReader(stream), manifest["runs"], strict=True
        ):
            assert record == {k: "" if v is None else str(v) for k, v in row.items()}
            assert row["case"] == evidence["case"]
            blocks = evidence["ct_40_step_means_from_1201"]
            assert sum(blocks[10:]) / 10 == pytest.approx(row["ct"])
            assert 100 * abs(sum(blocks[10:]) / sum(blocks[:10]) - 1) == pytest.approx(
                row["drift_pct"]
            )
            assert row["ct"] == pytest.approx(row["cp"] + row["cv"])
            assert row["status"] == "FAIL" and row["time_to_gate_s"] is None
            assert row["failures"] == ", ".join(study.failures(row))

    # Replay the reduction from the retained evidence without native archives.
    archived = {
        row["case"]: (row, run)
        for row, run in zip(rows, manifest["runs"], strict=True)
    }
    monkeypatch.setattr(runner, "read_run", lambda root, config: archived[config.name])
    assert not runner.reduce_cases(tmp_path, tmp_path)
    rebuilt = json.loads((tmp_path / "manifest.json").read_text())
    assert "tank readback unconfirmed" not in rebuilt["untested"]
    assert rebuilt == manifest


@pytest.mark.parametrize("key", ["root", "out"])
def test_reduction_requires_directory_paths(tmp_path, key):
    from scripts.reusable import kcs_scaling as runner

    paths = {"root": tmp_path, "out": tmp_path}
    for value in (None, False, "bad", np.timedelta64(0, "s"), float("nan")):
        with pytest.raises(TypeError, match=key):
            runner.reduce_cases(**{**paths, key: value})


@pytest.fixture
def reducer(monkeypatch):
    from scripts.reusable import kcs_scaling as runner

    def read_run(root, config):
        row = {"cells": 1, "failures": "", "status": "PASS"}
        return row, {"build": "test", "sha256": {"kcs.stl": "same"}}

    monkeypatch.setattr(runner, "read_run", read_run)
    return runner.reduce_cases


@pytest.mark.parametrize("case", ["kcs_1x", "kcs_2x", "kcs_block"])
@pytest.mark.parametrize("destination", ["direct", "parent", "symlink"])
def test_reduction_preserves_run_manifest(tmp_path, reducer, case, destination):
    run = tmp_path / "runs" / case
    run.mkdir(parents=True)
    manifest = run / "manifest.json"
    original = b'{"allrun_rc": 0}\n'
    manifest.write_bytes(original)
    out = run
    if destination == "parent":
        out = run / ".." / case
    elif destination == "symlink":
        out = tmp_path / "report"
        out.symlink_to(run, target_is_directory=True)

    with pytest.raises(ValueError, match="out.*input run"):
        reducer(tmp_path, out)
    assert manifest.read_bytes() == original
    assert list(run.iterdir()) == [manifest]


@pytest.mark.parametrize(
    "name", ["manifest.json", "trend.json", "trend.csv", "comparison.png"]
)
@pytest.mark.parametrize("link", ["symlink", "hardlink"])
def test_reduction_refuses_linked_outputs(tmp_path, reducer, name, link):
    source = tmp_path / "runs" / "kcs_1x" / "manifest.json"
    source.parent.mkdir(parents=True)
    original = b'{"allrun_rc": 0}\n'
    source.write_bytes(original)
    out = tmp_path / "report"
    out.mkdir()
    if link == "symlink":
        (out / name).symlink_to(source)
    else:
        (out / name).hardlink_to(source)

    with pytest.raises(ValueError, match="linked output"):
        reducer(tmp_path, out)
    assert source.read_bytes() == original
    assert list(out.iterdir()) == [out / name]


@pytest.fixture
def plot_dir(tmp_path):
    folder = study.ROOT / "docs/domains/openfoam/kcs-scaling"
    for name in ("manifest.json", "trend.json"):
        (tmp_path / name).write_bytes((folder / name).read_bytes())
    return tmp_path


@pytest.mark.parametrize("link", ["symlink", "hardlink"])
def test_plot_preserves_linked_manifest(plot_dir, link):
    from scripts.reusable.kcs_scaling import plot

    source = plot_dir / "run" / "manifest.json"
    source.parent.mkdir()
    original = b'{"allrun_rc": 0}\n'
    source.write_bytes(original)
    target = plot_dir / "comparison.png"
    if link == "symlink":
        target.symlink_to(source)
    else:
        target.hardlink_to(source)

    with pytest.raises(ValueError, match="linked output.*comparison.png"):
        plot(plot_dir)
    assert source.read_bytes() == original
    assert target.samefile(source)


def test_plot_requires_directory_path():
    from scripts.reusable.kcs_scaling import plot

    for value in (
        False,
        np.bool_(True),
        np.int32(1),
        np.ma.masked,
        float("nan"),
        None,
        timedelta(0),
        np.timedelta64(1, "s"),
        datetime(2000, 1, 1),
        np.datetime64("NaT"),
        0j,
        "bad",
    ):
        with pytest.raises(TypeError, match="out must be a pathlib.Path"):
            plot(value)


@pytest.mark.parametrize("field", ["cv", "cf_ittc57", "ct_40_step_means_from_1201"])
def test_plot_rejects_invalid_evidence(plot_dir, field):
    import json

    from scripts.reusable.kcs_scaling import plot

    trace = field.startswith("ct_")
    path = plot_dir / ("manifest.json" if trace else "trend.json")
    data = json.loads(path.read_text())
    rows = data["runs"] if trace else data
    for value in (float("nan"), False, None, "bad"):
        if trace:
            rows[0][field][0] = value
        else:
            rows[0][field] = value
        path.write_text(json.dumps(data))
        with pytest.raises(ValueError, match=field):
            plot(plot_dir)
    for row in rows:
        del row[field]
    path.write_text(json.dumps(data))
    with pytest.raises(ValueError, match=field):
        plot(plot_dir)
    assert not (plot_dir / "comparison.png").exists()


def test_generated_block_case(tmp_path):
    config = study.configuration(1)
    case = study.generate(tmp_path, config, structured=True)
    script = (case / "Allrun").read_text()
    assert "subsetMesh -overwrite -patch hull water" in script
    assert "snappyHexMesh" not in script
    assert script.index("grep -q 'Mesh OK'") < script.index("interFoam")
    assert "(80 21 32)" in (case / "system/blockMeshDict").read_text()
    assert "Umean 2.1962;" in (case / "0.orig/U").read_text()
