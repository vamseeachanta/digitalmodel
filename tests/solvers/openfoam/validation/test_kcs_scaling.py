"""KCS fixed-bare reference, row A of kcs_resistance_efd.yaml."""

import pytest

from digitalmodel.solvers.openfoam.validation import kcs_scaling as study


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


def test_unsettled_trace_is_not_a_pass():
    # A quiet window cannot compensate for missing pressure cycles.
    row = dict(
        mesh_ok=True,
        settling="not settled",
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
    assert study.failures(row) == ["cycle settling"]
    row.update(settling="settled", k_peak=0.000100001)
    assert study.failures(row) == ["k"]
    row.update(k_peak=0.0001)
    assert study.failures(row) == []


def test_structured_cutout():
    # Recreate the graded block before deformation, without an OpenFOAM install.
    import numpy as np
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


def test_published_traces():
    import csv
    import json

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


def test_generated_block_case(tmp_path):
    config = study.configuration(1)
    case = study.generate(tmp_path, config, structured=True)
    script = (case / "Allrun").read_text()
    assert "subsetMesh -overwrite -patch hull water" in script
    assert "snappyHexMesh" not in script
    assert script.index("grep -q 'Mesh OK'") < script.index("interFoam")
    assert "(80 21 32)" in (case / "system/blockMeshDict").read_text()
    assert "Umean 2.1962;" in (case / "0.orig/U").read_text()
