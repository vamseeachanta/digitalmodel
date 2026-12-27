"""Case-definition tests for the solver baseline pack (#2300)."""

from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.solvers.benchmark import cases


def _read_gdf(path: Path):
    lines = path.read_text().splitlines()
    count = int(lines[3].split()[0])
    coords = [tuple(map(float, line.split())) for line in lines[4:]]
    panels = [coords[i : i + 4] for i in range(0, len(coords), 4)]
    return count, panels


def _normal(panel):
    (x1, y1, z1), (x2, y2, z2), (x3, y3, z3) = panel[0], panel[1], panel[2]
    a = (x2 - x1, y2 - y1, z2 - z1)
    b = (x3 - x1, y3 - y1, z3 - z1)
    return (
        a[1] * b[2] - a[2] * b[1],
        a[2] * b[0] - a[0] * b[2],
        a[0] * b[1] - a[1] * b[0],
    )


def test_barge_gdf_panel_count_and_header(tmp_path):
    path = cases.write_barge_gdf(tmp_path / "barge.gdf")
    count, panels = _read_gdf(path)
    assert count == cases.BARGE_PANELS == len(panels)
    # 100 x 20 x 8 m at 2 m plan / 1 m vertical spacing
    assert count == 50 * 10 + 2 * 50 * 8 + 2 * 10 * 8


def test_barge_gdf_normals_point_out_of_the_body(tmp_path):
    _, panels = _read_gdf(cases.write_barge_gdf(tmp_path / "barge.gdf"))
    half_l, half_b, draft = 50.0, 10.0, 8.0
    for panel in panels:
        cx = sum(p[0] for p in panel) / 4
        cy = sum(p[1] for p in panel) / 4
        cz = sum(p[2] for p in panel) / 4
        n = _normal(panel)
        # outward = from the body centre towards the panel centroid
        outward = (cx, cy, cz + draft / 2)
        assert sum(n[i] * outward[i] for i in range(3)) > 0
        assert -half_l - 1e-9 <= cx <= half_l + 1e-9
        assert -half_b - 1e-9 <= cy <= half_b + 1e-9
        assert -draft - 1e-9 <= cz <= 0.0


def test_diffraction_spec_is_fixed_and_references_mesh():
    spec = cases.diffraction_spec("barge.gdf")
    assert spec["vessel"]["geometry"]["mesh_file"] == "barge.gdf"
    assert len(spec["frequencies"]["values"]) == 20
    assert spec["wave_headings"]["values"] == [0.0, 45.0, 90.0, 135.0, 180.0]
    # displaced mass equals the barge displacement in sea water
    assert spec["vessel"]["inertia"]["mass"] == pytest.approx(100 * 20 * 8 * 1025.0)


def test_apdl_deck_contains_solve_and_fingerprint():
    deck = cases.apdl_deck()
    for token in ("SOLID186", "EQSLV,SPARSE", "SOLVE", "*CFOPEN,fingerprint,txt"):
        assert token in deck
    # *VWRITE must be followed immediately by its format line
    lines = deck.splitlines()
    i = lines.index(next(line for line in lines if line.startswith("*VWRITE")))
    assert lines[i + 1].startswith("(")


def test_apdl_deck_reads_designated_tip_node():
    assert "NODE(10,0.5,0.5)" in cases.apdl_deck()


def test_parse_mapdl_fingerprint(tmp_path):
    (tmp_path / "fingerprint.txt").write_text(
        " -0.123456789012E-02  -0.120000000000E-02       350000.       41000.\n"
    )
    fp = cases.parse_mapdl_fingerprint(tmp_path / "fingerprint.txt")
    assert fp == {"uz_min_m": -0.123456789012e-02, "uz_tip_m": -0.12e-02,
                  "nodes": 350000, "elements": 41000}


def test_parse_mapdl_elapsed():
    # format as written by MAPDL 2026 R1 (v261)
    text = (
        "Elapsed time spent obtaining a license            :        1.8 seconds\n"
        "Elapsed time spent computing solution             :       30.5 seconds\n"
        "Elapsed time in equation solver                :       27.4 seconds\n"
        "|        Elapsed Time (sec) =         50.585       Date  =  10/08/2026   |\n"
    )
    assert cases.parse_mapdl_elapsed(text) == {
        "licence_s": 1.8, "solution_s": 30.5, "equation_solver_s": 27.4,
        "total_s": 50.585}


def _fake_motorbike(root: Path) -> Path:
    (root / "system").mkdir(parents=True)
    (root / "system" / "controlDict").write_text(
        "application     simpleFoam;\nstartFrom       startTime;\n"
        "endTime         500;\nwriteInterval   100;\n"
        "functions\n{\n    #include \"streamLines\"\n"
        "    #include \"wallBoundedStreamLines\"\n    #include \"cuttingPlane\"\n"
        "    #include \"forceCoeffs\"\n    #include \"ensightWrite\"\n    #include \"solverInfo\"\n    #include \"graphFunctionObject\"\n    #include \"foamReport\"\n}\n"
    )
    (root / "system" / "decomposeParDict.6").write_text("numberOfSubdomains 6;\n")
    return root


def test_prepare_openfoam_case_edits_dictionaries(tmp_path):
    case = _fake_motorbike(tmp_path / "motorBike")
    cases.prepare_openfoam_case(case, n_procs=8)
    control = (case / "system" / "controlDict").read_text()
    assert "endTime         100;" in control
    assert "writeInterval   100;" in control
    assert '#include "forceCoeffs"' in control
    for dropped in ("streamLines", "cuttingPlane", "ensightWrite", "solverInfo",
                    "graphFunctionObject", "foamReport"):
        assert f'#include "{dropped}"' not in control
    decomp = (case / "system" / "decomposeParDict").read_text()
    assert "numberOfSubdomains 8;" in decomp
    assert "method          scotch;" in decomp
    # meshing is serial (parallel snappyHexMesh is not deterministic), so no
    # mesh decomposition is written
    assert not (case / "system" / "decomposeParDict.mesh").exists()


def test_parse_openfoam_procs_and_iterations():
    log = "nProcs : 8\nTime = 1\n\nTime = 2\n\nTime = 100\n\nEnd\n"
    assert cases.parse_openfoam_procs(log) == 8
    assert cases.parse_openfoam_last_time(log) == 100


def test_parse_force_coeffs_last_cd(tmp_path):
    dat = tmp_path / "coefficient.dat"
    dat.write_text(
        "# Time Cd Cs Cl CmRoll CmPitch CmYaw Cd(f) Cd(r) Cs(f) Cs(r) Cl(f) Cl(r)\n"
        "99\t0.41\t0\t0.05\n100\t0.4123\t0\t0.051\n"
    )
    assert cases.parse_force_coeffs(dat) == {"iterations": 100, "cd": 0.4123}


def test_parse_force_coeffs_uses_header_column(tmp_path):
    dat = tmp_path / "coefficient.dat"
    dat.write_text("# Time\tCl\tCd\n100\t0.05\t0.4\n")
    assert cases.parse_force_coeffs(dat)["cd"] == 0.4


def test_parse_cell_count():
    log = "Mesh stats\n    cells:            352129\n    faces:    1\n"
    assert cases.parse_cell_count(log) == 352129


def test_resolve_variants_dedupes_and_expands_all():
    assert cases.resolve_variants([1, "all"], cores=8) == [1, 8]
    assert cases.resolve_variants([8, "all"], cores=8) == [8]
    assert cases.resolve_variants([16, "all"], cores=8) == [8]
    assert cases.resolve_variants(["default"], cores=8) == ["default"]


def test_pack_folder_imports_standalone_with_stdlib_only():
    """Linux CFD hosts load the pack without the digitalmodel package."""
    import subprocess
    import sys

    solvers_dir = Path(cases.__file__).resolve().parents[1]
    code = (
        "import sys; sys.path.insert(0, sys.argv[1]);"
        "import benchmark.solvers as s, benchmark.compare;"
        "assert 'digitalmodel' not in sys.modules; print(sorted(s.CASES))"
    )
    out = subprocess.run([sys.executable, "-I", "-c", code, str(solvers_dir)],
                         capture_output=True, text=True, timeout=60)
    assert out.returncode == 0, out.stderr
    assert "openfoam" in out.stdout


def test_solver_module_imports_without_solvers_and_lists_every_case():
    from digitalmodel.solvers.benchmark import solvers

    assert set(solvers.CASES) == {"orcaflex", "orcawave", "aqwa", "mapdl", "openfoam"}
    for make in solvers.CASES.values():
        case = make()
        assert case.variants and callable(case.run)


# ------------------------------------------------- MAPDL licence class (#7050)


@pytest.fixture(autouse=True)
def _exe_dir(monkeypatch, tmp_path_factory):
    monkeypatch.tmp_exe_dir = tmp_path_factory.mktemp("bin")

_FP_LINE = " -0.123456789012E-02  -0.120000000000E-02       350000.       41000.\n"
_GOOD_OUT = (
    "Total number of cores requested : 4 (Shared Memory Parallel)\n"
    "Elapsed time spent computing solution             :       30.5 seconds\n"
)


def _fake_mapdl(monkeypatch, *, out_text, rc=0, stdout="", stderr="", fingerprint=True,
                exe=None, during=None):
    from digitalmodel.solvers.benchmark import solvers

    calls = []

    def fake_run(command, cwd, **_):
        calls.append(command)
        work = Path(cwd)
        (work / "bench.out").write_text(out_text)
        if fingerprint:
            (work / "fingerprint.txt").write_text(_FP_LINE)
        if during is not None:
            during(work)
        return solvers.subprocess.CompletedProcess(command, rc, stdout, stderr)

    if exe is None:
        exe = Path(monkeypatch.tmp_exe_dir) / "mapdl"
        exe.write_bytes(b"mapdl build 1")
    monkeypatch.setattr(solvers, "mapdl_executable", lambda: str(exe))
    monkeypatch.setattr(solvers.subprocess, "run", fake_run)
    return solvers, calls


@pytest.mark.parametrize("where", ["out", "stdout", "stderr"])
def test_mapdl_licence_denial_with_rc0_is_a_licence_failure(tmp_path, monkeypatch, where):
    denial = "*** ERROR *** License request failed for feature ansys\n"
    solvers, _ = _fake_mapdl(
        monkeypatch,
        out_text=_GOOD_OUT + (denial if where == "out" else ""),
        stdout=denial if where == "stdout" else "",
        stderr=denial if where == "stderr" else "",
    )
    result = solvers.run_mapdl(tmp_path, 4)
    assert result["ok"] is False
    assert result["failure_kind"] == "license"
    assert "licence failure" in result["error"]


def test_mapdl_licence_denial_outranks_exit_code(tmp_path, monkeypatch):
    solvers, _ = _fake_mapdl(monkeypatch, out_text="No license available for ansys\n",
                             rc=1, fingerprint=False)
    result = solvers.run_mapdl(tmp_path, 1)
    assert result["failure_kind"] == "license"


def test_mapdl_nonzero_exit_without_licence_text_is_solver_error(tmp_path, monkeypatch):
    solvers, _ = _fake_mapdl(monkeypatch, out_text="*** ERROR *** bad element\n",
                             rc=1, fingerprint=False)
    result = solvers.run_mapdl(tmp_path, 1)
    assert result["ok"] is False
    assert result["failure_kind"] == "solver_error"


def test_mapdl_clean_run_has_no_failure_kind(tmp_path, monkeypatch):
    np = pytest.importorskip("numpy")
    solvers, calls = _fake_mapdl(monkeypatch, out_text=_GOOD_OUT)
    result = solvers.run_mapdl(tmp_path, np.int32(4))
    assert result["ok"] is True and "failure_kind" not in result
    assert result["threads_observed"] == 4
    assert calls[0][calls[0].index("-np") + 1] == "4"


@pytest.mark.parametrize("cores", [True, None, 0, -1, 1.5, float("nan"),
                                   float("inf"), "4", 4j])
def test_mapdl_refuses_bad_core_count_before_launch(tmp_path, monkeypatch, cores):
    solvers, calls = _fake_mapdl(monkeypatch, out_text=_GOOD_OUT)
    with pytest.raises((TypeError, ValueError)):
        solvers.run_mapdl(tmp_path, cores)
    assert calls == []


def test_mapdl_refuses_numpy_bool_core_count(tmp_path, monkeypatch):
    np = pytest.importorskip("numpy")
    solvers, calls = _fake_mapdl(monkeypatch, out_text=_GOOD_OUT)
    with pytest.raises(TypeError):
        solvers.run_mapdl(tmp_path, np.bool_(True))
    assert calls == []


def test_failure_kind_reaches_the_receipt():
    from digitalmodel.solvers.benchmark import runner

    kept = runner._clean({"ok": False, "error": "x", "failure_kind": "license"}, 1)
    assert kept["failure_kind"] == "license"


@pytest.mark.parametrize("cores, flag", [(1, "1"), (4.0, "4"), (0.1 * 10, "1")])
def test_mapdl_core_count_on_its_lower_edge_and_whole_floats(tmp_path, monkeypatch,
                                                              cores, flag):
    solvers, calls = _fake_mapdl(monkeypatch, out_text=_GOOD_OUT)
    solvers.run_mapdl(tmp_path, cores)
    assert calls[0][calls[0].index("-np") + 1] == flag


# ------------------------------------------- MAPDL approved launch packet (#7049)


def test_mapdl_approved_packet_launches_and_matches_the_argv(tmp_path, monkeypatch):
    np = pytest.importorskip("numpy")
    solvers, calls = _fake_mapdl(monkeypatch, out_text=_GOOD_OUT)
    packet = solvers.mapdl_launch_packet(tmp_path, 4)
    assert calls == []
    assert set(packet.inputs) == {"deck"}
    result = solvers.run_mapdl(tmp_path, np.int32(4),
                               approved_launch_packet=packet.to_dict())
    assert result["ok"] is True, result
    assert tuple(calls[0]) == packet.argv


def test_mapdl_relative_work_dir_launches(tmp_path, monkeypatch):
    solvers, calls = _fake_mapdl(monkeypatch, out_text=_GOOD_OUT)
    (tmp_path / "work").mkdir()
    monkeypatch.chdir(tmp_path)
    packet = solvers.mapdl_launch_packet(Path("work"), 4)
    result = solvers.run_mapdl(Path("work"), 4, approved_launch_packet=packet)
    assert result["ok"] is True, result
    assert calls[0][calls[0].index("-i") + 1] == str(tmp_path.resolve() / "work" / "block.inp")


@pytest.mark.parametrize("change", ["executable", "cores", "work_dir"])
def test_mapdl_differing_launch_is_refused_before_launch(tmp_path, monkeypatch, change):
    solvers, calls = _fake_mapdl(monkeypatch, out_text=_GOOD_OUT)
    packet = solvers.mapdl_launch_packet(tmp_path, 4)
    cores, work = 4, tmp_path
    if change == "executable":
        Path(packet.executable).write_bytes(b"mapdl build 2")
    elif change == "cores":
        cores = 1
    else:
        work = tmp_path / "other"
        work.mkdir()
    result = solvers.run_mapdl(work, cores, approved_launch_packet=packet)
    assert result["ok"] is False
    assert result["failure_kind"] == "launch_packet"
    assert calls == []


def test_mapdl_deck_changed_during_the_run_fails(tmp_path, monkeypatch):
    solvers, calls = _fake_mapdl(
        monkeypatch, out_text=_GOOD_OUT,
        during=lambda work: (work / "block.inp").write_text("/EOF\n"))
    result = solvers.run_mapdl(tmp_path, 4)
    assert len(calls) == 1
    assert result["ok"] is False and result["failure_kind"] == "launch_packet"


def test_mapdl_missing_executable_file_is_refused_before_launch(tmp_path, monkeypatch):
    solvers, calls = _fake_mapdl(monkeypatch, out_text=_GOOD_OUT,
                                 exe=tmp_path / "absent" / "mapdl")
    result = solvers.run_mapdl(tmp_path, 4)
    assert result["failure_kind"] == "launch_packet"
    assert calls == []


def test_mapdl_launch_packet_is_none_without_mapdl(tmp_path, monkeypatch):
    from digitalmodel.solvers.benchmark import solvers

    monkeypatch.setattr(solvers, "mapdl_executable", lambda: None)
    assert solvers.mapdl_launch_packet(tmp_path, 4) is None


_BAD_PACKET = "packet must be a mapping|approved_launch_packet is missing"


@pytest.mark.parametrize("packet", [True, 1, 4.0, float("nan"), "packet", b"x", 4j,
                                    ["argv"], {}])
def test_mapdl_refuses_malformed_approved_packet(tmp_path, monkeypatch, packet):
    solvers, calls = _fake_mapdl(monkeypatch, out_text=_GOOD_OUT)
    with pytest.raises((TypeError, ValueError), match=_BAD_PACKET):
        solvers.run_mapdl(tmp_path, 4, approved_launch_packet=packet)
    assert calls == []


def test_mapdl_refuses_numpy_bool_approved_packet(tmp_path, monkeypatch):
    np = pytest.importorskip("numpy")
    solvers, calls = _fake_mapdl(monkeypatch, out_text=_GOOD_OUT)
    with pytest.raises(TypeError, match=_BAD_PACKET):
        solvers.run_mapdl(tmp_path, 4, approved_launch_packet=np.bool_(True))
    assert calls == []


@pytest.mark.parametrize("other_directory", [True, False])
def test_mapdl_refusal_preserves_existing_deck(tmp_path, monkeypatch, other_directory):
    solvers, calls = _fake_mapdl(monkeypatch, out_text=_GOOD_OUT)
    packet = solvers.mapdl_launch_packet(tmp_path, 4)
    work = tmp_path
    if other_directory:
        work = tmp_path / "other"
        work.mkdir()
    deck = work / "block.inp"
    original = b"! retained edits\r\n/EOF\r\n"
    deck.write_bytes(original)
    result = solvers.run_mapdl(work, 4, approved_launch_packet=packet)
    assert deck.read_bytes() == original
    assert not result["ok"] and result["failure_kind"] == "launch_packet"
    assert not calls


@pytest.mark.parametrize("change", ["missing", "generator"])
def test_mapdl_requires_approved_file_and_current_generator(tmp_path, monkeypatch, change):
    solvers, calls = _fake_mapdl(monkeypatch, out_text=_GOOD_OUT)
    packet = solvers.mapdl_launch_packet(tmp_path, 4)
    deck = tmp_path / "block.inp"
    original = deck.read_bytes()
    if change == "missing":
        deck.unlink()
    else:
        monkeypatch.setattr(cases, "apdl_deck", lambda: "/EOF\n")
    result = solvers.run_mapdl(tmp_path, 4, approved_launch_packet=packet)
    assert not result["ok"] and result["failure_kind"] == "launch_packet"
    assert not calls
    if change == "missing":
        assert not deck.exists()
    else:
        assert deck.read_bytes() == original
