"""L-bracket design sweep (#5906): generator, ranking and closed-form beam check.

Hand values (mm, N, MPa), worked independently of the module code:

- L bracket, length 150, width 40, thickness 8, flange 80 x 10, fillet 6:
  area = 10 * 80 + 150 * 8 + 36 * (1 - pi / 4) = 2000 + 7.725666 = 2007.725666;
  volume = 40 * area = 80309.0266 mm^3; mass = 80309.0266 * 7.85e-6 = 0.630426 kg
- Cantilever, F = 500 N, L = 150, b = 40, t = 8, station x = 75:
  sigma = 6 F (L - x) / (b t^2) = 6 * 500 * 75 / (40 * 64) = 225000 / 2560 = 87.890625 MPa
"""

import csv
import math
import shutil
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.cad import bracket_sweep as bs
from digitalmodel.cad.generators import expected_volume
from digitalmodel.cad.generators.families import l_bracket_profile

P = dict(length=150, width=40, thickness=8, flange_height=80, flange_thickness=10, fillet_r=6)
HAND_VOLUME = 40 * (10 * 80 + 150 * 8 + 36 * (1 - math.pi / 4))


# ---------------------------------------------------------------- generator


def test_l_bracket_volume_matches_hand_value():
    assert expected_volume("l_bracket", **P) == pytest.approx(80309.0266, rel=1e-8)
    assert HAND_VOLUME == pytest.approx(80309.0266, rel=1e-8)


def test_l_bracket_sharp_corner_volume():
    assert expected_volume("l_bracket", **{**P, "fillet_r": 0}) == pytest.approx(40 * 2000)


@pytest.mark.parametrize("bad", [
    {"thickness": 0}, {"width": -1}, {"length": float("nan")}, {"fillet_r": -1},
    {"flange_height": 8}, {"fillet_r": 72}, {"fillet_r": float("inf")},
])
def test_l_bracket_refuses_unbuildable_input(bad):
    with pytest.raises(ValueError):
        expected_volume("l_bracket", **{**P, **bad})


def test_l_bracket_profile_is_closed_and_bounded():
    segs = l_bracket_profile(**P)
    ends = [(s[1], s[-1]) for s in segs]
    for (_, end), (start, _) in zip(ends, ends[1:] + ends[:1]):
        assert end == start
    xs = [p[0] for s in segs for p in (s[1], s[-1])]
    zs = [p[1] for s in segs for p in (s[1], s[-1])]
    assert (min(xs), max(xs), min(zs), max(zs)) == (-10, 150, 0, 80)
    assert [s[0] for s in segs].count("arc") == 1


def test_l_bracket_solid_volume_matches_closed_form():
    pytest.importorskip("build123d")
    from digitalmodel.cad.generators import generate

    solid = generate("l_bracket", **P)
    assert solid.volume == pytest.approx(HAND_VOLUME, rel=1e-6)
    bb = solid.bounding_box()
    assert (bb.min.X, bb.max.X, bb.max.Y, bb.max.Z) == pytest.approx((-10, 150, 40, 80))


def test_read_concepts_refuses_unbuildable_row(tmp_path):
    t = tmp_path / "t.csv"
    t.write_text("concept_id,length,width,thickness,flange_height,flange_thickness,fillet_r\n"
                 "X1,150,40,8,80,10,90\n")
    with pytest.raises(ValueError):
        bs.read_concepts(t)


@pytest.mark.parametrize("name", ["thickness", "flange_thickness"])
@pytest.mark.parametrize("value", [20.0, 16.5, np.int32(20), np.float32(17)])
def test_concept_refuses_plate_thicker_than_fy_range(name, value):
    # fy = 355 MPa is the S355 value for t <= 16 mm only (345 MPa over 16 to 40 mm), so
    # 233 MPa at 20 mm would be screened as 233 / 236.67 = 0.9845 OK instead of 233 / 230 = 1.0130.
    with pytest.raises(ValueError, match="16"):
        bs.Concept("C11", **{**P, name: value})


def test_concept_accepts_16_mm_boundary():
    c = bs.Concept("T16", **{**P, "thickness": 16, "flange_thickness": np.int32(16), "flange_height": 90})
    assert c.thickness == 16


def test_read_concepts_refuses_20_mm_row(tmp_path):
    t = tmp_path / "t.csv"
    t.write_text("concept_id,length,width,thickness,flange_height,flange_thickness,fillet_r\n"
                 "C11,120,30,20,60,20,3\n", encoding="utf-8")
    with pytest.raises(ValueError, match="exceeds 16 mm"):
        bs.read_concepts(t)


def test_committed_table_has_30_unique_concepts():
    from pathlib import Path

    table = Path(__file__).resolve().parents[2] / "examples/cad/bracket_sweep/concepts_30.csv"
    concepts = bs.read_concepts(table)
    assert len(concepts) == 30
    assert len({tuple(c.params().values()) for c in concepts}) == 30


# ---------------------------------------------------------------- ranking


def _row(cid, mass, vm, defl):
    return {"concept_id": cid, "mass_kg": mass, "max_von_mises_mpa": vm, "max_deflection_mm": defl}


def test_rank_puts_passing_concepts_first_lightest_first():
    a = bs.ALLOWABLE_MPA
    rows = [_row("heavy_ok", 2.0, 0.5 * a, 1.0), _row("over_lo", 0.5, 1.2 * a, 3.0),
            _row("light_ok", 1.0, 0.9 * a, 2.0), _row("over_hi", 0.4, 2.0 * a, 4.0),
            _row("tie_stiff", 1.0, 0.8 * a, 1.5)]
    ranked = bs.rank(rows)
    assert [r["concept_id"] for r in ranked] == ["tie_stiff", "light_ok", "heavy_ok", "over_lo", "over_hi"]
    assert [r["rank"] for r in ranked] == [1, 2, 3, 4, 5]
    assert [r["status"] for r in ranked] == ["OK", "OK", "OK", "OVER", "OVER"]
    assert ranked[1]["utilisation"] == pytest.approx(0.9)


def test_rank_boundary_utilisation_one_is_ok():
    ranked = bs.rank([_row("edge", 1.0, bs.ALLOWABLE_MPA, 1.0)])
    assert ranked[0]["status"] == "OK"


@pytest.mark.parametrize("bad", [float("nan"), -1.0, float("inf")])
def test_rank_refuses_non_physical_result(bad):
    with pytest.raises(ValueError):
        bs.rank([_row("ok", 1.0, 100.0, 1.0), _row("bad", 1.0, bad, 1.0)])


@pytest.mark.parametrize("allowable", [-1.0, 0.0, float("nan"), float("inf"), True, "236"])
def test_rank_refuses_bad_allowable(allowable):
    # -1 MPa used to score a 233 MPa peak as 233 / -1 = -233, OK
    with pytest.raises(ValueError, match="allowable"):
        bs.rank([_row("C11", 1.0, 233.0, 1.0)], allowable=allowable)


def test_rank_accepts_numpy_scalars():
    rows = [_row("i32", np.int32(1), np.int32(100), np.int32(1)),
            _row("f32", np.float32(0.5), np.float32(300.0), np.float32(2.0))]
    ranked = bs.rank(rows, allowable=np.int32(200))
    assert [r["concept_id"] for r in ranked] == ["i32", "f32"]
    assert [r["status"] for r in ranked] == ["OK", "OVER"]
    assert ranked[0]["utilisation"] == pytest.approx(0.5)
    assert ranked[1]["utilisation"] == pytest.approx(1.5)


def test_rank_refuses_bool_and_missing_value():
    with pytest.raises(ValueError):
        bs.rank([_row("b", True, 100.0, 1.0)])
    with pytest.raises(ValueError):
        bs.rank([_row("none", 1.0, None, 1.0)])


def test_csv_and_html_written(tmp_path):
    rows = [{**_row("C1", 1.0, 100.0, 1.0), **{k: 1.0 for k in bs.PARAMS}, "peak_at_mm": "(0, 0, 0)",
             "n_nodes": 10, "n_elements": 2, "element_size_mm": 1.0, "mesh_volume_ratio": 1.0,
             "mesh_s": 0.1, "wall_s": 0.2}]
    ranked = bs.rank(rows)
    bs.write_csv(ranked, tmp_path / "r.csv", ["note <one>"])
    bs.write_html(ranked, tmp_path / "r.html", ["note <one>"])
    lines = (tmp_path / "r.csv").read_text().splitlines()
    assert lines[0] == "# note <one>" and lines[1].startswith("rank,concept_id,length")
    assert "note &lt;one&gt;" in (tmp_path / "r.html").read_text()


# ---------------------------------------------------------------- closed-form beam check


def test_beam_bending_stress_hand_value():
    assert bs.beam_bending_stress(500, 150, 75, 40, 8) == pytest.approx(87.890625, rel=1e-12)
    assert bs.beam_bending_stress(500, 150, 150, 40, 8) == 0.0


@pytest.mark.parametrize("args", [(0, 150, 75, 40, 8), (500, 150, 200, 40, 8), (500, 150, 75, 40, float("nan"))])
def test_beam_bending_stress_refuses_bad_input(args):
    with pytest.raises(ValueError):
        bs.beam_bending_stress(*args)


def test_closed_form_check_gate():
    assert bs.closed_form_check(104.9, 100.0)["status"] == "PASS"
    assert bs.closed_form_check(95.1, 100.0)["status"] == "PASS"
    assert bs.closed_form_check(105.1, 100.0)["status"] == "FAIL"
    with pytest.raises(ValueError):
        bs.closed_form_check(1.0, 0.0)


def test_five_percent_gate_is_inclusive_at_both_ends():
    # 105 / 100 - 1 = 0.050000000000000044 in floating point; |105 - 100| = 5 = 0.05 * 100
    assert bs.closed_form_check(105, 100)["status"] == "PASS"
    assert bs.closed_form_check(95, 100)["status"] == "PASS"
    assert bs.convergence_check(105, 100)["status"] == "PASS"
    assert bs.convergence_check(95, 100)["status"] == "PASS"
    assert bs.closed_form_check(-105, -100)["status"] == "PASS"
    assert bs.closed_form_check(105.000001, 100)["status"] == "FAIL"
    assert bs.closed_form_check(94.999999, 100)["status"] == "FAIL"
    assert bs.closed_form_check(np.int32(105), np.int32(100))["status"] == "PASS"
    assert bs.closed_form_check(105, 100)["error"] == pytest.approx(0.05)


@pytest.mark.parametrize("check", [bs.closed_form_check, bs.convergence_check])
@pytest.mark.parametrize("scale", [1, 100, 1e4, 1e-3])
def test_five_percent_gate_does_not_depend_on_units(check, scale):
    # review round 3: 0.95 and 1.05 against 1.00 failed while 95 and 105 against 100 passed;
    # |1.05 - 1.0| = 0.050000000000000044 in binary64
    ref = 100 / scale
    assert check(95 / scale, ref)["status"] == "PASS"
    assert check(105 / scale, ref)["status"] == "PASS"
    assert check(94.999999 / scale, ref)["status"] == "FAIL"
    assert check(105.000001 / scale, ref)["status"] == "FAIL"
    assert check(-105 / scale, -ref)["status"] == "PASS"


@pytest.mark.parametrize("fe, ref", [(2.85e-06, 3e-06), (0.00010395, 9.9e-05), (0.0001615, 0.00017),
                                     (0.000315, 0.0003), (3.15e-08, 3e-08), (1.05e-07, 1e-07)])
def test_five_percent_gate_endpoints_at_small_scales(fe, ref):
    # exact 5 % endpoints: binary64 |fe - ref| <= tol |ref| fails all six, and the bounds form
    # ref - tol |ref| <= fe <= ref + tol |ref| fails the first four (e.g. 3e-06 - 0.05 * 3e-06
    # = 2.8500000000000002e-06 > 2.85e-06); the gate compares the printed decimal values
    assert bs.closed_form_check(fe, ref)["status"] == "PASS"
    assert bs.closed_form_check(np.float64(fe), np.float64(ref))["status"] == "PASS"


def test_five_percent_gate_zero_tolerance_and_numpy_integers():
    assert bs.closed_form_check(np.int32(7), np.int64(7), 0)["status"] == "PASS"
    assert bs.closed_form_check(np.int32(95), np.int32(100), np.float64(0.05))["status"] == "PASS"
    assert bs.closed_form_check(0.1 + 0.2, 0.3, 0)["status"] == "FAIL"  # 0.30000000000000004


@pytest.mark.parametrize("args", [(100, float("nan")), (float("nan"), 100), (100, 100, float("nan")), (100, 100, -0.01),
                                  (float("inf"), 100), (100, float("-inf")), (100, 100, float("inf"))])
def test_closed_form_check_refuses_bad_input(args):
    with pytest.raises(ValueError):
        bs.closed_form_check(*args)


def test_each_solve_gets_its_own_directory(tmp_path, monkeypatch):
    """IDs 'A' and 'A_check_h2' used to share work/A_check_h2 between the sweep and the check."""
    seen = []

    def fake_solve(c, work_dir, *, load_n=500.0, element_size=None, keep_fields=False):
        seen.append(Path(work_dir).resolve())
        h = element_size or bs.default_element_size(c)
        return {"concept_id": c.concept_id, "element_size_mm": h, "n_elements": 1,
                "max_von_mises_mpa": 100.0, "max_deflection_mm": 1.0, "_nodes": None,
                "_fields": {"stresses": {}}}

    monkeypatch.setattr(bs, "solve_concept", fake_solve)
    monkeypatch.setattr(bs, "fe_top_fibre_stress", lambda *a, **k: (50.0, 10))
    concepts = [bs.Concept("A", **P), bs.Concept("A_check_h2", **P)]
    work = tmp_path / "work"
    bs.run_sweep(concepts, work)
    bs.check_concept(concepts[0], work)
    assert len(seen) == 4 and len(set(seen)) == 4, seen
    assert all(work.resolve() in d.parents for d in seen)
    with open(work / "sweep" / "index.csv", encoding="utf-8") as fh:
        assert [(r["directory"], r["concept_id"]) for r in csv.DictReader(fh)] == [("001", "A"), ("002", "A_check_h2")]
    with open(work / "check" / "index.csv", encoding="utf-8") as fh:
        assert [(r["directory"], r["concept_id"]) for r in csv.DictReader(fh)] == [("h", "A"), ("h2", "A")]


def test_ids_with_path_characters_stay_inside_work_root(tmp_path):
    dirs = bs.sweep_dirs([bs.Concept("../escape", **P), bs.Concept("a/b", **P)], tmp_path)
    assert [d.relative_to(tmp_path).as_posix() for d in dirs] == ["sweep/001", "sweep/002"]


needs_chain = pytest.mark.skipif(shutil.which("ccx") is None, reason="ccx not on PATH")


@needs_chain
def test_fe_mid_arm_stress_matches_beam_within_5_percent(tmp_path):
    """gmsh -> C3D10 -> ccx: top-fibre sigma_xx at mid-arm vs 6 F (L - x) / (b t^2)."""
    pytest.importorskip("gmsh")
    c = bs.Concept("T1", **P)
    r = bs.solve_concept(c, tmp_path / "T1", load_n=500.0, keep_fields=True)
    fe, n = bs.fe_top_fibre_stress(r["_nodes"], r["_fields"]["stresses"], c, 75.0)
    check = bs.closed_form_check(fe, 87.890625)
    assert n > 50
    assert check["status"] == "PASS", check
    assert r["mesh_volume_ratio"] == pytest.approx(1.0, abs=1e-3)
    assert 0 < r["utilisation"] < 5


def _uniaxial(stress):
    return dict.fromkeys(("syy", "szz", "sxy", "syz", "szx"), np.int16(0)) | {"sxx": stress}


def test_uniaxial_integer_overload():
    # Uniaxial von Mises equals |sigma_x|, above 355/1.5 MPa.
    assert bs.von_mises(_uniaxial(np.int16(260))) == 260 > bs.ALLOWABLE_MPA
    # Opposite normal stresses also overflow on subtraction under legacy promotion.
    biaxial = _uniaxial(np.int8(100)) | {"syy": np.int8(-100)}
    assert bs.von_mises(biaxial) == pytest.approx(100 * math.sqrt(3))


@pytest.mark.parametrize("first,stress", [(1, math.nan), (0, 260), (True, 260), (4, 260)])
def test_invalid_peak_node(first, stress):
    c = bs.Concept("arm", **{**P, "length": 100, "thickness": 10})
    nodes = [(5, 0, 10), (50, 0, 10), (100, 0, 10)]
    with pytest.raises(ValueError):
        bs.peak_von_mises(nodes, {first: _uniaxial(stress), 2: _uniaxial(100)}, c)


def test_fit_needs_more_than_one_station():
    c = bs.Concept("arm", **{**P, "length": 100, "thickness": 10})
    # sigma_x = 2(100-x) MPa. Three points at 55 cannot establish the slope.
    nodes = [(55, y, 10) for y in (0, 20, 40)]
    stresses = {i: _uniaxial(90) for i in (1, 2, 3)}
    with pytest.raises(ValueError):
        bs.fe_top_fibre_stress(nodes, stresses, c, 50)
    nodes[0], stresses[1] = (45, 0, 10), _uniaxial(110)
    assert bs.fe_top_fibre_stress(nodes, stresses, c, 50)[0] == pytest.approx(100)


@pytest.mark.parametrize("check", [bs.closed_form_check, bs.convergence_check])
@pytest.mark.parametrize("flag", [True, np.bool_(True)])
def test_boolean_cannot_relax_tolerance(check, flag):
    with pytest.raises(ValueError):
        check(190, 100, flag)
