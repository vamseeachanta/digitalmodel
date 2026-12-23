"""L-bracket design sweep (#5906): generator, ranking and closed-form beam check.

Hand values (mm, N, MPa), worked independently of the module code:

- L bracket, length 150, width 40, thickness 8, flange 80 x 10, fillet 6:
  area = 10 * 80 + 150 * 8 + 36 * (1 - pi / 4) = 2000 + 7.725666 = 2007.725666;
  volume = 40 * area = 80309.0266 mm^3; mass = 80309.0266 * 7.85e-6 = 0.630426 kg
- Cantilever, F = 500 N, L = 150, b = 40, t = 8, station x = 75:
  sigma = 6 F (L - x) / (b t^2) = 6 * 500 * 75 / (40 * 64) = 225000 / 2560 = 87.890625 MPa
"""

import math
import shutil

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
