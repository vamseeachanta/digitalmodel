"""Floater marine-systems screen, list and trim at ballast fill steps (#7720).

Comparators are written here independently of the module:

* plain small-weight arithmetic (sinkage w / TPM, trim w (x - LCF) / MCT,
  tan(list) = TCG / GM) for a box barge whose hydrostatics are closed forms;
* the wall-sided equilibrium tan(phi) (GM + BM tan^2(phi) / 2) = TCG with KM
  recomputed at the new draft, as a second method for the list.

Box barge: L = 100 m, B = 20 m, T = 5 m, rho = 1.025 t/m3 (assumed inputs, no
published case).
"""

import datetime
import json
import math

import numpy as np
import pytest

from digitalmodel.process_piping.floater_screen import ballast_list_trim, ballast_time

RHO = 1.025
L, B, T = 100.0, 20.0, 5.0
DISP = L * B * T * RHO  # 10250 t
KG = 6.0
KM_T = T / 2 + B**2 / (12 * T)
GM_L = T / 2 + L**2 / (12 * T) - KG
MCT = DISP * GM_L / L  # t m per m of trim
TPM = RHO * L * B  # t per m immersion

HYDRO = dict(displacement_t=DISP, kg_m=KG, tcg_m=0.0, km_t_m=KM_T, lcf_m=50.0,
             mct_t_m_per_m=MCT, tonnes_per_m_immersion=TPM, lbp_m=L)
TANK = dict(name="fwd stbd", capacity_m3=200.0, density_t_m3=RHO,
            x_m=80.0, y_m=5.0, z_m=2.0)


def test_full_tank_matches_small_weight_arithmetic():
    r = ballast_list_trim(hydrostatics=HYDRO, tanks=[TANK], fill_fractions=[1.0])
    step = r["steps"][0]
    w = 200.0 * RHO
    disp1 = DISP + w
    kg1 = (DISP * KG + w * 2.0) / disp1
    gm1 = KM_T - kg1
    tcg1 = w * 5.0 / disp1
    trim = -w * (80.0 - 50.0) / MCT  # by the stern positive
    assert step["added_mass_t"] == pytest.approx(w)
    assert step["displacement_t"] == pytest.approx(disp1)
    assert step["gm_t_m"] == pytest.approx(gm1, rel=1e-12)
    assert step["list_deg"] == pytest.approx(math.degrees(math.atan(tcg1 / gm1)), rel=1e-12)
    assert step["trim_change_m"] == pytest.approx(trim, rel=1e-12)
    assert step["sinkage_m"] == pytest.approx(w / TPM, rel=1e-12)
    assert step["draft_change_aft_m"] == pytest.approx(w / TPM + trim * 50.0 / L, rel=1e-12)
    assert step["draft_change_fwd_m"] == pytest.approx(w / TPM - trim * 50.0 / L, rel=1e-12)
    # 205 t at 30 m forward of LCF: about 0.368 m by the head and 1.73 deg to starboard.
    assert step["trim_change_m"] == pytest.approx(-0.36772, abs=5e-5)
    assert step["list_deg"] == pytest.approx(1.7305, abs=5e-4)
    json.dumps(r, allow_nan=False)


def test_list_agrees_with_wall_sided_box_at_new_draft():
    r = ballast_list_trim(hydrostatics=HYDRO, tanks=[TANK], fill_fractions=[1.0])
    step = r["steps"][0]
    w = 200.0 * RHO
    t1 = (DISP + w) / TPM
    bm1 = B**2 / (12 * t1)
    gm1 = t1 / 2 + bm1 - (DISP * KG + w * 2.0) / (DISP + w)
    tcg1 = w * 5.0 / (DISP + w)
    lo, hi = 0.0, 0.5
    for _ in range(200):
        mid = (lo + hi) / 2
        if math.tan(mid) * (gm1 + bm1 * math.tan(mid) ** 2 / 2) < tcg1:
            lo = mid
        else:
            hi = mid
    exact = math.degrees(lo)
    # KM held at the reference draft: the spread is reported, not hidden.
    spread = 100 * (step["list_deg"] / exact - 1)
    assert abs(spread) < 3.0


def test_free_surface_applies_only_to_part_filled_tanks():
    tank = dict(TANK, free_surface_inertia_m4=10.0 * 10.0**3 / 12)
    r = ballast_list_trim(hydrostatics=HYDRO, tanks=[tank], fill_fractions=[0.0, 0.5, 1.0])
    empty, half, full = r["steps"]
    assert empty["added_mass_t"] == 0.0
    assert empty["list_deg"] == pytest.approx(0.0)
    assert empty["free_surface_correction_m"] == 0.0
    w = 100.0 * RHO
    disp1 = DISP + w
    fsc = RHO * (10.0 * 10.0**3 / 12) / disp1
    gm1 = KM_T - (DISP * KG + w * 2.0) / disp1 - fsc
    assert half["free_surface_correction_m"] == pytest.approx(fsc, rel=1e-12)
    assert half["gm_t_m"] == pytest.approx(gm1, rel=1e-12)
    assert full["free_surface_correction_m"] == 0.0


def test_negative_gm_makes_list_not_established():
    hydro = dict(HYDRO, kg_m=KM_T + 0.5)
    r = ballast_list_trim(hydrostatics=hydro, tanks=[TANK], fill_fractions=[0.1])
    step = r["steps"][0]
    assert step["gm_t_m"] < 0
    assert step["list_deg"] is None
    assert step["list_status"] == "not established"
    json.dumps(r, allow_nan=False)


def test_rejects_bad_inputs_naming_them():
    with pytest.raises(ValueError, match="fill_fractions"):
        ballast_list_trim(hydrostatics=HYDRO, tanks=[TANK], fill_fractions=[1.2])
    with pytest.raises(ValueError, match="mct_t_m_per_m"):
        ballast_list_trim(hydrostatics=dict(HYDRO, mct_t_m_per_m="1"), tanks=[TANK],
                          fill_fractions=[1.0])
    missing = {k: v for k, v in HYDRO.items() if k != "lcf_m"}
    with pytest.raises(ValueError, match="lcf_m"):
        ballast_list_trim(hydrostatics=missing, tanks=[TANK], fill_fractions=[1.0])
    with pytest.raises(ValueError, match="tanks"):
        ballast_list_trim(hydrostatics=HYDRO, tanks=[], fill_fractions=[1.0])


def test_ballast_time_reports_list_and_trim_when_given():
    r = ballast_time(volume_m3=200.0, pump_flow_m3_h=100.0,
                     list_trim=dict(hydrostatics=HYDRO, tanks=[TANK],
                                    fill_fractions=[0.5, 1.0]))
    lt = r["list_and_trim"]
    assert [s["fill_fraction"] for s in lt["steps"]] == [0.5, 1.0]
    assert [s["time_h"] for s in lt["steps"]] == pytest.approx([1.0, 2.0])
    unset = ballast_time(volume_m3=200.0, pump_flow_m3_h=100.0)
    assert unset["list_and_trim"]["status"] == "not established"


def test_longitudinal_free_surface_increases_trim_of_part_filled_tank():
    # Rectangular tank 10 m long, 10 m wide: i_L = b l^3 / 12 about its own
    # transverse axis. MCT 1 m = D GM_L / L, so the virtual rise rho i_L / D of G
    # longitudinally lowers the moment to change trim to (D GM_L - rho i_L) / L.
    i_long = 10.0 * 10.0**3 / 12
    tank = dict(TANK, free_surface_inertia_long_m4=i_long)
    r = ballast_list_trim(hydrostatics=HYDRO, tanks=[tank], fill_fractions=[0.5, 1.0])
    half, full = r["steps"]
    w = 100.0 * RHO
    mct_fluid = (DISP * GM_L - RHO * i_long) / L
    assert half["mct_effective_t_m_per_m"] == pytest.approx(mct_fluid, rel=1e-12)
    assert half["trim_change_m"] == pytest.approx(-w * 30.0 / mct_fluid, rel=1e-12)
    assert half["free_surface_correction_long_m"] == pytest.approx(
        RHO * i_long / (DISP + w), rel=1e-12)
    # A full tank has no free surface: MCT and trim are those of a solid weight.
    assert full["mct_effective_t_m_per_m"] == pytest.approx(MCT, rel=1e-12)
    assert full["trim_change_m"] == pytest.approx(-2 * w * 30.0 / MCT, rel=1e-12)
    assert full["free_surface_correction_long_m"] == 0.0
    assert not any("longitudinal free-surface" in a for a in r["assumptions"])
    json.dumps(r, allow_nan=False)


def test_longitudinal_free_surface_omitted_is_stated():
    r = ballast_list_trim(hydrostatics=HYDRO, tanks=[TANK], fill_fractions=[0.5])
    assert r["steps"][0]["mct_effective_t_m_per_m"] == pytest.approx(MCT, rel=1e-12)
    assert any("longitudinal free-surface inertia not given" in w for w in r["warnings"])


def test_longitudinal_free_surface_exceeding_mct_makes_trim_not_established():
    tank = dict(TANK, free_surface_inertia_long_m4=2 * DISP * GM_L / RHO)
    r = ballast_list_trim(hydrostatics=HYDRO, tanks=[tank], fill_fractions=[0.5])
    step = r["steps"][0]
    assert step["trim_change_m"] is None
    assert step["trim_status"] == "not established"
    assert step["draft_change_fwd_m"] is None
    json.dumps(r, allow_nan=False)
    with pytest.raises(ValueError, match="free_surface_inertia_long_m4"):
        ballast_list_trim(hydrostatics=HYDRO,
                          tanks=[dict(TANK, free_surface_inertia_long_m4=-1.0)],
                          fill_fractions=[0.5])


def _box_row(draft):
    disp = L * B * draft * RHO
    return dict(displacement_t=disp, draft_m=draft, km_t_m=draft / 2 + B**2 / (12 * draft),
                lcf_m=50.0, mct_t_m_per_m=disp * (draft / 2 + L**2 / (12 * draft) - KG) / L)


BOX_TABLE = [_box_row(t) for t in (4.0, 4.5, 5.0, 5.5, 6.0)]


def test_hydrostatic_table_gives_km_mct_and_sinkage_at_the_new_draft():
    big = dict(TANK, capacity_m3=1500.0)  # 1537.5 t, 15 % of the displacement
    r = ballast_list_trim(hydrostatics=HYDRO, tanks=[big], fill_fractions=[1.0],
                          hydrostatic_table=BOX_TABLE)
    step = r["steps"][0]
    w = 1500.0 * RHO
    disp1 = DISP + w
    disps = [row["displacement_t"] for row in BOX_TABLE]

    def interp(key):
        import numpy as np
        return float(np.interp(disp1, disps, [row[key] for row in BOX_TABLE]))

    kg1 = (DISP * KG + w * 2.0) / disp1
    gm1 = interp("km_t_m") - kg1
    assert step["hydrostatics_basis"] == "table at the final displacement"
    assert step["km_t_m"] == pytest.approx(interp("km_t_m"), rel=1e-12)
    assert step["gm_t_m"] == pytest.approx(gm1, rel=1e-12)
    assert step["sinkage_m"] == pytest.approx(interp("draft_m") - T, rel=1e-12)
    assert step["mct_effective_t_m_per_m"] == pytest.approx(interp("mct_t_m_per_m"), rel=1e-12)
    assert step["trim_change_m"] == pytest.approx(-w * 30.0 / interp("mct_t_m_per_m"),
                                                  rel=1e-12)
    # Box closed forms at T1 = 5.75 m: sinkage is exact (draft is linear in
    # displacement); the KM interpolated between rows 0.5 m apart is 0.13 %
    # above the exact value, while KM held at the 5 m reference is 5.7 % above.
    t1 = disp1 / (RHO * L * B)
    assert step["sinkage_m"] == pytest.approx(t1 - T, rel=1e-12)
    km_exact = t1 / 2 + B**2 / (12 * t1)
    assert step["km_t_m"] / km_exact - 1 == pytest.approx(0.00127, abs=5e-5)
    assert KM_T / km_exact - 1 == pytest.approx(0.0570, abs=5e-4)
    json.dumps(r, allow_nan=False)


def test_hydrostatic_table_refuses_bad_rows_and_out_of_range():
    with pytest.raises(ValueError, match="hydrostatic_table"):
        ballast_list_trim(hydrostatics=HYDRO, tanks=[TANK], fill_fractions=[1.0],
                          hydrostatic_table=BOX_TABLE[:1])
    with pytest.raises(ValueError, match="hydrostatic_table"):
        ballast_list_trim(hydrostatics=HYDRO, tanks=[TANK], fill_fractions=[1.0],
                          hydrostatic_table=list(reversed(BOX_TABLE)))
    with pytest.raises(ValueError, match=r"hydrostatic_table\[1\].km_t_m"):
        bad = [dict(row) for row in BOX_TABLE]
        bad[1]["km_t_m"] = float("nan")
        ballast_list_trim(hydrostatics=HYDRO, tanks=[TANK], fill_fractions=[1.0],
                          hydrostatic_table=bad)
    huge = dict(TANK, capacity_m3=5000.0)  # final draft 7.5 m, above the table
    with pytest.raises(ValueError, match="outside the hydrostatic_table"):
        ballast_list_trim(hydrostatics=HYDRO, tanks=[huge], fill_fractions=[1.0],
                          hydrostatic_table=BOX_TABLE)


# Wall-sided tank 10 m x 10 m in plan, 2 m high, bottom at z = 1 m: 200 m3, and
# the liquid centroid rises as z = 1 + f h / 2, so a two-row table is exact.
WALL_TABLE = [dict(fill_fraction=0.0, x_m=80.0, y_m=5.0, z_m=1.0),
              dict(fill_fraction=1.0, x_m=80.0, y_m=5.0, z_m=2.0)]
WALL_TANK = {k: v for k, v in TANK.items() if k not in ("x_m", "y_m", "z_m")}


def test_centroid_table_moves_the_tank_centroid_with_fill_level():
    tank = dict(WALL_TANK, centroid_table=WALL_TABLE)
    r = ballast_list_trim(hydrostatics=HYDRO, tanks=[tank], fill_fractions=[0.5, 1.0])
    half, full = r["steps"]
    w = 100.0 * RHO
    kg1 = (DISP * KG + w * 1.5) / (DISP + w)  # centroid 1.5 m at half fill, not 2.0 m
    assert half["kg_m"] == pytest.approx(kg1, rel=1e-12)
    assert half["gm_t_m"] == pytest.approx(KM_T - kg1, rel=1e-12)
    assert half["tank_centroids"] == [{"name": "fwd stbd", "x_m": 80.0, "y_m": 5.0,
                                       "z_m": pytest.approx(1.5, rel=1e-12)}]
    # Full tank: same as the fixed centroid at z = 2 m.
    fixed = ballast_list_trim(hydrostatics=HYDRO, tanks=[TANK], fill_fractions=[1.0])
    assert full["kg_m"] == pytest.approx(fixed["steps"][0]["kg_m"], rel=1e-12)
    assert full["list_deg"] == pytest.approx(1.730463961529385, rel=1e-12)
    # 102.5 t, 0.5 m lower than the fixed centroid: KG falls by 102.5 * 0.5 / 10352.5.
    fixed_half = ballast_list_trim(hydrostatics=HYDRO, tanks=[TANK], fill_fractions=[0.5])
    drop = fixed_half["steps"][0]["kg_m"] - half["kg_m"]
    assert drop == pytest.approx(w * 0.5 / (DISP + w), rel=1e-9)
    assert not any("no shift with fill level" in a for a in r["assumptions"])
    json.dumps(r, allow_nan=False)


def test_centroid_table_interpolates_between_rows_and_counts_edges():
    rows = [dict(fill_fraction=0.0, x_m=80.0, y_m=6.0, z_m=0.0),
            dict(fill_fraction=0.3, x_m=80.0, y_m=5.0, z_m=1.0),
            dict(fill_fraction=1.0, x_m=np.int32(80), y_m=4.0, z_m=np.int32(3))]
    tank = dict(WALL_TANK, centroid_table=rows)
    r = ballast_list_trim(hydrostatics=HYDRO, tanks=[tank],
                          fill_fractions=[0.1 * 3, 0.65, 1.0])
    edge, mid, last = (s["tank_centroids"][0] for s in r["steps"])
    assert (edge["y_m"], edge["z_m"]) == pytest.approx((5.0, 1.0), rel=1e-9)
    assert (mid["y_m"], mid["z_m"]) == pytest.approx((4.5, 2.0), rel=1e-12)
    assert (last["x_m"], last["y_m"], last["z_m"]) == (80.0, 4.0, 3.0)
    # A last row built from ten 0.1 steps counts as full.
    tenths = sum([0.1] * 10)
    ok = [dict(WALL_TABLE[0]), dict(WALL_TABLE[1], fill_fraction=tenths)]
    r = ballast_list_trim(hydrostatics=HYDRO, tanks=[dict(WALL_TANK, centroid_table=ok)],
                          fill_fractions=[1.0])
    assert r["steps"][0]["tank_centroids"][0]["z_m"] == 2.0


@pytest.mark.parametrize("bad", [
    float("nan"), float("inf"), None, True, np.bool_(True), "2.0", 1 + 2j, np.ma.masked,
    datetime.datetime(2026, 1, 1), datetime.timedelta(days=1), np.timedelta64(1, "D")])
def test_centroid_table_refuses_bad_values(bad):
    for key in ("fill_fraction", "x_m", "y_m", "z_m"):
        rows = [dict(WALL_TABLE[0]), dict(WALL_TABLE[1])]
        rows[1][key] = bad
        with pytest.raises(ValueError, match=rf"centroid_table\[1\]\.{key} must"):
            ballast_list_trim(hydrostatics=HYDRO, fill_fractions=[0.5],
                              tanks=[dict(WALL_TANK, centroid_table=rows)])


def test_centroid_table_refuses_bad_shape():
    cases = [(WALL_TABLE[:1], "at least two rows"),
             ([dict(WALL_TABLE[0], fill_fraction=0.1), WALL_TABLE[1]], "from fill_fraction 0"),
             ([WALL_TABLE[0], dict(WALL_TABLE[1], fill_fraction=0.9)], "to 1"),
             ([WALL_TABLE[0], dict(WALL_TABLE[0], fill_fraction=0.0), WALL_TABLE[1]],
              "increase strictly"),
             ([WALL_TABLE[0], {"fill_fraction": 1.0, "x_m": 80.0, "y_m": 5.0}], "z_m"),
             ("rows", "at least two rows")]
    for rows, message in cases:
        with pytest.raises(ValueError, match=rf"centroid_table.*{message}"):
            ballast_list_trim(hydrostatics=HYDRO, fill_fractions=[0.5],
                              tanks=[dict(WALL_TANK, centroid_table=rows)])
    with pytest.raises(ValueError, match="centroid_table.*x_m"):
        ballast_list_trim(hydrostatics=HYDRO, fill_fractions=[0.5],
                          tanks=[dict(TANK, centroid_table=WALL_TABLE)])
