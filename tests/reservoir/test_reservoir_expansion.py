"""Value tests for cutoffs, well correlation and facies analysis (#5264)."""
import matplotlib
matplotlib.use("Agg")
import numpy as np
import pandas as pd
import pytest

from digitalmodel.reservoir import cutoffs as co
from digitalmodel.reservoir import facies_analysis as fa
from digitalmodel.reservoir import well_correlation as wc
from digitalmodel.reservoir.stratigraphic import plot_facies_track

D = np.arange(1000.0, 1010.0, 1.0)  # 10 samples, 1 m each (first/last half-weight)


def test_sample_thickness_sums_to_gross():
    dz = co.sample_thickness(D)
    assert dz.sum() == pytest.approx(9.0)
    assert dz[0] == pytest.approx(0.5)
    assert dz[4] == pytest.approx(1.0)


def test_sample_thickness_rejects_bad_depth():
    with pytest.raises(ValueError):
        co.sample_thickness([1.0, 1.0, 2.0])
    with pytest.raises(ValueError):
        co.sample_thickness([1.0])


def test_net_flag_phi_and_vsh():
    phi = [0.05, 0.12, 0.2, np.nan]
    vsh = [0.1, 0.1, 0.6, 0.1]
    assert co.net_flag(phi).tolist() == [False, True, True, False]
    assert co.net_flag(phi, vsh).tolist() == [False, True, False, False]


def test_pay_flag_adds_sw_cutoff():
    phi = [0.2, 0.2, 0.05]
    sw = [0.3, 0.8, 0.2]
    assert co.pay_flag(phi, sw).tolist() == [True, False, False]


def test_length_mismatch_raises():
    with pytest.raises(ValueError):
        co.pay_flag([0.2, 0.2], [0.3])


def test_net_to_gross_value():
    flag = np.array([0, 0, 1, 1, 1, 1, 0, 0, 0, 0], bool)
    assert co.net_to_gross(D, flag) == pytest.approx(4.0 / 9.0)


def test_net_to_gross_all_and_none():
    assert co.net_to_gross(D, np.ones(10, bool)) == pytest.approx(1.0)
    assert co.net_to_gross(D, np.zeros(10, bool)) == 0.0


def test_pay_zones_intervals():
    flag = np.array([0, 1, 1, 0, 0, 1, 0, 0, 0, 0], bool)
    z = co.pay_zones(D, flag)
    assert [(a["top"], a["base"]) for a in z] == [(1000.5, 1002.5), (1004.5, 1005.5)]
    assert co.pay_zones(D, flag, min_thickness=1.5)[0]["thickness"] == pytest.approx(2.0)
    assert len(co.pay_zones(D, flag, min_thickness=1.5)) == 1


def test_pay_zone_at_edge_uses_log_bounds():
    flag = np.array([1, 1] + [0] * 8, bool)
    z = co.pay_zones(D, flag)
    assert z[0]["top"] == 1000.0 and z[0]["base"] == pytest.approx(1001.5)


def test_cutoff_summary_values():
    phi = np.array([0.2] * 5 + [0.05] * 5)
    sw = np.array([0.3] * 3 + [0.9] * 2 + [0.3] * 5)
    s = co.cutoff_summary(D, phi, sw)
    assert s["gross"] == pytest.approx(9.0)
    assert s["net"] == pytest.approx(4.5)  # samples 0-4: 0.5+1+1+1+1
    assert s["pay"] == pytest.approx(2.5)
    assert s["net_to_gross"] == pytest.approx(0.5)
    assert s["mean_porosity_pay"] == pytest.approx(0.2)


def test_cutoff_summary_no_pay_is_nan():
    s = co.cutoff_summary(D, np.full(10, 0.01), np.full(10, 0.5))
    assert s["pay"] == 0.0 and np.isnan(s["mean_sw_pay"])


TOPS = {
    "W1": {"A": 1000.0, "B": 1050.0, "C": 1120.0},
    "W2": {"A": 1010.0, "B": 1070.0, "C": 1150.0},
    "W3": {"A": 1020.0, "C": 1190.0},
}


def test_tops_table_and_missing():
    t = wc.tops_table(TOPS, order=["A", "B", "C"])
    assert t.shape == (3, 3) and np.isnan(t.loc["W3", "B"])
    with pytest.raises(ValueError):
        wc.tops_table(TOPS, order=["A", "Z"])
    with pytest.raises(ValueError):
        wc.tops_table({})


def test_isochores_values_and_nan():
    iso = wc.isochores(wc.tops_table(TOPS, ["A", "B", "C"]))
    assert iso.loc["W1", "A-B"] == 50.0 and iso.loc["W2", "B-C"] == 80.0
    assert np.isnan(iso.loc["W3", "A-B"])


def test_check_order_flags_inversion():
    bad = {"W1": {"A": 1000.0, "B": 990.0}}
    assert wc.check_order(wc.tops_table(bad)) == [("W1", "A", "B")]
    assert wc.check_order(wc.tops_table(TOPS, ["A", "B", "C"])) == []


def test_flatten_on_datum():
    f = wc.flatten_on_datum(wc.tops_table(TOPS, ["A", "B", "C"]), "B")
    assert f.loc["W1", "A"] == -50.0 and f.loc["W2", "C"] == 80.0
    with pytest.raises(ValueError):
        wc.flatten_on_datum(wc.tops_table(TOPS), "Q")


def test_thickness_trend():
    t = wc.tops_table(TOPS, ["A", "B", "C"])
    r = wc.thickness_trend(t, {"W1": 0, "W2": 1000, "W3": 2000}, "A", "C")
    assert r["n"] == 3
    assert r["slope"] == pytest.approx(0.025)
    with pytest.raises(ValueError):
        wc.thickness_trend(t, {"W1": 0}, "A", "C")


def test_plot_correlation_runs():
    ax = wc.plot_correlation(wc.tops_table(TOPS, ["A", "B", "C"]), datum="A")
    assert len(ax.lines) == 3 and ax.yaxis_inverted()


FAC = ["sand", "sand", "shale", "shale", "shale", "sand", None, "silt", "silt", "sand"]


def test_facies_proportions_sum_to_one_and_exclude_nan():
    p = fa.facies_proportions(D, FAC)
    assert p.sum() == pytest.approx(1.0)
    # valid thickness: all but index 6 (1.0) -> 8.0; sand 0.5+1+1+0.5=3.0
    assert p["sand"] == pytest.approx(3.0 / 8.0)
    assert p["shale"] == pytest.approx(3.0 / 8.0)


def test_facies_proportions_by_count():
    p = fa.facies_proportions(D, FAC, by_thickness=False)
    assert p["sand"] == pytest.approx(4 / 9)


def test_facies_proportions_errors():
    with pytest.raises(ValueError):
        fa.facies_proportions(D, FAC[:5])
    with pytest.raises(ValueError):
        fa.facies_proportions(D, [None] * 10)


def test_proportions_by_group_rows_sum_to_one():
    t = fa.proportions_by_group({"W1": (D, FAC), "W2": (D, ["sand"] * 10)})
    assert t.loc["W2", "sand"] == 1.0 and t.loc["W2", "shale"] == 0.0
    assert t.sum(axis=1).tolist() == pytest.approx([1.0, 1.0])


def test_proportions_by_zone():
    t = fa.proportions_by_zone(D, FAC, {"upper": 1000.0, "lower": 1005.0})
    assert list(t.index) == ["upper", "lower"]
    assert t.loc["upper", "shale"] == pytest.approx(3.0 / 5.0)  # includes 0.5 m of sand above the top
    assert t.sum(axis=1).tolist() == pytest.approx([1.0, 1.0])


def test_thickness_stats_beds():
    s = fa.facies_thickness_stats(D, ["a", "a", "b", "b", "a", "a", "a", "b", "b", "b"])
    assert s.loc["a", "beds"] == 2 and s.loc["b", "beds"] == 2
    assert s["total"].sum() == pytest.approx(9.0)
    assert s.loc["a", "max"] == pytest.approx(3.0)


def test_transition_matrix_counts_and_probs():
    seq = ["a", "a", "b", "c", "a", "b"]
    m = fa.transition_matrix(seq, normalize=False)
    assert m.loc["a", "b"] == 2 and m.loc["b", "c"] == 1 and m.loc["c", "a"] == 1
    p = fa.transition_matrix(seq)
    assert p.loc["a", "b"] == 1.0 and p.loc["b"].sum() == pytest.approx(1.0)
    with pytest.raises(ValueError):
        fa.transition_matrix(["a", "a"])


def test_pay_zones_uneven_spacing_uses_midpoint_edges():
    # [H] depths 0, 1, 3, 4 m: midpoint edges 0, 0.5, 2.0, 3.5, 4.0.
    # Sample at 1 m spans 0.5 to 2.0 m (1.5 m), not 1 - 1.5/2 = 0.25 m.
    depth = np.array([0.0, 1.0, 3.0, 4.0])
    z = co.pay_zones(depth, [False, True, False, False])
    assert z == [{"top": pytest.approx(0.5), "base": pytest.approx(2.0),
                  "thickness": pytest.approx(1.5)}]
    # Zone thickness agrees with the flagged thickness net_to_gross uses.
    flag = [False, True, True, False]
    assert sum(r["thickness"] for r in co.pay_zones(depth, flag)) == pytest.approx(
        co.net_to_gross(depth, flag) * 4.0)


def test_missing_saturation_does_not_count_as_pay():
    result = co.cutoff_summary([100, 110, 120], [0.2] * 3, [0.4, -999.25, 0.4])
    assert result["pay"] == 10  # 5 m at each end
    assert result["mean_sw_pay"] == pytest.approx(0.4)
    assert not co.net_flag([1.2, 0.2], [0, -999.25]).any()


def test_missing_flag_has_no_thickness():
    depth, flags = [100, 110, 120], [False, np.nan, False]
    assert co.net_to_gross(depth, flags) == 0
    assert co.pay_zones(depth, flags) == []


def test_inversion_across_unpicked_top():
    table = pd.DataFrame([[1000, np.nan, 980]], columns=list("ABC"), index=["W"])
    assert wc.check_order(table) == [("W", "A", "C")]


def test_zone_splits_midpoint_interval():
    t = fa.proportions_by_zone([100, 110, 120], ["S", "M", "M"], {"A": 100, "B": 110})
    assert t.loc["A"].to_dict() == {"M": 0.5, "S": 0.5}  # 100-105 S, 105-110 M
    assert t.loc["B", "M"] == 1


def test_unknown_breaks_beds():
    beds = fa.facies_thickness_stats([100, 110, 120], ["S", None, "S"])
    assert beds.loc["S", "beds"] == 2
    assert beds.loc["S", "max"] == 5


def test_unknown_breaks_transitions():
    matrix = fa.transition_matrix(["S", None, "M", "S"], normalize=False)
    assert matrix.loc["S", "M"] == 0
    assert matrix.loc["M", "S"] == 1


@pytest.mark.parametrize("check", ["colors", "edges"])
def test_facies_mesh(check):
    from matplotlib.figure import Figure
    from matplotlib.backends.backend_agg import FigureCanvasAgg
    from matplotlib.colors import to_rgba

    fig = Figure()
    ax = fig.subplots()
    plot_facies_track(ax, pd.DataFrame({"Adj_Depth": [0, 2, 12], "KMeans": [1, 2, 1]}))
    FigureCanvasAgg(fig).draw()
    mesh = ax.collections[0]
    if check == "colors":
        np.testing.assert_allclose(mesh.get_facecolors(), [to_rgba(c) for c in ("blue", "red", "blue")])
    else:
        np.testing.assert_allclose(mesh.get_coordinates()[:, 0, 1], [0, 1, 7, 12])


def test_zone_requires_real_tops_and_depths():
    depth = np.array([100, 110, 120], dtype=np.int32)
    codes = ["S", "M", "M"]
    assert fa.proportions_by_zone(depth, codes, {"A": depth[0]}).loc["A", "S"] == 0.25
    for bad in (None, np.nan, np.inf, pd.NA, True, np.bool_(False), np.ma.masked,
                np.timedelta64(1, "ns"), np.datetime64("2026-01-01"), 1j, "100", "bad"):
        with pytest.raises((TypeError, ValueError), match="zone_tops"):
            fa.proportions_by_zone(depth, codes, {"A": bad})
        with pytest.raises((TypeError, ValueError), match="depth"):
            fa.proportions_by_zone([bad, 110, 120], codes, {"A": 100})


def test_blank_flag_keeps_both_end_intervals():
    depth = np.array([100, 110, 120], dtype=np.int32)
    for flags in ([True, "", True], [np.bool_(True), pd.NA, np.int32(1)],
                  [1, None, 1], [1, np.nan, 1], np.ma.array([1, 1, 1], mask=[0, 1, 0])):
        assert co.net_to_gross(depth, flags) == 0.5
        assert co.pay_zones(depth, flags) == [
            {"top": 100, "base": 105, "thickness": 5},
            {"top": 115, "base": 120, "thickness": 5},
        ]
    missing = pd.Series([pd.NA] * 3, dtype="boolean")
    assert co.net_to_gross(depth, missing) == 0
    assert co.pay_zones(depth, missing) == []


def test_invalid_flags_and_thickness_are_not_measurements():
    depth = [100, 110, 120]
    for bad in (1 + 0j, "bad", np.timedelta64(1, "ns"), np.datetime64("2026-01-01"), np.inf):
        with pytest.raises((TypeError, ValueError), match="flag"):
            co.net_to_gross(depth, [1, bad, 1])
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1j, "bad", -1):
        with pytest.raises((TypeError, ValueError), match="min_thickness"):
            co.pay_zones(depth, [1, 1, 1], min_thickness=bad)


def test_zone_labels_are_text_or_numeric_facies_codes():
    depth = [100, 110, 120]
    for bad in (True, np.bool_(False), np.timedelta64(1, "ns"), np.datetime64("2026-01-01"),
                np.ma.masked, 1j, np.inf, "  "):
        with pytest.raises((TypeError, ValueError), match="facies"):
            fa.proportions_by_zone(depth, ["S", bad, "M"], {"A": 100})
    for bad_name in (None, True, "", "  "):
        with pytest.raises(ValueError, match="zone_tops"):
            fa.proportions_by_zone(depth, ["S", "M", "M"], {bad_name: 100})
    table = fa.proportions_by_zone(depth, [np.int32(1), pd.NA, np.int32(2)], {"A": 100})
    assert table.loc["A"].to_dict() == {1: 0.5, 2: 0.5}
