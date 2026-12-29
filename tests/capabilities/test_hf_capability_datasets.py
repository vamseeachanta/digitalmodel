"""Publication projections preserve observations; no engineering model is solved."""

import numpy as np
import pytest

from scripts.hf import build_capability_datasets as builder


def test_ipr_keeps_both_facets_and_every_curve_point(monkeypatch):
    """Hand projection: two pressure facets, one PI each, two points = four rows.

    All fixture numbers are arbitrary projection inputs, not model coefficients.
    Expected flow and pressure values are copied literally, without recomputation.
    """
    study = {
        "series": {
            "100": {
                "2.0": {"qmax": 9, "curve": [{"pwf": 100, "q": 0}, {"pwf": 0, "q": 9}]}
            },
            "200": {
                "2.0": {
                    "qmax": 18,
                    "curve": [{"pwf": 200, "q": 0}, {"pwf": 0, "q": 18}],
                }
            },
        }
    }
    monkeypatch.setattr(builder, "_load", lambda _: study)
    assert builder.ipr_rows() == [
        {
            "reservoir_pressure_psi": 100.0,
            "productivity_index_bopd_psi": 2.0,
            "flowing_pressure_psi": 100,
            "flow_rate_bopd": 0,
            "qmax_bopd": 9,
        },
        {
            "reservoir_pressure_psi": 100.0,
            "productivity_index_bopd_psi": 2.0,
            "flowing_pressure_psi": 0,
            "flow_rate_bopd": 9,
            "qmax_bopd": 9,
        },
        {
            "reservoir_pressure_psi": 200.0,
            "productivity_index_bopd_psi": 2.0,
            "flowing_pressure_psi": 200,
            "flow_rate_bopd": 0,
            "qmax_bopd": 18,
        },
        {
            "reservoir_pressure_psi": 200.0,
            "productivity_index_bopd_psi": 2.0,
            "flowing_pressure_psi": 0,
            "flow_rate_bopd": 18,
            "qmax_bopd": 18,
        },
    ]


@pytest.mark.parametrize(
    "function,study,expected",
    [
        (
            "anchor_holding_rows",
            {"series": {"sand|drag": [{"w": 3, "h": 7}]}},
            [
                {
                    "soil": "sand",
                    "anchor": "drag",
                    "weight_kn": 3,
                    "holding_capacity_kn": 7,
                }
            ],
        ),
        (
            "ship_resistance_rows",
            {"series": {"generic": [{"v": 3, "r": 7, "p": 9, "fn": 2}]}},
            [
                {
                    "hull": "generic",
                    "speed_knots": 3,
                    "resistance_kn": 7,
                    "effective_power_kw": 9,
                    "froude_number": 2,
                }
            ],
        ),
        (
            "viv_rows",
            {"series": {"member": [{"v": 3, "vr": 7, "status": "test", "sf": 9}]}},
            [
                {
                    "member": "member",
                    "current_speed_m_s": 3,
                    "reduced_velocity": 7,
                    "status": "test",
                    "safety_factor": 9,
                }
            ],
        ),
        (
            "pore_pressure_rows",
            {"series": [{"z": 3, "sv": 7, "eaton": 9, "bowers": 2, "pp": 9, "mw": 11}]},
            [
                {
                    "depth_ft": 3,
                    "overburden_ppg": 7,
                    "eaton_ppg": 9,
                    "bowers_ppg": 2,
                    "pore_pressure_ppg": 9,
                    "mud_weight_ppg": 11,
                }
            ],
        ),
        (
            "field_economics_rows",
            {"series": {"3": [{"p": 7, "npv": -9, "pb": None}]}},
            [
                {
                    "capex_musd": 3.0,
                    "oil_price_usd_bbl": 7,
                    "npv_musd": -9,
                    "payback_years": None,
                }
            ],
        ),
    ],
)
def test_additional_projections_preserve_units_facets_and_nulls(
    monkeypatch,
    function,
    study,
    expected,
):
    """Independent hand projection: each input leaf maps to one row.

    Arbitrary fixture values test field renaming; no physical relationship or
    acceptance threshold is asserted. None represents missing payback, not zero.
    Unit names follow the corresponding committed build_*_explorer.py generator.
    """
    monkeypatch.setattr(builder, "_load", lambda _: study)
    assert getattr(builder, function)() == expected


def test_existing_wall_projection_keeps_per_standard_checks():
    """Arbitrary values: two standards with disjoint checks must retain both."""
    doc = {
        "meta": {"od_mm": 9, "grade": "test"},
        "series": {
            "A": [{"w": 2, "u": 3, "g": "a", "safe": False, "checks": {"a": 3}}],
            "B": [{"w": 2, "u": 4, "checks": {"b": 4}}],
        },
    }
    rows = builder.wall_thickness_rows(doc)
    assert rows == [
        {
            "standard": "A",
            "wall_thickness_mm": 2,
            "utilisation": 3,
            "governing_check": "a",
            "safe": False,
            "check_a": 3,
            "od_mm": 9,
            "grade": "test",
        },
        {
            "standard": "B",
            "wall_thickness_mm": 2,
            "utilisation": 4,
            "governing_check": None,
            "safe": None,
            "check_b": 4,
            "od_mm": 9,
            "grade": "test",
        },
    ]


def test_existing_cp_projection_retains_all_three_facets():
    """One structure * one climate * two coatings * one life = two rows."""
    point = {"l": 3, "mass": 7, "n": 9, "im": 2, "if": 4}
    doc = {"series": {"structure": {"climate": {"bare": [point], "coated": [point]}}}}
    rows = builder.cathodic_protection_rows(doc)
    assert rows == [
        {
            "structure": "structure",
            "climate": "climate",
            "coating": coating,
            "design_life_years": 3,
            "anode_mass_kg": 7,
            "anode_count": 9,
            "current_mean_a": 2,
            "current_final_a": 4,
        }
        for coating in ("bare", "coated")
    ]


def test_existing_galvanic_projection_preserves_ordered_pairs():
    """Hand unpivot: two metals squared * one environment = four ordered pairs.

    Off-diagonal fixture values differ to expose accidental transposition.
    """
    doc = {
        "metals": ["a", "b"],
        "labels": ["A", "B"],
        "anodic_index_v": [2, 3],
        "environments": {
            "test": {
                "label": "Test",
                "allowable_v": 7,
                "verdict": [["aa", "ab"], ["ba", "bb"]],
                "delta_v": [[0, 4], [5, 0]],
                "rank": [[0, 1], [2, 0]],
                "anodic": [[None, "a"], ["b", None]],
            }
        },
    }
    rows = builder.galvanic_rows(doc)
    assert [(r["metal_a"], r["metal_b"], r["verdict"], r["delta_v"]) for r in rows] == [
        ("a", "a", "aa", 0),
        ("a", "b", "ab", 4),
        ("b", "a", "ba", 5),
        ("b", "b", "bb", 0),
    ]
    assert rows[1]["anodic_member"] == "a"
    assert rows[2]["rank"] == 2
    assert rows[2]["metal_b_anodic_index_v"] == 2
    assert rows[2]["allowable_delta_v"] == 7


def test_existing_large_sweep_is_a_lossless_pass_through():
    """The fixture is already tidy; no recalculation or flattening is required."""
    doc = {"rows": [{"t": 3, "T": 7, "M": 9}]}
    assert builder.wall_thickness_3d_rows(doc) == [{"t": 3, "T": 7, "M": 9}]


@pytest.mark.parametrize(
    "dataset,config,expected",
    [
        ("digitalmodel-integrity", "wall_thickness", 9 * 41),
        ("digitalmodel-corrosion", "cathodic_protection", 2 * 2 * 4 * 7),
        ("digitalmodel-corrosion", "galvanic_compatibility", 3 * 16 * 16),
        ("digitalmodel-artificial-lift", "ipr", 3 * 10 * 11),
        # 4 models in soft clay and 3 in each hard soil (no Stevpris MK5 value), 16 weights.
        ("digitalmodel-mooring", "anchor_holding", (4 + 3 + 3) * 16),
        ("digitalmodel-hydro", "ship_resistance", 3 * 25),
        ("digitalmodel-hydro", "viv", 3 * 25),
        ("digitalmodel-well", "pore_pressure", 19),
        ("digitalmodel-field-development", "field_economics", 3 * 15),
    ],
)
def test_committed_sidecar_cardinalities(dataset, config, expected):
    """Independent Cartesian counts from each source generator's declared grids.

    wall: build_wall_thickness_explorer.py, nine codes and 41 wall points.
    CP: build_cathodic_protection_explorer.py, structures/climates/coatings/lives.
    galvanic: build_galvanic_explorer.py, environments and ordered metal pairs.
    IPR: build_ipr_explorer.py, reservoir pressure/productivity/flowing pressure.
    anchor: build_anchor_holding_explorer.py, soils/anchors/weight points.
    ship and VIV: their build_*_explorer.py, three cases and 25 speeds each.
    pore: build_pore_pressure_explorer.py, 5000 through 14000 ft, step 500 ft:
          (14000 - 5000) / 500 + 1 = 19 points.
    economics: build_field_economics_explorer.py, three capex cases, 15 prices.
    These are export coverage checks, not independently qualified model answers.
    """
    assert len(builder.DATASETS[dataset][config]()) == expected


def test_original_json_export_command_includes_new_tables(tmp_path, monkeypatch):
    """The legacy command stays usable after the generated large input is supplied.

    Only the missing large sweep is substituted. Its arbitrary one-row fixture
    isolates the CLI contract without regenerating an engineering computation.
    """
    load = builder._load
    monkeypatch.setattr(
        builder,
        "_load",
        lambda source: (
            {"meta": {"grid": {"row_count": 1}}, "rows": [{"t": 3}]}
            if source.endswith("3d.json") else load(source)
        ),
    )
    monkeypatch.setattr(
        "sys.argv", ["build_capability_datasets", "--out", str(tmp_path)]
    )
    builder.main()
    import json

    assert (
        len(
            json.loads((tmp_path / "digitalmodel-artificial-lift/ipr.json").read_text())
        )
        == 330
    )
    assert len(list(tmp_path.rglob("*.json"))) == 16  # includes the CFD convergence sweeps


def _casing_doc():
    """Arbitrary projection inputs (not ratings): one product, two checks."""
    check = {"load_case": "c", "rating": 7.0, "max_load": 3.0,
             "min_design_factor": 2.0, "governing_depth_ft": 0.0,
             "required_design_factor": 1.5, "passes": True}
    return {
        "profiles": {"depth_ft": [0.0, 200.0], "frac_net_psi": [9.0, -2.0]},
        "products": [{
            "label": "p", "grade": "g", "od_in": 5.0, "weight_ppf": 9.0,
            "wall_in": 0.25, "id_in": 4.5, "d_over_t": 20.0,
            "ratings": {"burst_psi": 7.0, "collapse_psi": 6.0,
                        "body_yield_lbf": 8.0, "collapse_regime": "plastic"},
            "checks": {"burst": {**check, "mode": "burst"},
                       "tension": {**check, "mode": "tension"}},
            "passes_all": True, "max_frac_surface_pressure_psi": 5.0,
        }],
    }


def test_casing_checks_unpivot_one_row_per_product_and_mode():
    rows = builder.casing_design_check_rows(_casing_doc())
    assert [(r["product"], r["mode"], r["load_unit"]) for r in rows] == [
        ("p", "burst", "psi"), ("p", "tension", "lbf")]
    assert rows[1] == {
        "product": "p", "grade": "g", "od_in": 5.0, "weight_ppf": 9.0,
        "wall_in": 0.25, "id_in": 4.5, "d_over_t": 20.0,
        "burst_rating_psi": 7.0, "collapse_rating_psi": 6.0,
        "body_yield_lbf": 8.0, "collapse_regime": "plastic",
        "passes_all": True, "max_frac_surface_pressure_psi": 5.0,
        "mode": "tension", "load_case": "c", "load_unit": "lbf",
        "rating": 7.0, "max_load": 3.0, "min_design_factor": 2.0,
        "governing_depth_ft": 0.0, "required_design_factor": 1.5,
        "passes": True,
    }


def test_casing_profiles_zip_columns_and_accept_numpy_integers():
    doc = _casing_doc()
    doc["profiles"]["depth_ft"] = [np.int32(0), np.int32(200)]
    assert builder.casing_design_profile_rows(doc) == [
        {"depth_ft": 0.0, "frac_net_psi": 9.0},
        {"depth_ft": 200.0, "frac_net_psi": -2.0},
    ]


@pytest.mark.parametrize("bad", [float("nan"), None, True, 1j, "7", float("inf")])
@pytest.mark.parametrize("where", ["rating", "od_in", "burst_psi", "profile"])
def test_casing_projection_refuses_non_finite_or_non_real(bad, where):
    doc = _casing_doc()
    product = doc["products"][0]
    if where == "rating":
        product["checks"]["burst"]["rating"] = bad
    elif where == "od_in":
        product["od_in"] = bad
    elif where == "burst_psi":
        product["ratings"]["burst_psi"] = bad
    else:
        doc["profiles"]["frac_net_psi"][1] = bad
    fn = (builder.casing_design_profile_rows if where == "profile"
          else builder.casing_design_check_rows)
    with pytest.raises((TypeError, ValueError)):
        fn(doc)


@pytest.mark.parametrize("table,change", [
    ("checks", lambda d: d["products"][0]["checks"]["burst"].update(passes=1)),
    ("checks", lambda d: d["products"][0].update(passes_all=np.bool_(True))),
    ("checks", lambda d: d["products"][0]["checks"]["burst"].update(mode="shear")),
    ("checks", lambda d: d["products"][0].update(label="")),
    ("checks", lambda d: d["products"][0].update(grade=7)),
    ("checks", lambda d: d["products"][0]["checks"]["burst"].pop("max_load")),
    ("profiles", lambda d: d["profiles"]["frac_net_psi"].pop()),
    ("profiles", lambda d: d["profiles"].pop("depth_ft")),
    ("profiles", lambda d: d["profiles"].update(depth_ft=[-200.0, 0.0])),
    ("profiles", lambda d: d["profiles"].update(
        frac_net_psi=np.ma.masked_array([9.0, 2.0], mask=[0, 1]))),
])
def test_casing_projection_refuses_malformed_records(table, change):
    doc = _casing_doc()
    change(doc)
    fn = {"checks": builder.casing_design_check_rows,
          "profiles": builder.casing_design_profile_rows}[table]
    with pytest.raises((KeyError, TypeError, ValueError)):
        fn(doc)


def test_committed_casing_sidecar_cardinalities():
    """build_casing_design_explorer.py: eight products x four checks, and a
    61-point depth grid (0 to 12000 ft, step 200 ft: 12000 / 200 + 1 = 61)."""
    tables = builder.DATASETS["digitalmodel-well"]
    assert len(tables["casing_design_checks"]()) == 8 * 4
    profiles = tables["casing_design_profiles"]()
    assert len(profiles) == 61 and len(profiles[0]) == 6


def _sloshing_doc():
    """Arbitrary projection inputs shaped like sloshing-explorer.json."""
    return {
        "meta": {"roll_t": 12.0, "tol": 0.15, "cyl_d": 40.0, "tank_h": 26.0},
        "shapes": [
            {"key": "rectangular", "ratio": "h / L", "lc": "L",
             "curve": [[0.05, 0.6996], [1.5, 1.7723]]},
            # x = h / W = F / 1.5: F = 0.05 -> 0.0333 (Omega1 arbitrary here).
            {"key": "elliptical", "ratio": "fill fraction F", "lc": "W",
             "curve": [[np.float64(0.0333), np.float64(0.5)]]},
        ],
        "resonance": [
            {"h": 2.0, "fillpct": np.int32(8), "cyl": 15.5, "resonant": False},
            {"h": 3.0, "fillpct": 12, "cyl": 12.74, "resonant": True},
        ],
    }


def test_sloshing_curve_unpivots_shape_and_keeps_first_and_last_points():
    assert builder.sloshing_master_curve_rows(_sloshing_doc()) == [
        {"shape": "rectangular", "fill_ratio_basis": "h / L",
         "characteristic_length": "L", "fill_ratio": 0.05, "omega1": 0.6996},
        {"shape": "rectangular", "fill_ratio_basis": "h / L",
         "characteristic_length": "L", "fill_ratio": 1.5, "omega1": 1.7723},
        {"shape": "elliptical",
         "fill_ratio_basis": "h / W (= fill fraction F / 1.5 at width/height = 1.5)",
         "characteristic_length": "W", "fill_ratio": 0.0333, "omega1": 0.5},
    ]


def test_sloshing_resonance_copies_screen_inputs_and_numpy_integers():
    rows = builder.sloshing_resonance_rows(_sloshing_doc())
    assert rows[0] == {
        "fill_depth_m": 2.0, "fill_pct": 8.0, "first_mode_period_s": 15.5,
        "resonant": False, "roll_period_s": 12.0, "tolerance_fraction": 0.15,
        "cylinder_diameter_m": 40.0, "tank_height_m": 26.0,
    }
    assert rows[-1]["resonant"] is True and rows[-1]["fill_pct"] == 12.0


@pytest.mark.parametrize("bad", [float("nan"), None, True, np.bool_(True), 1j,
                                 "7", float("inf"), np.datetime64("2026-01-01")])
@pytest.mark.parametrize("where", ["ratio", "omega", "h", "fillpct", "cyl",
                                   "roll_t", "tol", "cyl_d", "tank_h"])
def test_sloshing_projection_refuses_non_finite_or_non_real(bad, where):
    doc = _sloshing_doc()
    if where == "ratio":
        doc["shapes"][1]["curve"][0][0] = bad
    elif where == "omega":
        doc["shapes"][0]["curve"][-1][1] = bad
    elif where in ("h", "fillpct", "cyl"):
        doc["resonance"][-1][where] = bad
    else:
        doc["meta"][where] = bad
    fn = (builder.sloshing_master_curve_rows if where in ("ratio", "omega")
          else builder.sloshing_resonance_rows)
    with pytest.raises((TypeError, ValueError)):
        fn(doc)


@pytest.mark.parametrize("table,change", [
    ("curve", lambda d: d["shapes"][0]["curve"].__setitem__(0, [0.0, 0.7])),
    ("curve", lambda d: d["shapes"][0]["curve"].__setitem__(0, [0.05])),
    ("curve", lambda d: d["shapes"][0]["curve"].__setitem__(0, [0.05, 0.7, 1.0])),
    ("curve", lambda d: d["shapes"][0].update(key="")),
    ("curve", lambda d: d["shapes"][0].update(key="spherical")),
    ("curve", lambda d: d["shapes"][0].update(key="  ")),
    ("curve", lambda d: d["shapes"][0].update(lc=None)),
    ("curve", lambda d: d["shapes"][0].pop("lc")),
    ("curve", lambda d: d["shapes"][0].update(curve=[])),
    ("resonance", lambda d: d["resonance"][0].update(resonant=1)),
    ("resonance", lambda d: d["resonance"][0].update(resonant=np.bool_(False))),
    ("resonance", lambda d: d["resonance"][0].update(fillpct=-1)),
    ("resonance", lambda d: d["resonance"][0].update(h=0.0)),
    ("resonance", lambda d: d["resonance"][0].pop("cyl")),
    ("resonance", lambda d: d["meta"].update(tol=-0.15)),
    ("resonance", lambda d: d["meta"].pop("roll_t")),
    ("resonance", lambda d: d.update(resonance=[])),
])
def test_sloshing_projection_refuses_malformed_records(table, change):
    doc = _sloshing_doc()
    change(doc)
    fn = {"curve": builder.sloshing_master_curve_rows,
          "resonance": builder.sloshing_resonance_rows}[table]
    with pytest.raises((KeyError, TypeError, ValueError)):
        fn(doc)


def test_committed_sloshing_sidecar_cardinalities_and_edges():
    """build_sloshing_explorer.py: rectangular and upright-cylinder curves step
    h/Lc 0.05 to 1.5 by 0.05 (30 points each); horizontal-cylinder and
    elliptical stop at Omega1 > 1.95 or F = 0.80 (15 committed points each);
    resonance steps fill depth 2.0 to 26.0 m by 0.5 m (49 points)."""
    tables = builder.DATASETS["digitalmodel-hydro"]
    curve = tables["sloshing_master_curve"]()
    assert len(curve) == 30 + 30 + 15 + 15
    rect = [r for r in curve if r["shape"] == "rectangular"]
    # Rectangular Omega1 = sqrt(pi tanh(pi x)), exact linear theory, 4 d.p.
    for r in (rect[0], rect[-1]):
        x = r["fill_ratio"]
        assert r["omega1"] == pytest.approx(
            np.sqrt(np.pi * np.tanh(np.pi * x)), abs=5e-5)
    screen = tables["sloshing_resonance_screen"]()
    assert len(screen) == 49
    assert screen[0]["fill_depth_m"] == 2.0 and screen[-1]["fill_depth_m"] == 26.0
    # docs/lookup/sloshing H4, applied to the 40 m cylinder. Compare the
    # unrounded period to the band before rounding the exported column.
    k = 1.84118378 / 20
    for i, r in enumerate(screen):
        h = 2 + i / 2
        period = 2 * np.pi / np.sqrt(9.80665 * k * np.tanh(k * h))
        assert r["fill_depth_m"] == h
        assert r["fill_pct"] == round(100 * h / 26)
        assert r["first_mode_period_s"] == round(period, 2)
        assert r["resonant"] is bool(10.2 <= period <= 13.8)


def test_committed_sloshing_curve_x_is_h_over_lc_for_every_shape():
    """_norm_curve stores x = h / Lc. Equivalent-rectangle shapes step F = 0.05
    by 0.05: horizontal cylinder x = F (Lc = D); elliptical x = F / 1.5 (Lc = W,
    width/height 1.5), so its 15 points run 0.0333 .. 0.5 (F 0.05 .. 0.75)."""
    curve = builder.DATASETS["digitalmodel-hydro"]["sloshing_master_curve"]()
    by_shape = {}
    for r in curve:
        by_shape.setdefault(r["shape"], []).append(r)
    assert set(by_shape) == set(builder._SLOSHING_X_BASIS)
    for key, rows in by_shape.items():
        assert {r["fill_ratio_basis"] for r in rows} == {builder._SLOSHING_X_BASIS[key]}
        assert all(r["fill_ratio_basis"].startswith("h / ") for r in rows)
    ell = [r["fill_ratio"] for r in by_shape["elliptical"]]
    assert ell == pytest.approx([0.05 * i / 1.5 for i in range(1, 16)], abs=5e-5)
    assert ell[0] == 0.0333 and ell[-1] == 0.5
    hor = [r["fill_ratio"] for r in by_shape["horizontal-cylinder"]]
    assert hor == pytest.approx([0.05 * i for i in range(1, 16)], abs=1e-9)


@pytest.mark.parametrize("shapes", [[], {}, ""])
def test_sloshing_requires_shapes(shapes):
    with pytest.raises(ValueError, match="shapes"):
        builder.sloshing_master_curve_rows({"shapes": shapes})


@pytest.mark.parametrize("curve", [((0.1, 1.0),), [{0: 0.1, 1: 1.0}], [None]])
def test_sloshing_requires_a_list_of_pairs(curve):
    doc = _sloshing_doc()
    doc["shapes"][0]["curve"] = curve
    with pytest.raises(ValueError, match="curve"):
        builder.sloshing_master_curve_rows(doc)


@pytest.mark.parametrize("field", ["shapes", "curve", "resonance"])
def test_sloshing_refuses_duplicate_observations(field):
    doc = _sloshing_doc()
    records = doc["shapes"][0]["curve"] if field == "curve" else doc[field]
    records.append(records[0])
    project = (builder.sloshing_resonance_rows if field == "resonance"
               else builder.sloshing_master_curve_rows)
    with pytest.raises(ValueError, match="duplicate"):
        project(doc)


@pytest.mark.parametrize("shape,lc,x", [
    ("horizontal-cylinder", "D", 1.0),
    ("elliptical", "W", 1 / 1.5),
    ("elliptical", "W", 1e308),
])
def test_sloshing_equivalent_rectangle_requires_a_free_surface(shape, lc, x):
    doc = {"shapes": [{"key": shape, "lc": lc, "curve": [[x, 1.0]]}]}
    with pytest.raises(ValueError, match="fill_ratio"):
        builder.sloshing_master_curve_rows(doc)


@pytest.mark.parametrize("record", [
    {"h": np.nextafter(26.0, 27.0), "fillpct": 100},
    {"h": 1e308}, {"fillpct": 101}, {"fillpct": 8.1}, {"fillpct": 99},
    {"resonant": True}, {"cyl": 12.0, "resonant": False},
])
def test_sloshing_screen_refuses_contradictory_rows(record):
    doc = _sloshing_doc()
    doc["resonance"][0].update(record)
    with pytest.raises(ValueError, match="fillpct|depth|resonant"):
        builder.sloshing_resonance_rows(doc)


@pytest.mark.parametrize("period", [10.2, 13.8])
@pytest.mark.parametrize("flag", [True, False])
def test_sloshing_screen_preserves_ambiguous_rounded_flags(period, flag):
    # Both sides of 12 s +/- 15% can round to the same hundredth of a second.
    doc = _sloshing_doc()
    doc["resonance"][0].update(h=26, fillpct=100, cyl=period, resonant=flag)
    doc["resonance"][1].update(h=0.1, fillpct=0)
    rows = builder.sloshing_resonance_rows(doc)
    assert rows[0]["resonant"] is flag
    assert [row["fill_pct"] for row in rows] == [100, 0]


@pytest.mark.parametrize("shape,lc,omega", [
    ("rectangular", "D", 0.7),
    ("elliptical", "L", 1.0),
    ("rectangular", "L", 1e308),
    ("upright-cylinder", "D", 2.0),
    ("horizontal-cylinder", "D", 1.9501),
])
def test_sloshing_curve_refuses_wrong_length_or_impossible_frequency(shape, lc, omega):
    doc = {"shapes": [{"key": shape, "lc": lc, "curve": [[0.1, omega]]}]}
    with pytest.raises(ValueError, match="lc|omega1"):
        builder.sloshing_master_curve_rows(doc)


def test_sloshing_screen_rounds_percent_in_generator_order():
    # _resonance_series: 100 * 23 / 40 = 57.5 rounds to 58.
    doc = _sloshing_doc()
    doc["meta"].update(tank_h=40, tol=0)
    doc["resonance"] = [{"h": 23, "fillpct": 58, "cyl": 12, "resonant": True}]
    assert builder.sloshing_resonance_rows(doc)[0]["fill_pct"] == 58


@pytest.mark.parametrize("key,lc,limit", [
    ("rectangular", "L", round(np.sqrt(np.pi), 4)),
    ("upright-cylinder", "D", round(np.sqrt(2 * 1.84118378), 4)),
    ("horizontal-cylinder", "D", 1.95),
    ("elliptical", "W", 1.95),
])
def test_sloshing_curve_frequency_limits(key, lc, limit):
    # docs/lookup/sloshing H1/H4 in deep water and _norm_curve's chart cutoff.
    point = [0.5, limit]
    doc = {"shapes": [{"key": key, "lc": lc, "curve": [point]}]}
    assert builder.sloshing_master_curve_rows(doc)[0]["omega1"] == limit
    point[1] = np.nextafter(limit, np.inf)
    with pytest.raises(ValueError, match="omega1"):
        builder.sloshing_master_curve_rows(doc)


def _dynacard_doc():
    """Arbitrary projection inputs shaped like dynacard-troubleshooting.json."""
    case = {"mode": "NORMAL", "seed": 7, "title": "t", "severity": "normal",
            "symptom": "s", "actions": ["a"], "classification": "NORMAL",
            "confidence": 1.0, "differential": [], "model_version": "1.0",
            "metrics": {"fluid_load_lbs": 9.0, "peak_load_lbs": 15.0,
                        "min_load_lbs": 4.0, "card_area_inlb": 11.0,
                        "area_vs_healthy_pct": 100.0},
            "n_points": 100}
    return {"cases": [case, {**case, "mode": "ROD_PARTING", "severity": "failure",
                             "classification": "ROD_PARTING", "confidence": 0.5,
                             "metrics": {**case["metrics"], "min_load_lbs": -1.0}}]}


def test_dynacard_cases_flatten_metrics_one_row_per_case():
    rows = builder.dynacard_case_rows(_dynacard_doc())
    assert [r["mode"] for r in rows] == ["NORMAL", "ROD_PARTING"]
    assert rows[1] == {
        "mode": "ROD_PARTING", "title": "t", "severity": "failure",
        "classification": "ROD_PARTING", "confidence": 0.5,
        "model_version": "1.0", "seed": 7, "n_points": 100,
        "fluid_load_lbs": 9.0, "peak_load_lbs": 15.0, "min_load_lbs": -1.0,
        "card_area_inlb": 11.0, "area_vs_healthy_pct": 100.0,
    }


def test_dynacard_cases_accept_numpy_integers():
    doc = _dynacard_doc()
    doc["cases"][0].update(seed=np.int32(7), n_points=np.int64(100))
    doc["cases"][0]["metrics"]["peak_load_lbs"] = np.int32(15)
    row = builder.dynacard_case_rows(doc)[0]
    assert (row["seed"], row["n_points"], row["peak_load_lbs"]) == (7, 100, 15.0)
    assert type(row["seed"]) is int and type(row["n_points"]) is int


@pytest.mark.parametrize("bad", [float("nan"), None, True, np.bool_(True), 1j, "7",
                                 float("inf"), np.datetime64("2026-01-01"),
                                 np.ma.masked])
@pytest.mark.parametrize("where", ["confidence", "seed", "n_points", "fluid_load_lbs",
                                   "min_load_lbs", "card_area_inlb",
                                   "area_vs_healthy_pct"])
def test_dynacard_projection_refuses_non_finite_or_non_real(bad, where):
    doc = _dynacard_doc()
    case = doc["cases"][0]
    (case if where in case else case["metrics"])[where] = bad
    with pytest.raises((TypeError, ValueError)):
        builder.dynacard_case_rows(doc)


@pytest.mark.parametrize("change", [
    lambda c: c.update(severity="minor"),
    lambda c: c.update(mode=""),
    lambda c: c.update(title=7),
    lambda c: c.update(classification=None),
    lambda c: c.update(confidence=1.0000001),
    lambda c: c.update(confidence=-0.1),
    lambda c: c.update(seed=7.5),
    lambda c: c.update(n_points=0),
    lambda c: c["metrics"].update(card_area_inlb=-1.0),
    lambda c: c["metrics"].update(peak_load_lbs=3.0),  # below min_load_lbs
    lambda c: c["metrics"].pop("fluid_load_lbs"),
    lambda c: c.pop("metrics"),
])
def test_dynacard_projection_refuses_malformed_records(change):
    doc = _dynacard_doc()
    change(doc["cases"][0])
    with pytest.raises((KeyError, TypeError, ValueError)):
        builder.dynacard_case_rows(doc)


@pytest.mark.parametrize("cases", [[], {}, "", None])
def test_dynacard_projection_refuses_empty_or_non_list_cases(cases):
    with pytest.raises((TypeError, ValueError)):
        builder.dynacard_case_rows({"cases": cases})


def test_dynacard_projection_refuses_duplicate_modes():
    doc = _dynacard_doc()
    doc["cases"][1]["mode"] = "NORMAL"
    with pytest.raises(ValueError, match="duplicate"):
        builder.dynacard_case_rows(doc)


def test_dynacard_edges_are_on_the_limits():
    """Confidence exactly 0 and 1, zero area and peak equal to min are kept."""
    doc = _dynacard_doc()
    doc["cases"][0].update(confidence=0.0)
    doc["cases"][1].update(confidence=0.1 * 10)  # 1.0 built from decimal steps
    doc["cases"][0]["metrics"].update(card_area_inlb=0.0, area_vs_healthy_pct=0.0,
                                      peak_load_lbs=4.0)
    rows = builder.dynacard_case_rows(doc)
    assert [r["confidence"] for r in rows] == [0.0, 1.0]


def test_committed_dynacard_sidecar_projects_eight_cases():
    """build_dynacard_troubleshooting.py USE_CASES: eight modes, the healthy
    baseline at exactly 100.0 % of its own card area."""
    rows = builder.DATASETS["digitalmodel-artificial-lift"]["dynacard_cases"]()
    assert len(rows) == 8 and len({r["mode"] for r in rows}) == 8
    normal = next(r for r in rows if r["mode"] == "NORMAL")
    assert normal["area_vs_healthy_pct"] == 100.0
    assert normal["card_area_inlb"] == 1130246.0


def test_sloshing_convergence_bundle_preserves_both_sweeps():
    import json

    from scripts.hf import capability_bundle

    files = capability_bundle.bundle_files("digitalmodel-hydro", license_id="mit")
    table = json.loads(files["manifest.json"])["tables"]["sloshing_convergence"]
    assert table["source"] == "docs/api/cfd/sloshing-convergence.json"
    assert table["generator"] == "scripts/cfd/run_sloshing_convergence.py"
    source = json.loads(files["sources/sloshing_convergence.json"])
    rows = [json.loads(line) for line in files["sloshing_convergence/train.jsonl"].splitlines()]
    assert len(rows) == 5 + 3
    assert rows == [
        {"sweep": sweep, "analytical_freq_hz": 0.758054,
         "cells_per_breadth": p["cells_per_breadth"], "dt_s": p["dt"],
         "freq_meas_hz": p["freq_meas_hz"], "rel_error_pct": p["rel_error_pct"],
         "runtime_s": p["runtime_s"], "predicted_runtime_s": p.get("predicted_runtime_s"),
         "cells": p.get("cells"), "timesteps": p.get("timesteps")}
        for sweep in ("mesh", "dt") for p in source[f"{sweep}_sweep"]
    ]
    # The generator reuses the 80-cell, 0.002 s run in both sweeps.
    assert rows[2]["freq_meas_hz"] == rows[6]["freq_meas_hz"] == 0.755701


@pytest.mark.parametrize("missing", [("mesh_sweep", "dt_sweep"), ("mesh_sweep",), ("dt_sweep",)])
def test_sloshing_convergence_requires_shared_run(missing):
    doc = builder._load("cfd/sloshing-convergence.json")
    # A failed shared simulation drops out of both sweeps in the generator.
    for sweep in missing:
        doc[sweep] = [
            p for p in doc[sweep] if (p["cells_per_breadth"], p["dt"]) != (80, 0.002)
        ]
    with pytest.raises(ValueError, match="shared run"):
        builder.sloshing_convergence_rows(doc)


def test_sloshing_convergence_rejects_ambiguous_shared_run():
    doc = builder._load("cfd/sloshing-convergence.json")
    shared = doc["dt_sweep"][1]
    # Both steps match the mesh step within tolerance, but differ from each other.
    doc["dt_sweep"] = [
        {**shared, "dt": shared["dt"] * (1 + offset)} for offset in (-0.75e-9, 0.75e-9)
    ]
    with pytest.raises(ValueError, match="shared run"):
        builder.sloshing_convergence_rows(doc)


def test_sloshing_convergence_numeric_edges():
    doc = builder._load("cfd/sloshing-convergence.json")
    doc["mesh_sweep"][0].update(cells_per_breadth=np.int32(1), cells=np.int32(1),
                                runtime_s=0, predicted_runtime_s=0, rel_error_pct=0)
    doc["dt_sweep"][-1]["timesteps"] = np.int32(1)
    rows = builder.sloshing_convergence_rows(doc)
    assert rows[0]["rel_error_pct"] == rows[0]["runtime_s"] == rows[0]["predicted_runtime_s"] == 0
    for value in (rows[0]["cells_per_breadth"], rows[0]["cells"], rows[-1]["timesteps"]):
        assert type(value) is int and value == 1


def test_sloshing_convergence_refuses_invalid_or_missing_numbers():
    project = builder.sloshing_convergence_rows
    common = ("analytical_freq_hz", "cells_per_breadth", "dt", "freq_meas_hz", "rel_error_pct", "runtime_s")
    for sweep, extra in (("mesh_sweep", ("cells", "predicted_runtime_s")), ("dt_sweep", ("timesteps",))):
        for key in common + extra:
            doc = builder._load("cfd/sloshing-convergence.json")
            records = [doc] if key == "analytical_freq_hz" else doc[sweep]
            lower = -1 if key in ("runtime_s", "predicted_runtime_s", "rel_error_pct") else 0
            for bad in (lower, True, np.bool_(False), np.ma.masked, np.nan, np.inf, None,
                        np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "bad"):
                records[-1][key] = bad
                with pytest.raises((TypeError, ValueError), match=key):
                    project(doc)
            for record in records:
                record.pop(key)
            with pytest.raises((TypeError, ValueError), match=key):
                project(doc)


def test_sloshing_convergence_refuses_malformed_or_conflicting_sweeps():
    project = builder.sloshing_convergence_rows
    with pytest.raises(ValueError, match="document"):
        project(None)
    for sweep in ("mesh_sweep", "dt_sweep"):
        doc = builder._load("cfd/sloshing-convergence.json")
        for invalid in ([], None, "bad", [None], [doc[sweep][0]] * 2):
            with pytest.raises(ValueError, match=sweep):
                project({**doc, sweep: invalid})
    for key, value in (("cells_per_breadth", 7.5), ("cells", 3.5), ("dt", 0.003)):
        doc = builder._load("cfd/sloshing-convergence.json")
        doc["mesh_sweep"][-1][key] = value
        with pytest.raises(ValueError, match=key):
            project(doc)
    doc = builder._load("cfd/sloshing-convergence.json")
    doc["dt_sweep"][1]["freq_meas_hz"] = 1
    with pytest.raises(ValueError, match="shared"):
        project(doc)
