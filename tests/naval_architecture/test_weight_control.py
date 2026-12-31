# ABOUTME: Value tests for the weight-control register — roll-up, margins, moments,
# ABOUTME: growth, lightship check, CSV/XLSX and the round trip to the stability screen.
"""Weight-control register tests.

Hand-checked case (SWBS, revision A), policy estimated 10 % + 0.20 m,
calculated 5 % + 0.10 m, weighed 0::

    item  code  status      m [t]  VCG   LCG  TCG | margined  VCG'   Mv      ML     MT
    1     164   calculated  400    4.0   50    0  | 420       4.1    1722    21000    0
    2     233   weighed     100    2.0   20    0  | 100       2.0     200     2000    0
    3     310   estimated    50    6.0   30   +1  |  55       6.2     341     1650   55
    4     620   estimated    50   10.0   60   -1  |  55      10.2     561     3300  -55
    total                   600                   | 630               2824    27950    0

    bare:     W = 600 t, VCG = 2600/600 = 4.33333, LCG = 26500/600 = 44.16667
    margined: W = 630 t, VCG = 2824/630 = 4.48254, LCG = 27950/630 = 44.36508

The lightship check uses the published Series 60 inclining result
(OpenNAOE, Hydrostatics and Stability, ch. 10, Example 10.5: 2850.02 t,
VCG 6.852 m, LCG 57.58 m), as reproduced in test_inclining_experiment.py.
"""

import math
from types import SimpleNamespace

import pytest

from digitalmodel.naval_architecture.inclining_experiment import ShipCondition
from digitalmodel.naval_architecture.vessel_stability_screening import WeightItem
from digitalmodel.naval_architecture.weight_control import (
    MarginPolicy,
    RegisterItem,
    StatusMargin,
    WeightRegister,
    WeightStatus,
    compare_lightship,
    group_of,
    growth_history,
    lightship_items,
    loading_condition_config,
    read_register_csv,
    read_register_xlsx,
    rollup,
    to_loading_condition,
    write_register_csv,
    write_register_xlsx,
    write_rollup_csv,
)

POLICY = MarginPolicy.from_mapping(
    {
        "estimated": {"weight_fraction": 0.10, "vcg_allowance_m": 0.20},
        "calculated": {"weight_fraction": 0.05, "vcg_allowance_m": 0.10},
        "weighed": {"weight_fraction": 0.0, "vcg_allowance_m": 0.0},
    },
    basis="test policy",
)


def _rev_a():
    return [
        RegisterItem("1", "shell plating", "164", 400, 4.0, 50, 0, "calculated", "A"),
        RegisterItem("2", "main engine", "233", 100, 2.0, 20, 0, "weighed", "A"),
        RegisterItem("3", "switchboard", "310", 50, 6.0, 30, 1.0, "estimated", "A"),
        RegisterItem("4", "joinery", "620", 50, 10.0, 60, -1.0, "estimated", "A"),
    ]


def _register_abc():
    return WeightRegister(
        "SWBS",
        (
            *_rev_a(),
            RegisterItem("3", "switchboard", "310", 48, 6.0, 30, 1.0, "weighed", "B"),
            RegisterItem("5", "galley", "631", 10, 8.0, 40, 0, "estimated", "B"),
            RegisterItem(
                "4", "joinery", "620", 0, 0, 0, 0, "estimated", "C", removed=True
            ),
        ),
    )


def test_hand_checked_rollup_totals_and_moments():
    result = rollup(WeightRegister("SWBS", tuple(_rev_a())), POLICY)
    t = result.total
    assert t.count == 4
    assert t.mass_t == pytest.approx(600.0)
    assert t.margin_t == pytest.approx(30.0)
    assert t.margined_t == pytest.approx(630.0)
    assert t.base_vcg_m == pytest.approx(2600 / 600)
    assert t.base_lcg_m == pytest.approx(26500 / 600)
    assert t.base_tcg_m == pytest.approx(0.0, abs=1e-12)
    assert t.vertical_moment_t_m == pytest.approx(2824.0)
    assert t.longitudinal_moment_t_m == pytest.approx(27950.0)
    assert t.transverse_moment_t_m == pytest.approx(0.0, abs=1e-12)
    assert t.vcg_m == pytest.approx(4.4825397, abs=1e-7)
    assert t.lcg_m == pytest.approx(44.3650794, abs=1e-7)


def test_hand_checked_group_rows():
    result = rollup(WeightRegister("SWBS", tuple(_rev_a())), POLICY)
    assert [g.group for g in result.groups] == ["100", "200", "300", "600"]
    hull = result.group("100")
    assert hull.name == "Hull structure"
    assert (hull.margined_t, hull.margin_t) == pytest.approx((420.0, 20.0))
    assert hull.vertical_moment_t_m == pytest.approx(1722.0)
    assert hull.vcg_m == pytest.approx(4.1)
    assert hull.base_vcg_m == pytest.approx(4.0)
    electric = result.group("300")
    assert electric.margined_t == pytest.approx(55.0)
    assert electric.vcg_m == pytest.approx(6.2)
    assert electric.tcg_m == pytest.approx(1.0)
    assert electric.transverse_moment_t_m == pytest.approx(55.0)
    assert result.group("600").transverse_moment_t_m == pytest.approx(-55.0)
    assert math.fsum(g.margined_t for g in result.groups) == pytest.approx(
        result.total.margined_t
    )


def test_no_margin_policy_equals_bare_register():
    result = rollup(WeightRegister("SWBS", tuple(_rev_a())), MarginPolicy.none())
    t = result.total
    assert t.margin_t == 0.0
    assert (t.margined_t, t.vcg_m, t.lcg_m) == pytest.approx(
        (t.mass_t, t.base_vcg_m, t.base_lcg_m)
    )


def test_gyradius_point_masses_and_cuboid():
    """Two 50 t points at y = +-5 m: kxx = kzz = 5 m. A 12 x 6 x 3 m uniform
    cuboid: kxx = sqrt((6^2 + 3^2)/12), kyy = sqrt((12^2 + 3^2)/12)."""
    points = WeightRegister(
        "SFI",
        (
            RegisterItem("p", "port", "4", 50, 2, 10, -5, "weighed"),
            RegisterItem("s", "stbd", "4", 50, 2, 10, 5, "weighed"),
        ),
    )
    g = rollup(points, MarginPolicy.none()).gyradius
    assert g.mass_kg == pytest.approx(100_000.0)
    assert g.centroid_m == pytest.approx((10.0, 0.0, 2.0))
    assert (g.kxx, g.kyy, g.kzz) == pytest.approx((5.0, 0.0, 5.0))

    block = WeightRegister(
        "SFI",
        (
            RegisterItem(
                "b",
                "block",
                "2",
                20,
                3,
                10,
                0,
                "weighed",
                length_m=12,
                breadth_m=6,
                height_m=3,
            ),
        ),
    )
    g = rollup(block, MarginPolicy.none()).gyradius
    assert g.kxx == pytest.approx(math.sqrt(45 / 12))
    assert g.kyy == pytest.approx(math.sqrt(153 / 12))
    assert g.kzz == pytest.approx(math.sqrt(180 / 12))


def test_revisions_supersede_and_remove_items():
    reg = _register_abc()
    assert reg.revisions == ("A", "B", "C")
    assert [i.item_id for i in reg.items("A")] == ["1", "2", "3", "4"]
    at_b = {i.item_id: i for i in reg.items("B")}
    assert at_b["3"].mass_t == 48 and at_b["3"].status is WeightStatus.WEIGHED
    assert sorted(at_b) == ["1", "2", "3", "4", "5"]
    assert sorted(i.item_id for i in reg.items()) == ["1", "2", "3", "5"]


def test_growth_history_hand_checked():
    rows = growth_history(_register_abc(), POLICY)
    assert [r.revision for r in rows] == ["A", "B", "C"]
    a, b, c = rows
    assert (a.mass_t, a.margined_t, a.delta_mass_t) == pytest.approx((600, 630, 600))
    # B: item 3 50 -> 48 t weighed (55 -> 48 margined), item 5 +10 t (+11).
    assert b.mass_t == pytest.approx(608.0)
    assert b.margined_t == pytest.approx(634.0)
    assert b.delta_mass_t == pytest.approx(8.0)
    assert b.delta_margined_t == pytest.approx(4.0)
    assert b.mass_by_status_t == pytest.approx(
        {"estimated": 60.0, "calculated": 400.0, "weighed": 148.0}
    )
    # C: joinery (50 t, 55 margined at 10.2 m) removed.
    assert c.mass_t == pytest.approx(558.0)
    assert c.margined_t == pytest.approx(579.0)
    mv_c = 1722 + 200 + 48 * 6.0 + 11 * 8.2
    assert c.vcg_m == pytest.approx(mv_c / 579.0)
    assert c.delta_vcg_m == pytest.approx(c.vcg_m - b.vcg_m)


def test_lightship_comparison_against_published_inclining():
    measured = ShipCondition(2850.02, 6.852, 57.58)
    reg = WeightRegister(
        "SWBS",
        (
            RegisterItem("h", "hull", "100", 2000, 6.5, 58.0, 0, "weighed"),
            RegisterItem("m", "machinery", "200", 800, 7.55, 56.25, 0, "weighed"),
        ),
    )
    result = rollup(reg, POLICY)
    assert result.total.mass_t == pytest.approx(2800.0)
    assert result.total.base_vcg_m == pytest.approx(6.80)
    assert result.total.base_lcg_m == pytest.approx(57.50)
    cmp = compare_lightship(result, SimpleNamespace(lightship=measured))
    # (2850.02*6.852 - 2800*6.80)/50.02 = 488.33704/50.02
    assert cmp.unaccounted_t == pytest.approx(50.02)
    assert cmp.unaccounted_fraction == pytest.approx(50.02 / 2850.02)
    assert cmp.unaccounted_vcg_m == pytest.approx(9.76284, abs=1e-5)
    assert cmp.unaccounted_lcg_m == pytest.approx(62.05821, abs=1e-5)
    assert not cmp.margins_included


def test_lightship_comparison_balanced_register_has_no_centre():
    reg = WeightRegister("SFI", (RegisterItem("x", "all", "1", 100, 5, 40),))
    cmp = compare_lightship(rollup(reg, POLICY), ShipCondition(100.0, 5.0, 40.0))
    assert cmp.unaccounted_t == 0.0
    assert cmp.unaccounted_vcg_m is None and cmp.unaccounted_lcg_m is None
    with_margin = compare_lightship(
        rollup(reg, POLICY), ShipCondition(100.0, 5.0, 40.0), include_margins=True
    )
    assert with_margin.register_t == pytest.approx(110.0)
    assert with_margin.unaccounted_t == pytest.approx(-10.0)


# -- round trip: register -> loading condition -> stability screen ------------

DEADWEIGHT = [
    WeightItem("cargo", 3000.0, 6.0, 52.0, contents="solid"),
    WeightItem("fuel", 1000.0, 2.0, 40.0, fsm_t_m=410.0),
    WeightItem("ballast", 200.0, 1.0, 50.0, contents="pressed_full"),
]


def _barge_register():
    """Margined lightship = 3120 + 800*1.10 = 4000 t; VCG = (3120*5.0 +
    880*(4.8 + 0.2))/4000 = 5.0 m; LCG 50 m: the lightship of the
    hand-verified box-barge fixture in the stability workflow tests."""
    return WeightRegister(
        "SWBS",
        (
            RegisterItem("hull", "hull", "110", 2000, 5.0, 50, 0, "weighed"),
            RegisterItem("mach", "machinery", "250", 1120, 5.0, 50, 0, "weighed"),
            RegisterItem("outfit", "outfit", "640", 800, 4.8, 50, 0, "estimated"),
        ),
    )


def _hydro_rows():
    return [
        {
            "draft_m": t,
            "displacement_t": 1.025 * 100.0 * 20.0 * t,
            "km_m": t / 2.0 + 400.0 / (12.0 * t),
            "lcb_m": 50.0,
            "lcf_m": 50.0,
            "mct_t_m_per_cm": 170.8333333,
            "tpc_t_per_cm": 20.5,
        }
        for t in (2.0, 3.0, 4.0, 5.0, 6.0, 8.0)
    ]


HEELS = [0.0, 5.0, 10.0, 15.0, 20.0, 25.0, 30.0, 35.0, 40.0]


def _kn(heel_deg):
    """Wall-sided KN of the box barge at T = 4 m (KM = 2 + 400/48)."""
    km, bmt = 2.0 + 400.0 / 48.0, 400.0 / 48.0
    return [
        km * math.sin(math.radians(p))
        + 0.5 * bmt * math.tan(math.radians(p)) ** 2 * math.sin(math.radians(p))
        for p in heel_deg
    ]


@pytest.mark.parametrize("by_group", [False, True])
def test_round_trip_register_to_stability_screen(tmp_path, by_group):
    from digitalmodel.vessel_stability_screening.workflow import router

    result = rollup(_barge_register(), POLICY)
    assert result.total.margined_t == pytest.approx(4000.0)
    assert result.total.vcg_m == pytest.approx(5.0)
    condition = to_loading_condition(result, "departure", DEADWEIGHT, by_group=by_group)
    assert len(condition.items) == (3 if by_group else 1) + 3
    cfg = router(
        {
            "basename": "vessel_stability_screening",
            "_config_dir_path": str(tmp_path),
            "vessel_stability_screening": {
                "vessel": {"name": "synthetic box barge", "lbp_m": 100.0,
                           "downflooding_angle_deg": 40.0},
                "hydrostatics": {"table": _hydro_rows()},
                "loading_condition": loading_condition_config(condition),
                "gz": {"heel_deg": list(HEELS), "kn_m": _kn(HEELS)},
                "output_dir": str(tmp_path / "results"),
            },
        }
    )
    screen = cfg["vessel_stability_screening"]
    assert screen["displacement_t"] == pytest.approx(
        condition.displacement_t, rel=1e-12
    )
    assert screen["kg_m"] == pytest.approx(condition.kg_m, rel=1e-12)
    assert screen["fsc_m"] == pytest.approx(condition.fsc_m, rel=1e-12)
    # Golden box-barge values (test_vessel_stability_screening_workflow.py).
    assert screen["displacement_t"] == pytest.approx(8200.0)
    assert screen["kg_m"] == pytest.approx(4.9024390, abs=1e-6)
    assert screen["gm_fluid_m"] == pytest.approx(5.3808943, abs=1e-6)
    assert cfg["screening_status"] == "pass"


def test_lightship_items_drop_tcg_and_name_groups():
    items = lightship_items(rollup(_barge_register(), POLICY), by_group=True)
    assert [i.name for i in items] == [
        "lightship SWBS 100 Hull structure",
        "lightship SWBS 200 Propulsion plant",
        "lightship SWBS 600 Outfit and furnishings",
    ]
    assert items[2].weight_t == pytest.approx(880.0)
    assert items[2].vcg_m == pytest.approx(5.0)


# -- CSV / XLSX ------------------------------------------------------------------


def test_csv_round_trip(tmp_path):
    reg = _register_abc()
    path = write_register_csv(reg, tmp_path / "register.csv")
    back = read_register_csv(path, "SWBS")
    assert back == reg
    out = write_rollup_csv(rollup(back, POLICY), tmp_path / "rollup.csv")
    lines = out.read_text().splitlines()
    assert lines[0].startswith("group,name,count,mass_t")
    assert lines[-1].startswith("total,Total,4,558.0")


def test_xlsx_round_trip(tmp_path):
    pytest.importorskip("openpyxl")
    reg = _register_abc()
    path = write_register_xlsx(reg, tmp_path / "register.xlsx", rollup(reg, POLICY))
    assert read_register_xlsx(path, "SWBS") == reg
    with pytest.raises(ValueError, match="sheet 'missing'"):
        read_register_xlsx(path, "SWBS", sheet="missing")


def test_csv_import_defaults_and_errors(tmp_path):
    path = tmp_path / "in.csv"
    path.write_text(
        "item_id,group_code,mass_t,vcg_m,lcg_m,tcg_m\n"
        "a,2.11,10,1,2,0\n,,,,,\nb,6,5,3,4,0\n"
    )
    reg = read_register_csv(path, "sfi")
    assert reg.scheme == "SFI" and reg.revisions == ("A",)
    assert [i.status for i in reg.items()] == [WeightStatus.ESTIMATED] * 2
    assert [g.group for g in rollup(reg, POLICY).groups] == ["2", "6"]

    path.write_text("item_id,group_code,mass_t,vcg_m,lcg_m,tcg_m\na,2,,1,2,0\n")
    with pytest.raises(ValueError, match=r"row 2: missing \['mass_t'\]"):
        read_register_csv(path, "SFI")
    path.write_text("item_id,group_code,mass_t,vcg_m,lcg_m,tcg_m\na,2,x,1,2,0\n")
    with pytest.raises(ValueError, match="not a number"):
        read_register_csv(path, "SFI")


# -- validation ------------------------------------------------------------------


@pytest.mark.parametrize(
    ("code", "scheme", "group"),
    [
        ("164", "SWBS", "100"),
        ("700", "swbs", "700"),
        ("2.11", "SFI", "2"),
        ("811", "SFI", "8"),
    ],
)
def test_group_of(code, scheme, group):
    assert group_of(code, scheme) == group


@pytest.mark.parametrize(
    ("code", "scheme"),
    [
        ("800", "SWBS"),
        ("16", "SWBS"),
        ("9", "SFI"),
        ("A12", "SFI"),
        ("1-1", "SFI"),
        ("100", "ESWBS"),
    ],
)
def test_group_of_rejects(code, scheme):
    with pytest.raises(ValueError):
        group_of(code, scheme)


def test_input_validation():
    with pytest.raises(ValueError, match="missing statuses"):
        MarginPolicy({WeightStatus.ESTIMATED: StatusMargin(0.1)})
    with pytest.raises(ValueError, match="< 1"):
        StatusMargin(10.0)
    with pytest.raises(ValueError, match=">= 0"):
        StatusMargin(-0.1)
    with pytest.raises(ValueError, match="status"):
        RegisterItem("x", "", "100", 1, 1, 1, status="guessed")
    with pytest.raises(ValueError, match="mass_t must be > 0"):
        RegisterItem("x", "", "100", 0, 1, 1)
    with pytest.raises(ValueError, match="finite"):
        RegisterItem("x", "", "100", 1, math.nan, 1)
    with pytest.raises(ValueError, match="entered twice"):
        WeightRegister("SWBS", (RegisterItem("x", "", "100", 1, 1, 1),) * 2)
    with pytest.raises(ValueError, match="not in"):
        WeightRegister(
            "SWBS",
            (RegisterItem("x", "", "100", 1, 1, 1, revision="Z"),),
            revisions=("A",),
        )
    with pytest.raises(ValueError, match="outside groups"):
        WeightRegister("SWBS", (RegisterItem("x", "", "900", 1, 1, 1),))
    gone = WeightRegister(
        "SWBS",
        (
            RegisterItem("x", "", "100", 1, 1, 1),
            RegisterItem("x", "", "100", 0, 0, 0, revision="B", removed=True),
        ),
    )
    with pytest.raises(ValueError, match="no current items"):
        rollup(gone, POLICY)
    assert [r.revision for r in growth_history(gone, POLICY)] == ["A"]


def test_module_lookup():
    from digitalmodel.naval_architecture.knowledge import find_module

    assert find_module("SWBS weight roll-up") == "weight_control"
    assert find_module("weight control register") == "weight_control"


def _weight_sheet(path, *rows):
    from openpyxl import Workbook

    book = Workbook()
    book.active.title = "register"
    for row in rows:
        book.active.append(row)
    book.save(path)
    book.close()


_COLUMNS = ["item_id", "group_code", "mass_t", "vcg_m", "lcg_m", "tcg_m"]
_ITEM = ["1", "164", 100, 4, 0, 0]


def test_uncached_weight_formulas(tmp_path):
    path = tmp_path / "register.xlsx"
    _weight_sheet(path, _COLUMNS, _ITEM, ["=2", "=164", "=50", "=10", "=0", "=0"])
    with pytest.raises(ValueError, match="formula"):
        read_register_xlsx(path, "SWBS")


@pytest.mark.parametrize("ext", ["csv", "xlsx"])
def test_duplicate_weight_headers(ext, tmp_path):
    path = tmp_path / f"register.{ext}"
    rows = [_COLUMNS + ["mass_t"], _ITEM + [10]]
    if ext == "csv":
        path.write_text("\n".join(",".join(map(str, row)) for row in rows))
        read = read_register_csv
    else:
        _weight_sheet(path, *rows)
        read = read_register_xlsx
    with pytest.raises(ValueError, match="mass_t"):
        read(path, "SWBS")


def test_removal_needs_boolean():
    with pytest.raises(ValueError, match="removed"):
        RegisterItem("2", "", "164", 50, 10, 0, removed="false")


def test_lightship_margin_flag_needs_boolean():
    r = rollup(_register_abc(), POLICY)
    with pytest.raises(ValueError, match="include_margins"):
        compare_lightship(r, ShipCondition(115, 4, 0), include_margins="false")


def test_missing_weight_ids():
    from digitalmodel.naval_architecture.weight_control import register_from_rows

    with pytest.raises(ValueError, match="item_id"):
        register_from_rows([dict(zip(_COLUMNS, [math.nan, *_ITEM[1:]]))], "SWBS")
    with pytest.raises(ValueError, match="item_id"):
        RegisterItem(None, "", "164", 100, 4, 0)


def test_weight_boolean_measurements(tmp_path):
    path = tmp_path / "register.xlsx"
    _weight_sheet(path, _COLUMNS, [*_ITEM[:3], False, 0, 0])
    with pytest.raises(ValueError, match="vcg_m"):
        read_register_xlsx(path, "SWBS")
    with pytest.raises(ValueError, match="mass_t"):
        RegisterItem("1", "", "164", True, 4, 0)


def test_duplicate_margin_status():
    raw = {s.value: dict(weight_fraction=.15, vcg_allowance_m=0) for s in WeightStatus}
    raw["Estimated"] = dict(weight_fraction=0, vcg_allowance_m=0)
    with pytest.raises(ValueError, match="estimated"):
        MarginPolicy.from_mapping(raw)
    with pytest.raises(ValueError, match="estimated"):
        MarginPolicy({**POLICY.margins, "Estimated": StatusMargin()})


def test_growth_from_empty_revision():
    reg = WeightRegister("SWBS", (
        RegisterItem("1", "", "164", 100, 4, 0),
        RegisterItem("1", "", "164", 0, 0, 0, revision="B", removed=True),
        RegisterItem("2", "", "164", 60, 4, 0, revision="C"),
    ))
    last = growth_history(reg, POLICY)[-1]
    assert last.delta_mass_t == 60
    assert last.delta_margined_t == pytest.approx(66)
