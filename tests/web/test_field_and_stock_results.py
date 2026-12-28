"""Exercise the feed blueprints with synthetic data and the repository renderer."""
import importlib.util
import json
import secrets
import sqlite3
import sys
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import Mock

import pandas as pd
import pytest
from flask import Flask

from digitalmodel.infrastructure.utils.ong_fd_components import ONGFDComponents
from digitalmodel.infrastructure.utils.visualization import visualization_plotly
from digitalmodel.web.digitaltwinfeed.StockAnalysis.StockCharts import StockCharts

ROOT = Path(__file__).resolve().parents[2] / "src/digitalmodel"
FEED = ROOT / "web/digitaltwinfeed"


def load(name, monkeypatch):
    spec = importlib.util.spec_from_file_location(name, FEED / name / (name + ".py"))
    module = importlib.util.module_from_spec(spec)
    monkeypatch.setitem(sys.modules, name, module)
    spec.loader.exec_module(module)
    return module


def app_for(module):
    app = Flask(__name__)
    app.config.update(TESTING=True, SECRET_KEY=secrets.token_bytes(32), WTF_CSRF_ENABLED=False)
    app.register_blueprint(module.AppBlueprint)
    return app


@pytest.fixture
def charts(monkeypatch):
    monkeypatch.setitem(sys.modules, "common.visualization", visualization_plotly)
    from digitalmodel.web.digitaltwinfeed.GoMFields import GoMFieldsCharts
    return GoMFieldsCharts.GoMFieldsCharts()


@pytest.fixture
def lookup(monkeypatch, charts):
    # Stand-ins for the deployment's database services.
    fields = Mock()
    fields.get_gom_field_list_from_db.return_value = ["Alpha", "Beta"]
    fields.get_data_for_UI.side_effect = lambda gom_block: (
        {"Alpha": 1200, "Beta": 750}[gom_block], {"field_summary": [{"name": gom_block}]}
    )
    stocks = Mock()
    stocks.get_stock_ticker_list_from_db.return_value = ["AAA"]
    stocks.get_data_for_UI.return_value = {"close": 100}
    stocks.get_stock_analysis_UI_cfg.return_value = {"ticker": "AAA"}
    for name, attrs in {
        "services.GoMFields.gom_fields_components": dict(GoMFieldsComponents=lambda **kw: fields),
        "services.GoMFields.GoMFieldsCharts": dict(GoMFieldsCharts=lambda: charts),
        "common.data": dict(AttributeDict=dict),
        "common.finance_components": dict(FinanceComponents=lambda **kw: stocks),
        "services.StockAnalysis.StockCharts": dict(StockCharts=StockCharts),
    }.items():
        monkeypatch.setitem(sys.modules, name, SimpleNamespace(**attrs))
    return fields, stocks


def test_field_request_isolation(lookup, monkeypatch):
    module = load("GoMFields", monkeypatch)
    app = app_for(module)
    monkeypatch.setattr(module.gom_charts, "get_plot_data", lambda value: value)

    def render(path, form, context):
        if context["title"] == "Alpha":
            assert app.test_client().get("/Beta/summary").text == "750"
        return str(context["plot_data"])

    monkeypatch.setattr(module, "render_template", render)
    assert app.test_client().get("/Alpha/summary").text == "1200"


@pytest.mark.parametrize("name,valid,invalid", [("GoMFields", "Alpha", "Alph"),
                                               ("StockAnalysis", "AAA", "ZZZZ"),
                                               ("StockAnalysis", "AAA", "%20")])
def test_unknown_lookup_after_success(lookup, name, valid, invalid, monkeypatch):
    module = load(name, monkeypatch)
    if name == "StockAnalysis":
        monkeypatch.setattr(module.stock_charts, "get_plot_data", lambda cfg: 100)
    else:
        monkeypatch.setattr(module.gom_charts, "get_plot_data", lambda cfg: 1200)
    monkeypatch.setattr(module, "render_template", lambda path, form, context: str(context["plot_data"]))
    client = app_for(module).test_client()
    assert client.get(f"/{valid}/summary").text == ("100" if valid == "AAA" else "1200")
    assert client.get(f"/{invalid}/summary").status_code in (400, 404)


@pytest.mark.parametrize("path", ["/", "/Alpha/summary"])
@pytest.mark.parametrize("form", [{}, {"textboxInput": " "}])
def test_block_required(lookup, monkeypatch, path, form):
    client = app_for(load("GoMFields", monkeypatch)).test_client()
    assert client.post(path, data=form).status_code == 400
    lookup[0].get_data_for_UI.assert_not_called()


def test_empty_summary_is_not_rendered_as_a_result(lookup, monkeypatch):
    fields, _ = lookup
    fields.get_data_for_UI.side_effect = None
    fields.get_data_for_UI.return_value = ({}, {"field_summary": []})
    module = load("GoMFields", monkeypatch)
    monkeypatch.setattr(module.gom_charts, "get_plot_data", lambda cfg: {})
    assert module.assign_data_and_update_menu_items("Alpha", test_flag=True)["error"]


def test_field_summary_by_nickname():
    sql = ROOT / "data_systems/data/legacy/sql/bsee.field_summary.sql"
    with sqlite3.connect(":memory:") as db:
        db.execute("attach database ':memory:' as bsee")
        db.execute('create table bsee.output_field_summary ("Field NickName", BOEM_FIELDS, '
                   'drilling_completion_summary, wellhead_distances, production)')
        db.execute("insert into bsee.output_field_summary values ('Alpha','MC001',0,0,1200)")
        assert db.execute(sql.read_text().format("Alpha")).fetchall() == [(0, 0, 1200)]


def test_missing_summary(charts):
    empty = {"field_summary": pd.DataFrame(columns=["production"])}
    assert not charts.create_block_production_rate_by_month_chart(empty)
    assert not charts.create_block_cummulative_production_by_month_chart(empty)


@pytest.mark.parametrize("method", ["create_well_path_ES_chart", "create_well_path_chart"])
@pytest.mark.parametrize("east,inc", [(0, 30), (304.8, 0)])
def test_survey_axes_and_units(charts, method, east, inc):
    component = ONGFDComponents.__new__(ONGFDComponents)
    component.output_data_api12_df = pd.DataFrame(dict(API12=[1], SURF_x_rel=[east], SURF_y_rel=[0]))
    survey = component.process_survey_xyz(pd.DataFrame(dict(md=[0, 1000], inc=[inc, inc], az=[0, 0])))
    points = component.add_relative_WH_positions(1, survey)
    xyz = points.rename(columns={"x_coor": "x", "y_coor": "y", "z_coor": "z"})
    paths = pd.DataFrame([{"Well Name": "A", "xyz": {"data": xyz.to_dict("records")}}])
    trace = getattr(charts, method)({"well_paths": paths})["data"][0]
    assert trace["x"] == pytest.approx([east/.3048]*2)
    assert trace["y"] == pytest.approx([0, 500 if inc else 0])


def test_depth_increases_downward(charts):
    import plotly.graph_objects as go
    paths = pd.DataFrame([{"Well Name": "A", "xyz": {"data": {"x": [0, 0], "y": [0, 0], "z": [0, 1000]}}}])
    chart = charts.create_well_path_chart({"well_paths": paths})
    scene = go.Figure(chart, skip_invalid=True).layout.scene
    assert scene.zaxis.autorange == "reversed"
    assert scene.zaxis.title.text == "TVD (ft)"


def test_sale_starts_with_full_holding(charts):
    sales = pd.DataFrame([{"Date": "2025-06-02", "Cost": 100, "Tooltip": "sale",
                           "start_shares": 1000, "#Shares Total": 600, "#Shares": 400}])
    cfg = dict(ticker="AAA", df_insider_sell=sales, df_insider_buy=sales, df_daily_data=sales.assign(Close=100))
    chart = StockCharts().create_insider_relative_sale_chart(cfg)
    assert chart["data"][0]["marker"]["size"] == [1000]


@pytest.mark.parametrize("method", ["create_volatility_chart", "create_volatility_width_chart"])
def test_channel_widths(charts, method):
    # 100*(110-90)/100 = 20 percent, versus a mid-band position of 0.5.
    values = {"volatility_"+key: 0 for key in ("bbhi", "bbli", "kchi", "kcli", "ui")}
    for key in ("bb", "kc", "dc"):
        values["volatility_"+key+"w"] = 20
        values["volatility_"+key+"p"] = .5
    chart = json.loads(getattr(StockCharts(), method)(dict(ticker="AAA", ta=pd.DataFrame([values]))))
    assert [r["y"] for r in chart["data"] if "Width" in r["name"]] == [[20]]*3


def test_keltner_low_band(charts):
    data = {"volatility_"+key: int(key == "kcli") for key in
            ("bbw", "bbp", "bbhi", "bbli", "kcw", "kcp", "kchi", "kcli", "dcw", "dcp", "ui")}
    chart = json.loads(StockCharts().create_volatility_chart(dict(ticker="AAA", ta=pd.DataFrame([data]))))
    assert chart["data"][5]["y"] == [1]  # close 92 below 94 but above 90


def test_aware_sale_without_buys(charts):
    sales = pd.DataFrame({"Date": [pd.Timestamp("2025-06-02", tz="UTC")]})
    cfg = dict(ticker="AAA", df_insider_buy=pd.DataFrame(), df_insider_sell=sales,
               df_daily_data=sales.assign(Close=100))
    assert json.loads(StockCharts().create_insider_share_price_chart(cfg))["data"][0]["y"] == [100]


@pytest.fixture
def bsee(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    directory = tmp_path / "services/bseedata/static/bseedata/data"
    directory.mkdir(parents=True)
    for name, distance in [("Alpha", 1000), ("Beta", 2000)]:
        (directory / (name + ".json")).write_text(json.dumps({"distance": distance}))
    module = load("bseedata", monkeypatch)
    monkeypatch.setattr(module, "render_template", lambda path, form, context: str(context["data"]["distance"]))
    return app_for(module)


def test_bsee_before_selection(bsee):
    assert bsee.test_client().get("/fieldData").status_code == 400


def test_bsee_selection_per_client(bsee):
    a, b = bsee.test_client(), bsee.test_client()
    assert a.post("/", data={"dropDownSelection": "Alpha"}).text == "1000"
    assert b.post("/", data={"dropDownSelection": "Beta"}).text == "2000"
    assert a.get("/fieldData").text == "1000"
