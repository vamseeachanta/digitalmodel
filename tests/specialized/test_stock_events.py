"""Synthetic unadjusted market data. No database, provider or network access."""
import json
import sys
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.specialized.finance.stock_analysis import finance_components_get_SEC_data as sec
from digitalmodel.specialized.finance.stock_analysis.finance_components import FinanceComponents
from digitalmodel.specialized.finance.stock_analysis.finance_components_analysis import FinanceAnalysis
from digitalmodel.specialized.finance.stock_analysis.finance_components_get_data import FinanceGetData


def returns(prices, dates, *, split=1, dividend=0, **options):
    stock = {"initial_investment": 1000, "yearly_payment": 0, **options}
    analysis = FinanceAnalysis(SimpleNamespace(stocks=[stock]))
    analysis.stock_data_array = [pd.DataFrame(dict(
        date=pd.to_datetime(dates, utc=True), open=prices, close=prices,
        divCash=[0, 0, dividend], splitFactor=[1, 1, split]))]
    analysis.get_return_on_investment()
    return analysis.df_returns_arrays[0].iloc[-1]


DATES = ["2023-12-29", "2024-01-02", "2024-01-03"]


def test_purchase_date():
    last = returns([10, 10, 20], DATES, purchase_date=pd.Timestamp(DATES[-1], tz="UTC"))
    assert last.no_of_shares == 50 and last.value == 1000


def test_split():
    # SEC Investor.gov Stock Split example, two new shares per old share.
    last = returns([100, 100, 50], DATES, split=2)
    assert last.no_of_shares == 20 and last.value == 1000


def test_dividend_once():
    # 100 shares earn 50 in cash, buying five more shares at 10.
    last = returns([10] * 3, DATES, dividend=0.5)
    assert last.no_of_shares == 105 and last.value == 1050


def test_annual_payment():
    last = returns([10] * 3, [*DATES[:2], "2025-12-31"], yearly_payment=500)
    assert last.no_of_shares == 150 and last.value == 1500


@pytest.mark.parametrize("days,trend", [(201, False), (240, True)])
def test_moving_average_history(days, trend):
    dates = pd.bdate_range("2024-01-01", periods=days)
    rolling = pd.Series([100 + i / 10 for i in range(days)]).rolling(200).mean()
    frame = pd.DataFrame({"Date": dates, "200_day_rolling": rolling})
    result = FinanceAnalysis(None).check_if_200_moving_up_for_1mo(frame)
    assert result[1].startswith(str(trend))


def filing(ending, code="S", direction="D"):
    coding = f"<transactionCoding><transactionCode>{code}</transactionCode></transactionCoding>" if code else ""
    return f"""<ownershipDocument><periodOfReport>2024-01-03</periodOfReport>
    <reportingOwner><reportingOwnerId><rptOwnerName>A</rptOwnerName></reportingOwnerId>
    <reportingOwnerRelationship><isDirector>1</isDirector></reportingOwnerRelationship>
    </reportingOwner><nonDerivativeTable><nonDerivativeTransaction>
    <securityTitle><value>Stock</value></securityTitle>
    <transactionDate><value>2024-01-03</value></transactionDate>
    {coding}
    <transactionAmounts><transactionShares><value>10</value></transactionShares>
    <transactionPricePerShare><value>1</value></transactionPricePerShare>
    <transactionAcquiredDisposedCode><value>{direction}</value></transactionAcquiredDisposedCode>
    </transactionAmounts><postTransactionAmounts><sharesOwnedFollowingTransaction>
    <value>{ending}</value></sharesOwnedFollowingTransaction></postTransactionAmounts>
    </nonDerivativeTransaction></nonDerivativeTable></ownershipDocument>"""


@pytest.mark.parametrize("code,label", [("S", "Sale"), ("F", "Withholding"), (None, "Disposition")])
def test_form_four_retrieval(monkeypatch, code, label):
    def urls(*args, **kwargs):
        return [SimpleNamespace(filing_details_url="synthetic")]

    monkeypatch.setitem(sys.modules, "sec_edgar_downloader._utils",
                        SimpleNamespace(get_filing_urls_to_download=urls))
    monkeypatch.setattr(sec, "SEC_EDGAR_RATE_LIMIT_SLEEP_INTERVAL", 0)
    monkeypatch.setattr(sec.read_url, "get_response_data", lambda cfg: filing(90, code))
    result = sec.SECDataForm().get_sec_form_data("ABC", {"filing_type": "4"})
    assert len(result) == 1
    assert result.iloc[0].Date == pd.Timestamp("2024-01-03")
    assert result.iloc[0].Transaction == label and result.iloc[0].ShareRatio == 0.9
    assert result.iloc[0].TransactionCode == code
    data = FinanceGetData(None)
    monkeypatch.setattr(data, "get_insider_information_from_finviz", lambda ticker: [])
    cleaned = data.get_insider_information("ABC")
    assert cleaned.iloc[0].share_holding_ratio == 0.9
    summary = FinanceAnalysis(None).get_insider_summary(cleaned)
    assert len(summary["insider_df_sell"]) == int(code == "S")
    assert not summary["insider_df_buy"]
    trend = FinanceAnalysis(None).evaluate_insider_trend(cleaned)
    for table in ("insider_by_relation", "insider_by_timeline"):
        assert trend[table][0]["Share Holding Ratio"] == 0.9


def test_small_sale():
    row = sec.SECDataForm().parse_form_4(filing(9990))
    assert row[4] == "Sale" and row[-1] == 0.999


def test_symbol_validation(monkeypatch):
    service = FinanceComponents.__new__(FinanceComponents)
    service.fdata = FinanceGetData(None)
    assert not service.valid_ticker("")
    assert not service.valid_ticker("  ")
    monkeypatch.setattr(service.fdata, "get_EOD_data_from_yfinance",
                        lambda ticker: pd.DataFrame({"Close": [10] if ticker == "ABC" else []}))
    assert not service.valid_ticker("UNKNOWN")
    assert service.valid_ticker("ABC")


def test_tiingo_range():
    data = FinanceGetData({"source": "tiingo"})
    data.stock_data_array = [pd.DataFrame(dict(date=pd.date_range("2024-01-05", periods=2),
                                              close=[11, 19], low=[10, 18], high=[12, 20]))]
    data.get_stats()
    assert data.company_info["fiftyTwoWeekLow"] == 10
    assert data.company_info["fiftyTwoWeekHigh"] == 20


def test_fresh_ticker_forwarded(monkeypatch):
    class Config(dict):
        stocks = [{"ticker": "ABC"}]

    data = FinanceGetData(Config(database={"data_exists": False}, source="yfinance"))
    seen = []
    prices = pd.DataFrame({"Close": [10, 20]}, index=pd.date_range("2024-01-05", periods=2))
    provider = SimpleNamespace(info={"fiftyTwoWeekLow": 10, "fiftyTwoWeekHigh": 20},
                               history=lambda period: prices, options=[])
    monkeypatch.setitem(sys.modules, "yfinance", SimpleNamespace(Ticker=lambda ticker: provider))
    monkeypatch.setattr(data, "get_insider_information_from_finviz",
                        lambda ticker: seen.append(ticker) or [])
    monkeypatch.setattr(data, "get_sec_data", lambda ticker: seen.append(ticker) or {"sec_form4": []})
    data.get_data()
    assert seen == ["ABC", "ABC"]


def test_tiingo_index_with_date_column(monkeypatch):
    stock = dict(ticker="ABC", initial_investment=1000, yearly_payment=0, purchase_date="2024-01-02")
    cfg = SimpleNamespace(stocks=[stock])
    dates = pd.to_datetime(["2024-01-03", "2024-01-02"], utc=True)
    index = pd.MultiIndex.from_product([["ABC"], dates], names=["symbol", "date"])
    frame = pd.DataFrame(dict(open=[20, 10], close=[20, 10], divCash=0), index=index)
    monkeypatch.setitem(sys.modules, "pandas_datareader",
                        SimpleNamespace(get_data_tiingo=lambda ticker, api_key: frame))
    monkeypatch.setenv("TIINGO_API_KEY", "offline")
    provider = FinanceGetData(cfg)
    provider.get_data_from_tiingo()
    analysis = FinanceAnalysis(cfg)
    analysis.stock_data_array = provider.stock_data_array
    analysis.get_return_on_investment()
    assert analysis.df_returns_arrays[0].value.tolist() == [1000, 2000]
    assert frame.index.equals(index)


def test_first_observation_payment():
    stock = dict(initial_investment=np.int32(1000), yearly_payment=np.int32(500),
                 purchase_price=np.int32(10), purchase_date="2023-01-03")
    analysis = FinanceAnalysis(SimpleNamespace(stocks=[stock]))
    analysis.stock_data_array = [pd.DataFrame(dict(
        date=pd.date_range("2024-01-03", periods=2), open=10, close=10, divCash=0))]
    analysis.get_return_on_investment()
    result = analysis.df_returns_arrays[0]
    assert result.no_of_shares.tolist() == [150, 150]
    assert result.value.tolist() == [1500, 1500]


BAD_VALUES = (True, np.bool_(False), np.ma.masked, np.nan, None, np.inf,
              np.timedelta64(1, "D"), np.datetime64("2024"), 1j, "bad")


def test_invalid_investment_inputs():
    for field in ("initial_investment", "yearly_payment", "purchase_price"):
        for bad in BAD_VALUES:
            with pytest.raises((TypeError, ValueError)):
                returns([10] * 3, DATES, **{field: bad})
    for field in ("open", "close", "divCash", "splitFactor"):
        for bad in BAD_VALUES:
            frame = pd.DataFrame(dict(date=pd.to_datetime(DATES), open=10, close=10, divCash=0, splitFactor=1))
            frame[field] = pd.Series([bad] * len(frame), dtype=object)
            analysis = FinanceAnalysis(SimpleNamespace(stocks=[{}]))
            analysis.stock_data_array = [frame]
            with pytest.raises((TypeError, ValueError)):
                analysis.get_return_on_investment()


def test_action_only_ticker(monkeypatch):
    data = FinanceGetData(None)
    frame = pd.DataFrame(dict(Open=[np.nan], High=[np.nan], Low=[np.nan], Dividends=[0.5]))
    monkeypatch.setattr(data, "get_EOD_data_from_yfinance", lambda ticker: frame)
    assert not data.valid_ticker("ABC")
    for close in (*BAD_VALUES, 0, -1):
        frame["Close"] = pd.Series([close], dtype=object)
        assert not data.valid_ticker("ABC")
    frame.loc[1, "Close"] = np.int32(10)
    assert data.valid_ticker("ABC")


def test_form_four_acquisitions_and_invalid_numbers():
    parser = sec.SECDataForm()
    assert parser.parse_form_4(filing(110, "P", "A"))[4] == "Buy"
    assert parser.parse_form_4(filing(110, "A", "A"))[4] == "Acquisition"
    for bad in ("NaN", "inf", "True", "-1", "bad"):
        with pytest.raises(ValueError):
            parser.parse_form_4(filing(bad))


def test_insider_rollups_refuse_invalid_amounts():
    parser = sec.SECDataForm()
    row = parser.parse_form_4(filing(90, "F"))
    frame = pd.DataFrame([row], columns=parser.get_columns_by_filing_type("4"))
    analysis = FinanceAnalysis(None)
    for field in ("#Shares", "#Shares Total", "ShareChange", "Cost"):
        for bad in BAD_VALUES:
            invalid = frame.copy()
            invalid[field] = pd.Series([bad], dtype=object)
            for analyze in (analysis.get_insider_analysis_by_relation, analysis.get_insider_analysis_by_timeline):
                with pytest.raises((TypeError, ValueError)):
                    analyze(invalid)


@pytest.mark.parametrize("price,split,cash,shares,value", [
    (5, 2, 0, 300, 1500), (10, 1, 0.5, 155, 1550),
])
def test_first_observation_actions(price, split, cash, shares, value):
    stock = dict(initial_investment=1000, yearly_payment=500,
                 purchase_price=10, purchase_date="2023-01-03")
    analysis = FinanceAnalysis(SimpleNamespace(stocks=[stock]))
    analysis.stock_data_array = [pd.DataFrame(dict(
        date=pd.date_range("2024-01-03", periods=1), open=price, close=price,
        splitFactor=split, divCash=cash))]
    analysis.get_return_on_investment()
    row = analysis.df_returns_arrays[0].iloc[0]
    # Only the original 100 shares split or earn the dividend.
    assert (row.no_of_shares, row.value) == (shares, value)
    stock["purchase_date"] = "2024-01-03"
    stock["purchase_price"] = price
    analysis.get_return_on_investment()
    assert analysis.df_returns_arrays[0].iloc[0].value == 1000


def retrieved_trades(monkeypatch, *documents):
    tag = "nonDerivativeTransaction"
    rows = [doc.split(f"<{tag}>")[1].split(f"</{tag}>")[0] for doc in documents]
    xml = documents[0].replace(rows[0], f"</{tag}><{tag}>".join(rows))
    monkeypatch.setitem(sys.modules, "sec_edgar_downloader._utils", SimpleNamespace(
        get_filing_urls_to_download=lambda *a, **kw: [SimpleNamespace(filing_details_url="offline")]))
    monkeypatch.setattr(sec, "SEC_EDGAR_RATE_LIMIT_SLEEP_INTERVAL", 0)
    monkeypatch.setattr(sec.read_url, "get_response_data", lambda cfg: xml)
    data = FinanceGetData(None)
    monkeypatch.setattr(data, "get_insider_information_from_finviz", lambda ticker: [])
    return data.get_insider_information("ABC")


def test_separate_form_four_transactions(monkeypatch):
    withholding = filing(80, "F").replace("2024-01-03", "2024-01-04")
    rows = retrieved_trades(monkeypatch, filing(90), withholding)
    assert rows.Date.dt.day.tolist() == [3, 4]
    assert rows.TransactionCode.tolist() == ["S", "F"]
    assert rows.ShareChange.tolist() == [-10, -10]
    trend = FinanceAnalysis(None).evaluate_insider_trend(rows)
    sale, = trend["insider_summary"]["insider_df_sell"]
    assert sale["#Shares"] == 10
    assert trend["insider_by_relation"][0]["Share Holding Ratio"] == 0.8


def test_form_four_share_weights(monkeypatch):
    first = filing(190).replace("Share><value>1<", "Share><value>10<")
    last = filing(100).replace("Share><value>1<", "Share><value>20<").replace(
        "Shares><value>10<", "Shares><value>90<")
    rows = retrieved_trades(monkeypatch, first, last)
    trend = FinanceAnalysis(None).evaluate_insider_trend(rows)
    for table in ("insider_by_relation", "insider_by_timeline"):
        row, = trend[table]
        # (10 * 10 + 90 * 20) / 100. One owner ends with 100 of 200.
        assert row["Average Cost"] == 19
        assert row["Share Holding Ratio"] == 0.5
    assert rows.Cost.tolist() == [10, 20]


def test_unpriced_gift(monkeypatch):
    price = "<transactionPricePerShare><value>1</value></transactionPricePerShare>"
    rows = retrieved_trades(monkeypatch, filing(90, "G").replace(price, ""))
    assert rows.Cost.isna().all() and rows.ShareChange.tolist() == [-10]
    trend = FinanceAnalysis(None).evaluate_insider_trend(rows)
    for table in ("insider_by_relation", "insider_by_timeline"):
        row, = trend[table]
        assert row["Average Cost"] is None
        assert row["Share Holding Ratio"] == 0.9


def test_fresh_yfinance_trend(monkeypatch):
    class Config(dict):
        stocks = [{"ticker": "ABC"}]

    dates = pd.bdate_range("2024-01-01", periods=240, name="Date", tz="America/New_York")
    prices = pd.DataFrame({"Close": np.arange(1, 241, dtype=np.int32)}, index=dates)
    provider = SimpleNamespace(info={}, history=lambda period: prices)
    monkeypatch.setitem(sys.modules, "yfinance", SimpleNamespace(Ticker=lambda ticker: provider))
    data = FinanceGetData(Config())
    data.get_data_from_yfinance()
    analysis = FinanceAnalysis(None)
    frame, = data.stock_data_array
    assert analysis.check_if_200_moving_up_for_1mo(frame)[1] == "True [1.5 mo.]"
    assert frame.index.equals(dates) and "Date" not in frame
    for bad in BAD_VALUES:
        frame["200_day_rolling"] = pd.Series([bad] * len(frame), index=dates, dtype=object)
        with pytest.raises((ValueError, TypeError)):
            analysis.get_200_moving_up_for_n_mo(frame)


def test_trading_date_with_offset():
    purchase = "2024-01-02T00:00:00-05:00"
    last = returns([10, 10, 20], DATES, purchase_date=purchase)
    assert (last.no_of_shares, last.value) == (100, 2000)
    dates = ["2024-01-02", "2025-01-02", "2025-01-03"]
    last = returns([10, 10, 20], dates, purchase_date=purchase, yearly_payment=500)
    assert (last.no_of_shares, last.value) == (150, 3000)


def test_breakout_during_warmup():
    frame = pd.DataFrame({"Date": pd.bdate_range("2024-01-01", periods=199),
                          "Close": np.arange(1, 200, dtype=np.int32)})
    data = FinanceGetData(None)
    data.get_EOD_with_rolling_averages(frame)
    analysis = FinanceAnalysis(None)
    assert analysis.get_breakout_trend(frame).Value.iloc[2] == "False [0.0 mo.]"
    for bad in BAD_VALUES:
        frame["Close"] = pd.Series([bad] * len(frame), dtype=object)
        with pytest.raises((ValueError, TypeError)):
            analysis.get_200_moving_up_for_n_mo(frame)
    long = pd.DataFrame({"Date": pd.bdate_range("2024-01-01", periods=200),
                         "Close": 10, "200_day_rolling": np.nan})
    with pytest.raises(ValueError):
        analysis.get_200_moving_up_for_n_mo(long)


def test_fresh_rejects_multiple_tickers(monkeypatch):
    class Config(dict):
        stocks = [{"ticker": "AAA"}, {"ticker": "BBB"}]

    data = FinanceGetData(Config(database={"data_exists": False}, source="yfinance"))
    monkeypatch.setattr(data, "get_stock_price_data", lambda: pytest.fail("provider called"))
    with pytest.raises(ValueError, match="one"):
        data.get_data()
    for bad in (*BAD_VALUES[:-1], "  ", "A B"):
        data.cfg.stocks = [{"ticker": bad}]
        with pytest.raises(ValueError):
            data.get_data()


def derivative_document(code):
    trade = filing(40, code).split("<nonDerivativeTable>")[1].split("</nonDerivativeTable>")[0]
    trade = trade.replace("nonDerivativeTransaction", "derivativeTransaction").replace("Stock", "Option")
    trade = trade.replace("<transactionPricePerShare><value>1</value></transactionPricePerShare>", "")
    trade = trade.replace("<transactionDate>", "<conversionOrExercisePrice><value>25</value>"
                          "</conversionOrExercisePrice><transactionDate>")
    return filing(110, "M", "A").replace(
        "</ownershipDocument>", f"<derivativeTable>{trade}</derivativeTable></ownershipDocument>")


def test_exercise_separate_balances(monkeypatch):
    rows = retrieved_trades(monkeypatch, derivative_document("M"))
    trend = FinanceAnalysis(None).evaluate_insider_trend(rows)
    for table in ("insider_by_relation", "insider_by_timeline"):
        assert len(trend[table]) == 2
        assert {row["SecurityTitle"]: (row["#Shares Total"], row["Share Holding Ratio"])
                for row in trend[table]} == {"Stock": (110, 1.1), "Option": (40, 0.8)}
    other = filing(40, "M").replace("Stock", "Preferred")
    rows = retrieved_trades(monkeypatch, filing(110, "M", "A"), other)
    assert len(FinanceAnalysis(None).get_insider_analysis_by_relation(rows)) == 2


def test_unpriced_derivative(monkeypatch):
    doc = derivative_document("G")
    rows = retrieved_trades(monkeypatch, doc)
    option = rows.iloc[[1]]
    assert option.Cost.isna().all() and option.average_cost.isna().all()
    assert option.ExercisePrice.iloc[0] == 25
    trend = FinanceAnalysis(None).evaluate_insider_trend(option)
    for table in ("insider_by_relation", "insider_by_timeline"):
        row, = trend[table]
        assert row["Average Cost"] is None and row["Share Holding Ratio"] == 0.8
    for bad in ("NaN", "inf", "True", "-1", "bad"):
        with pytest.raises(ValueError):
            sec.SECDataForm().parse_form_4(doc.replace(">25<", f">{bad}<"))


@pytest.mark.parametrize("reverse", [False, True])
def test_form_four_ownership_balances(monkeypatch, reverse):
    def sale(ending, form, nature=""):
        indirect = f"<natureOfOwnership><value>{nature}</value></natureOfOwnership>" if nature else ""
        ownership = (f"<ownershipNature><directOrIndirectOwnership><value>{form}</value>"
                     f"</directOrIndirectOwnership>{indirect}</ownershipNature>")
        return filing(ending).replace("</nonDerivativeTransaction>", ownership + "</nonDerivativeTransaction>")

    docs = [sale(90, "D"), sale(990, "I", "By Spouse")]
    for extra, ending, starting in (([], 1080, 1100), ([sale(190, "I", "By Trust")], 1270, 1300)):
        trades = docs + extra
        rows = retrieved_trades(monkeypatch, *(trades[::-1] if reverse else trades))
        trend = FinanceAnalysis(None).evaluate_insider_trend(rows)
        for table in ("insider_by_relation", "insider_by_timeline"):
            row, = trend[table]
            # SEC Form 4 p. 8. Each balance starts ten shares above its last sale.
            assert row["#Shares Total"] == ending
            assert row["Share Holding Ratio"] == pytest.approx(ending / starting)
        assert set(rows.OwnershipForm) == {"D", "I"}
        assert "By Spouse" in rows.NatureOfOwnership.values
    for doc in (sale(90, "X"), sale(90, "I")):
        with pytest.raises(ValueError, match="ownership"):
            sec.SECDataForm().parse_form_4(doc)


def test_purchase_date_requires_calendar_day():
    dates = pd.bdate_range(end=pd.Timestamp.today().normalize(), periods=3)
    for bad in ("12:30", "09:30:00", "today", "now", "2024-01", "2024-02-30", *BAD_VALUES):
        with pytest.raises(ValueError, match="purchase date"):
            returns([10, 10, 20], dates, purchase_date=bad)


@pytest.mark.parametrize("indexed", [False, True])
def test_breakout_with_dividend_gap(indexed):
    dates = pd.bdate_range(end=pd.Timestamp.now(tz="America/New_York"), periods=260)
    frame = pd.DataFrame({"Date": dates, "Close": np.arange(1., 261.), "Dividends": 0.})
    frame.loc[230, ["Close", "Dividends"]] = [np.nan, 0.5]
    if indexed:
        frame = frame.set_index("Date")
    FinanceGetData(None).get_EOD_with_rolling_averages(frame)
    analysis = FinanceAnalysis(None)
    result = analysis.get_breakout_trend(frame)
    assert len(result) == 7 and result.Value.iloc[2] == "False [0.0 mo.]"
    assert result.Value.iloc[-1] == "True [0.0 %]"
    assert frame.Close.isna().sum() == 1 and ("Date" not in frame) is indexed
    for bad in BAD_VALUES:
        frame["Close"] = pd.Series([bad] * len(frame), index=frame.index, dtype=object)
        with pytest.raises((TypeError, ValueError)):
            analysis.get_breakout_trend(frame)
    frame["Close"] = np.nan
    with pytest.raises(ValueError, match="Close"):
        analysis.get_breakout_trend(frame)


def test_breakout_requires_quotes_and_restarts_after_gap():
    dates = pd.bdate_range("2024-01-01", periods=260)
    frame = pd.DataFrame({"Close": np.arange(1., 261.)}, index=dates)
    frame.iloc[19, 0] = np.nan
    FinanceGetData(None).get_EOD_with_rolling_averages(frame)
    analysis = FinanceAnalysis(None)
    # The final 240 closes leave 41 mature means spanning 56 calendar days.
    assert analysis.get_200_moving_up_for_n_mo(frame) == 1.5
    with pytest.raises(ValueError, match="Close"):
        analysis.get_breakout_trend(frame.drop(columns="Close"))
    frame.iloc[230, 0] = np.nan
    # An older cached average cannot make 29 observations a full window.
    assert analysis.get_200_moving_up_for_n_mo(frame) == 0.0


def test_form_four_ownership_input_domain():
    parser = sec.SECDataForm()
    assert parser.get_columns_by_filing_type(np.int32(4)) == parser.get_columns_by_filing_type("4")
    for bad in BAD_VALUES:
        with pytest.raises((ValueError, TypeError)):
            parser.get_columns_by_filing_type(bad)
    for bad in ("D", "<directOrIndirectOwnership>D</directOrIndirectOwnership>"):
        with pytest.raises(ValueError, match="ownership"):
            parser.parse_form_4(filing(90).replace(
                "</nonDerivativeTransaction>", f"<ownershipNature>{bad}</ownershipNature></nonDerivativeTransaction>"))


def trust_holding(document, shares="1000"):
    holding = ("<nonDerivativeHolding><securityTitle><value>Stock</value></securityTitle>"
               f"<postTransactionAmounts><sharesOwnedFollowingTransaction><value>{shares}</value>"
               "</sharesOwnedFollowingTransaction></postTransactionAmounts><ownershipNature>"
               "<directOrIndirectOwnership><value>I</value></directOrIndirectOwnership>"
               "<natureOfOwnership><value>By Trust</value></natureOfOwnership></ownershipNature>"
               "</nonDerivativeHolding>")
    return document.replace("</nonDerivativeTable>", holding + "</nonDerivativeTable>")


def test_form_four_untraded_holding(monkeypatch):
    rows = retrieved_trades(monkeypatch, trust_holding(filing(90)))
    assert rows.Transaction.tolist() == ["Sale", "Holding"]
    trend = FinanceAnalysis(None).evaluate_insider_trend(rows)
    sale, = trend["insider_summary"]["insider_df_sell"]
    assert sale["#Shares"] == 10 and not trend["insider_summary"]["insider_df_buy"]
    for table in ("insider_by_relation", "insider_by_timeline"):
        row, = trend[table]
        # SEC Form 4 pp. 7-8: 90 direct + 1,000 by trust, from 100 + 1,000.
        assert row["#Shares Total"] == 1090 and row["Actions"] == "Sale"
        assert row["Share Holding Ratio"] == pytest.approx(1090 / 1100)
        assert row["Average Cost"] == 1
    for bad in ("NaN", "-1", "True", "bad"):
        with pytest.raises(ValueError):
            sec.SECDataForm().parse_form_4(trust_holding(filing(90), bad))
    invalid = rows.copy()
    invalid.loc[1, "ShareChange"] = 5.0
    with pytest.raises(ValueError, match="holding"):
        FinanceAnalysis(None).get_insider_analysis_by_relation(invalid)


def test_finviz_mixed_directions(monkeypatch):
    data = FinanceGetData(None)
    monkeypatch.setattr(data, "get_sec_data", lambda ticker: {"sec_form4": pd.DataFrame()})
    newest_first = pd.DataFrame({
        "Insider Trading": ["A B", "A B"], "Relationship": ["Director"] * 2,
        "Date": pd.to_datetime(["2024-01-05", "2024-01-03"]), "Transaction": ["Sale", "Buy"],
        "Cost": [10.0, 10.0], "#Shares": np.array([50, 100], dtype=np.int32),
        "#Shares Total": np.array([150, 200], dtype=np.int32)})
    monkeypatch.setattr(data, "get_insider_information_from_finviz", lambda ticker: newest_first.copy())
    trend = FinanceAnalysis(None).evaluate_insider_trend(data.get_insider_information("ABC"))
    row, = trend["insider_by_relation"]
    # Bought 100 to reach 200, then sold 50 to 150: 150 / (200 - 100) = 1.5.
    assert row["Share Holding Ratio"] == 1.5


def test_timeline_saves_to_database(monkeypatch):
    rows = retrieved_trades(monkeypatch, trust_holding(derivative_document("M")))
    trend = FinanceAnalysis(None).evaluate_insider_trend(rows)
    assert {row["tradeDate"] for row in trend["insider_by_timeline"]} == {"2024-01-03"}
    stub = SimpleNamespace(cfg={"stocks": [{"ticker": "ABC"}]}, status={},
                           fdata=SimpleNamespace(company_info={"info": {}, "insider_info": trend}),
                           get_daily_data_for_save_to_db=lambda: None)
    saved = FinanceComponents.get_result_df_for_db(stub)
    timeline = json.loads(saved.insider_info.iloc[0])["insider_by_timeline"]
    assert {(row["SecurityTitle"], row["#Shares Total"]) for row in timeline} == {
        ("Stock", 1110), ("Option", 40)}
