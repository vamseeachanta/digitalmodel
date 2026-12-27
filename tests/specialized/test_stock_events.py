"""Synthetic unadjusted market data. No database, provider or network access."""
import sys
from types import SimpleNamespace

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


def filing(ending):
    return f"""<ownershipDocument><periodOfReport>2024-01-03</periodOfReport>
    <reportingOwner><reportingOwnerId><rptOwnerName>A</rptOwnerName></reportingOwnerId>
    <reportingOwnerRelationship><isDirector>1</isDirector></reportingOwnerRelationship>
    </reportingOwner><nonDerivativeTable><nonDerivativeTransaction>
    <securityTitle><value>Stock</value></securityTitle>
    <transactionDate><value>2024-01-03</value></transactionDate>
    <transactionAmounts><transactionShares><value>10</value></transactionShares>
    <transactionPricePerShare><value>1</value></transactionPricePerShare>
    <transactionAcquiredDisposedCode><value>D</value></transactionAcquiredDisposedCode>
    </transactionAmounts><postTransactionAmounts><sharesOwnedFollowingTransaction>
    <value>{ending}</value></sharesOwnedFollowingTransaction></postTransactionAmounts>
    </nonDerivativeTransaction></nonDerivativeTable></ownershipDocument>"""


def test_form_four_retrieval(monkeypatch):
    def urls(*args, **kwargs):
        return [SimpleNamespace(filing_details_url="synthetic")]

    monkeypatch.setitem(sys.modules, "sec_edgar_downloader._utils",
                        SimpleNamespace(get_filing_urls_to_download=urls))
    monkeypatch.setattr(sec, "SEC_EDGAR_RATE_LIMIT_SLEEP_INTERVAL", 0)
    monkeypatch.setattr(sec.read_url, "get_response_data", lambda cfg: filing(90))
    result = sec.SECDataForm().get_sec_form_data("ABC", {"filing_type": "4"})
    assert result.shape == (1, 12)
    assert result.iloc[0].Date == pd.Timestamp("2024-01-03")
    assert result.iloc[0].Transaction == "Sale" and result.iloc[0].ShareRatio == 0.9
    data = FinanceGetData(None)
    monkeypatch.setattr(data, "get_insider_information_from_finviz", lambda ticker: [])
    cleaned = data.get_insider_information("ABC")
    assert cleaned.iloc[0].share_holding_ratio == 0.9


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
