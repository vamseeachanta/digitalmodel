import datetime
import json

import pandas as pd

from digitalmodel.common import validate
from .finance_components_get_SEC_data import SECDataForm, SECDataTicker

sec_ticker = SECDataTicker()


def _get_tiingo_api_key():
    """Read the required Tiingo credential from the environment."""
    import os

    api_key = os.environ.get("TIINGO_API_KEY")
    if not api_key:
        raise RuntimeError("TIINGO_API_KEY must be set to fetch Tiingo market data")
    return api_key


class FinanceGetData():

    def __init__(self, cfg):
        self.cfg = cfg
        self.status = {'insider': {}}
        self.days_rolling_array = [20, 100, 50, 150, 200]
        self.company_info = {'DataQuality': []}
        self.option_data = {}

        self.sec_form = SECDataForm()
        self.sec_form4 = pd.DataFrame()
        self.sec_data_duration_years = 2

        self.inside_trader_df = pd.DataFrame()
        self.ratings_df = pd.DataFrame()
        self.option_data = {}

    def valid_ticker(self, ticker=None):
        """Require a nonblank symbol and at least one finite positive real close."""
        if not isinstance(ticker, str) or not ticker.strip():
            return False
        history = self.get_EOD_data_from_yfinance(ticker.strip())
        if not isinstance(history, pd.DataFrame) or "Close" not in history:
            return False
        for close in history["Close"]:
            try:
                validate.positive("Close", close)
            except (TypeError, ValueError):
                continue
            return True
        return False

    def get_data(self, cfg=None):
        """Use the current or supplied config. Fresh analysis takes one ticker without whitespace."""
        if cfg is not None:
            self.cfg = cfg

        if not self.cfg['database']['data_exists']:
            stocks = self.cfg.stocks
            if len(stocks) != 1:
                raise ValueError("Fresh analysis requires exactly one stock")
            ticker = stocks[0].get("ticker")
            if not isinstance(ticker, str) or not ticker or any(c.isspace() for c in ticker):
                raise ValueError("Expected a nonempty ticker without whitespace")
            self.get_stock_price_data()
            self.get_stats()
            self.insider_df = self.get_insider_information(self.company_info["stock_ticker"])
            self.get_ratings()
            self.get_options_data()

    def get_stock_price_data(self):
        self.status.update({'price': True})
        if self.cfg['source'] == 'tiingo':
            self.get_data_from_tiingo()
        elif self.cfg['source'] == 'yfinance':
            self.get_data_from_yfinance()

        else:
            self.status.update({'price': False})
            raise ("No valid data source specified")

    def get_insider_information_from_finviz(self, stock_ticker):
        self.status['insider']['finviz'] = {}
        try:
            from finvizfinance.quote import finvizfinance
            self.fv_ticker = finvizfinance(stock_ticker)
            insider_info_finviz = self.fv_ticker.TickerInsideTrader()
            current_year = datetime.datetime.now().year
            insider_info_finviz['SEC Form 4'] = insider_info_finviz['SEC Form 4'].apply(
                lambda x: str(current_year) + ' ' + x)
            insider_info_finviz['SEC Form 4'] = pd.to_datetime(insider_info_finviz['SEC Form 4'],
                                                               infer_datetime_format=True)
            insider_info_finviz['SEC Form 4'] = insider_info_finviz['SEC Form 4'].apply(
                lambda x: x if x < datetime.datetime.now() else x + datetime.timedelta(days=-365))
            insider_info_finviz['Date'] = insider_info_finviz['SEC Form 4']
            start_date = insider_info_finviz['Date'].min().strftime("%m-%d-%Y")
            end_date = insider_info_finviz['Date'].max().strftime("%m-%d-%Y")
            updated_time = datetime.datetime.now().strftime('%Y-%m-%d %H:%M')
            self.status['insider']['finviz'].update({
                'status': True,
                'start': start_date,
                'end': end_date,
                'updated_time': updated_time
            })
            insider_info_finviz.drop(['SEC Form 4'], axis=1, errors='ignore', inplace=True)
        except:
            insider_info_finviz = pd.DataFrame()
            self.status['insider']['finviz'].update({'status': False})

        return insider_info_finviz

    def get_ratings(self):
        self.status.update({'ratings': True})
        try:
            self.ratings_df = self.fv_ticker.TickerOuterRatings()
        except:
            self.status.update({'ratings': False})
            self.ratings_df = pd.DataFrame()

    def get_options_data(self):
        self.status.update({'options': True})
        try:
            option_dates = list(self.yf_ticker.options)
            for date in option_dates:
                option_chain = self.get_option_data_by_date(date)
                self.option_data.update({date: option_chain})
        except Exception as ex:
            self.status.update({'options': False})
            self.option_data = {}

    def get_option_data_by_date(self, date):
        option_chain = self.yf_ticker.option_chain(date)
        option_chain_dict = {'calls': option_chain.calls, 'puts': option_chain.puts}
        return option_chain_dict

    def get_data_from_tiingo(self):
        import pandas_datareader as pdr
        api_key = _get_tiingo_api_key()
        self.stock_data_array = []
        for stock_info in self.cfg.stocks:
            stock_ticker = stock_info['ticker']
            self.company_info['stock_ticker'] = stock_ticker
            df = pdr.get_data_tiingo(stock_ticker, api_key=api_key)
            df['date'] = [index_value[1] for index_value in df.index]
            for days_rolling in self.days_rolling_array:
                df[str(days_rolling) + '_day_rolling'] = df.close.rolling(window=days_rolling).mean()
            self.stock_data_array.append(df)

    def get_screened_stocks(self):
        from finvizfinance.screener.overview import Overview
        finviz_overview = Overview()
        filters_dict = {'Exchange': 'AMEX', 'Sector': 'Basic Materials'}
        finviz_overview.set_filter(filters_dict=filters_dict)
        df = finviz_overview.ScreenerView()
        df.head()

    def get_data_from_yfinance(self, ticker=None):
        import yfinance as yf
        self.stock_data_array = []
        period = self.cfg.get('period', '5y')
        for stock_info in self.cfg.stocks:
            stock_ticker = stock_info['ticker']
            self.yf_ticker = yf.Ticker(str(stock_ticker))
            self.company_info['stock_ticker'] = stock_ticker
            self.company_info['info'] = self.yf_ticker.info
            df = self.yf_ticker.history(period=period)
            for days_rolling in self.days_rolling_array:
                df[str(days_rolling) + '_day_rolling'] = df.Close.rolling(window=days_rolling).mean()
            self.stock_data_array.append(df)

    def get_EOD_data_from_yfinance(self, ticker):
        period = self.cfg.get('period', '5y')
        import yfinance as yf
        yf_ticker = yf.Ticker(str(ticker))
        company_info = yf_ticker.info
        df = yf_ticker.history(period=period)

        return df

    def get_EOD_with_rolling_averages(self, df):
        for days_rolling in self.days_rolling_array:
            df[str(days_rolling) + '_day_rolling'] = df.Close.rolling(window=days_rolling).mean()

        return df

    def get_stats(self):
        df = self.stock_data_array[0]
        import datetime
        if self.cfg['source'] == 'tiingo':
            num_years = ((df.date.max() - df.date.min()).days / 365.25).__round__(1)
            start_time = df['date'].iloc[-1] + datetime.timedelta(days=-365)
            df_temp = df[df['date'] > start_time].copy()
            fiftyTwoWeekLow = df_temp.get("low", df_temp.close).min()
            fiftyTwoWeekHigh = df_temp.get("high", df_temp.close).max()
        elif self.cfg['source'] == 'yfinance':
            num_years = ((df.index.max() - df.index.min()).days / 365.25).__round__(1)
            fiftyTwoWeekLow = self.yf_ticker.info['fiftyTwoWeekLow']
            fiftyTwoWeekHigh = self.yf_ticker.info['fiftyTwoWeekHigh']
        self.company_info['DataQuality'].append('Stock data duration used : {} yrs'.format(num_years))

        self.company_info.update({'fiftyTwoWeekLow': fiftyTwoWeekLow})
        self.company_info.update({'fiftyTwoWeekHigh': fiftyTwoWeekHigh})

    def get_data_from_morningstar(self):
        data_source = 'morningstar'

        import datetime

        import pandas_datareader.data as web

        start = datetime.datetime(2010, 1, 1)
        end = datetime.datetime(2013, 1, 27)
        f = web.DataReader('OXY', data_source, start, end)

        print(web.DataReader('OXY', data_source, start, end))

    def get_data_from_iex(self):
        days_rolling_array = self.days_rolling_array
        import os
        # SECURITY: do not stamp the API key into the global process
        # environment (it would leak to child processes and /proc/<pid>/environ).
        # Prefer an externally-provided IEX_API_KEY; fall back to config, and
        # pass the key directly to pandas_datareader.
        iex_api_key = os.environ.get("IEX_API_KEY") or self.cfg.default[
            'data_sources']['iex']['api_key']
        # {'tiingo': {'flag': None}}
        from datetime import datetime, timedelta

        import pandas_datareader.data as web
        end_date = datetime.now()
        start_date = end_date - timedelta(days=5479)

        self.stock_data_array = []
        for stock_info in self.cfg.stocks:
            stock_ticker = stock_info['ticker']
            df = web.DataReader(stock_ticker, 'iex', start_date, end_date,
                                api_key=iex_api_key)
            df['date'] = [index_value for index_value in df.index]
            for days_rolling in days_rolling_array:
                df[str(days_rolling) + '_day_rolling'] = df.close.rolling(window=days_rolling).mean()
            self.stock_data_array.append(df)

    def get_sec_data(self, ticker):
        sec_form4 = self.sec_form.get_sec_form_data(ticker, cfg_sec={"filing_type": "4"})
        sec_data = {'sec_form4': sec_form4}
        return sec_data

    def get_tickers_dow(self):
        from yahoo_fin.stock_info import tickers_dow
        tickers = tickers_dow()
        return tickers

    def get_tickers_nasdaq(self):
        from yahoo_fin.stock_info import tickers_nasdaq
        tickers = tickers_nasdaq()
        return tickers

    def get_tickers_sp500(self):
        from yahoo_fin.stock_info import tickers_sp500
        tickers = tickers_sp500()
        return tickers

    def get_insider_information(self, ticker):
        insider_info_finviz = self.get_insider_information_from_finviz(ticker)
        sec_data = self.get_sec_data(ticker)
        sec_form4 = sec_data.get('sec_form4')
        if len(sec_form4) > 0:
            insider_df = sec_form4
            insider_df = self.insider_data_clean_and_add_share_ratio(insider_df)
        elif len(insider_info_finviz) > 0:
            insider_df = insider_info_finviz
            insider_df = self.insider_data_clean_and_add_share_ratio(insider_df)
        else:
            self.status.update({'insider_info': False})
            insider_df = pd.DataFrame()

        return insider_df

    def insider_data_clean_and_add_share_ratio(self, insider_df):
        insider_df.drop(['SEC Form 4', 'Insider_id'], axis=1, inplace=True, errors='ignore')
        columns = ["start_shares", "share_holding_ratio", "average_cost"]
        insider_df[columns] = [
            self.sec_data_get_economic_analysis_for_subset_df(insider_df.iloc[[i]])
            for i in range(len(insider_df))
        ]

        return insider_df

    def sec_data_get_economic_analysis_for_subset_df(self, df):
        """Use finite signed Form 4 changes or nonnegative provider share counts."""
        totals = validate.non_negative_values("#Shares Total", df["#Shares Total"])
        counts = validate.non_negative_values("#Shares", df["#Shares"])
        end_shares = totals[0]
        if "ShareChange" in df:
            change = validate.finite_values("ShareChange", df["ShareChange"]).sum()
        else:
            change = -counts.sum() if df["Transaction"].iloc[-1] in ("Sell", "Sale") else counts.sum()
        start_shares = totals[-1] - change

        if start_shares > 0:
            share_holding_ratio = end_shares / start_shares
        else:
            share_holding_ratio = 1.01

        average_cost = None
        if counts.sum() and not df["Cost"].isna().all():
            costs = validate.non_negative_values("Cost", df["Cost"])
            average_cost = round((counts * costs).sum() / counts.sum(), 3)

        return start_shares, share_holding_ratio, average_cost

    def get_sec_ticker_data(self):

        company_tickers_json = sec_ticker.get_company_tickers()
        company_tickers = json.loads(company_tickers_json)

        company_tickers_exchange_json = sec_ticker.get_company_tickers_exchange()
        company_tickers_exchange = json.loads(company_tickers_exchange_json)

        company_tickers_mf_json = sec_ticker.get_company_tickers_mf()
        company_tickers_mf = json.loads(company_tickers_mf_json)

        sec_ticker_data = {
            'company_tickers': company_tickers,
            'company_tickers_exchange': company_tickers_exchange,
            'company_tickers_mf': company_tickers_mf
        }

        return sec_ticker_data

    def get_yf_institutions(self, ticker):
        import yfinance as yf
        self.yf_ticker = yf.Ticker(str(ticker))
        institutional_holders = self.yf_ticker.get_institutional_holders()
        major_holders = self.yf_ticker.get_major_holders()
        # mf_holders = self.yf_ticker.get_mutualfund_holders()

        return institutional_holders, major_holders
