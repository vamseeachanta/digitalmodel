import datetime
import pandas as pd

from digitalmodel.common import validate
from digitalmodel.infrastructure.utils.visualization.data_extraction import get_initials_from_name, transform_df_datetime_to_str


class FinanceAnalysis():

    def __init__(self, cfg):
        import pandas as pd
        self.cfg = cfg
        self.insider_analysis_by_relation_df = pd.DataFrame()
        self.insider_analysis_by_timeline_df = pd.DataFrame()
        self.call_effective_value_df = pd.DataFrame()
        self.call_effective_value_df_filtered = pd.DataFrame()
        self.status = {'insider': {}}

    def assign_data(self, data_dict):
        self.df_data = data_dict['df_data']
        self.company_info = data_dict['company_info']
        self.insider_df = data_dict['insider_df']
        self.option_data = data_dict['option_data']
        if self.df_data is not None:
            self.current_price = self.df_data['Close'].iloc[-1]

    def run_long_term_analysis(self):
        self.add_all_ta_features(self.df_data)
        breakout_trend_json = self.get_breakout_trend(self.df_data)
        self.company_info.update({'breakout_trend_indicators': breakout_trend_json})
        insider_info = self.evaluate_insider_trend(self.insider_df)
        self.company_info.update({'insider_info': insider_info})
        if self.option_data:
            call_effective_value_dict = self.call_analysis(self.option_data, self.current_price)
            no_of_closes_call_records = 10
            self.filter_call_analysis_data(no_of_closes_call_records, self.current_price)
            self.company_info.update({'optionanalysis': {'call_analysis': call_effective_value_dict}})

    def evaluate_insider_trend(self, insider_df):
        self.status['insider'].update({'status': True})
        insider_summary_dict = self.get_insider_summary(insider_df.copy())
        insider_analysis_by_relation_dict = self.get_insider_analysis_by_relation(insider_df.copy())
        insider_analysis_by_timeline_dict = self.get_insider_analysis_by_timeline(insider_df.copy())

        insider_info = {
            'insider_summary': insider_summary_dict,
            'insider_by_relation': insider_analysis_by_relation_dict,
            'insider_by_timeline': insider_analysis_by_timeline_dict
        }

        return insider_info

    def get_insider_summary(self, insider_df):
        """Group insider rows by trade type, using Form 4 codes when present."""
        if len(insider_df) > 0:
            insider_df = transform_df_datetime_to_str(insider_df, date_format='%Y-%m-%d')
            insider_df['Tooltip'] = insider_df.apply(lambda row: self.get_tootip_for_insider_summary_row(row), axis=1)
            if "TransactionCode" in insider_df:
                insider_df_buy = insider_df[insider_df.Transaction == "Buy"]
                insider_df_sell = insider_df[insider_df.Transaction == "Sale"]
            else:
                ratios = validate.non_negative_values("share_holding_ratio", insider_df.share_holding_ratio)
                insider_df_buy = insider_df[ratios >= 1]
                insider_df_sell = insider_df[ratios < 1]
        else:
            insider_df_buy = insider_df.copy()
            insider_df_sell = insider_df.copy()
        insider_df_buy_dict = insider_df_buy.to_dict(orient='records')
        insider_df_sell_dict = insider_df_sell.to_dict(orient='records')
        insider_summary = {'insider_df_buy': insider_df_buy_dict, 'insider_df_sell': insider_df_sell_dict}
        return insider_summary

    def get_tootip_for_insider_summary_row(self, row):
        Tooltip = "trasactionType: {}, Insider: {}, Relationship: {}".format(row['Transaction'],
                                                                             row['Insider Trading'],
                                                                             row['Relationship'])
        return Tooltip

    def get_insider_analysis_by_relation(self, insider_df):
        """Group by owner. Shares and reported costs are finite and nonnegative.
        Changes are finite and signed. pd.NA denotes an unpriced SEC transaction.
        """
        self.status['insider'].update({'relation': False})

        if not insider_df.empty:
            insider_df = insider_df.copy()
            for field in ("#Shares", "#Shares Total"):
                insider_df[field] = validate.non_negative_values(field, insider_df[field])
            if "ShareChange" in insider_df:
                insider_df["ShareChange"] = validate.finite_values("ShareChange", insider_df["ShareChange"])
                reported = insider_df["Cost"].map(lambda cost: cost is not pd.NA)
                validate.non_negative_values("Cost", insider_df.loc[reported, "Cost"])
            else:
                validate.non_negative_values("Cost", insider_df["Cost"])

        try:
            columns = ['Relationship', 'Share Holding Ratio', 'Actions', 'Average Cost', 'Tooltip']
            records = []
            inside_traders = insider_df['Insider Trading'].unique()
            for trader_index in range(0, len(inside_traders)):
                inside_trader = inside_traders[trader_index]
                df_insider = insider_df[insider_df['Insider Trading'] == inside_trader].copy()

                if "ShareChange" in df_insider:
                    # SEC filings are sorted oldest first.
                    end_shares = df_insider["#Shares Total"].iloc[-1]
                    start_shares = end_shares - df_insider["ShareChange"].sum()
                else:
                    end_shares = df_insider["#Shares Total"].iloc[0]
                    shares = df_insider["#Shares"].sum()
                    sale = df_insider["Transaction"].iloc[-1] in ("Sell", "Sale")
                    start_shares = df_insider["#Shares Total"].iloc[-1] + (shares if sale else -shares)

                if start_shares > 0:
                    share_holding_ratio = (end_shares / start_shares).__round__(2)
                else:
                    share_holding_ratio = 1.01

                average_cost = None
                quantity = df_insider["#Shares"].sum()
                if quantity and df_insider["Cost"].notna().all():
                    value = (df_insider["#Shares"] * df_insider["Cost"]).sum()
                    average_cost = round(value / quantity, 3)

                transaction_list = list(df_insider['Transaction'].unique())
                trader_intials = get_initials_from_name(inside_trader)
                relationship = df_insider['Relationship'].iloc[0] + '_' + trader_intials

                actions = "; ".join(transaction_list)
                data_tooltip = "{0}, Share End/Start # of {1}; End Shares of {2}; Average Cost: {4}, Actions: {3}".format(
                    df_insider['Relationship'].iloc[0], share_holding_ratio, end_shares, actions, average_cost)
                row_array = [relationship, share_holding_ratio, actions, average_cost, data_tooltip]
                records.append(dict(zip(columns, row_array)))
            self.insider_analysis_by_relation_df = pd.DataFrame(records, columns=columns)
            self.status['insider'].update({'relation': True})
        except:
            self.status['insider'].update({'relation': "Error"})
            return {}

        return records

    def get_insider_analysis_by_timeline(self, insider_df):
        """Group by date and action. Shares and reported costs are finite and
        nonnegative, changes finite and signed. pd.NA denotes an unpriced SEC trade.
        """
        self.status['insider'].update({'timeline': False})

        if not insider_df.empty:
            insider_df = insider_df.copy()
            for field in ("#Shares", "#Shares Total"):
                insider_df[field] = validate.non_negative_values(field, insider_df[field])
            if "ShareChange" in insider_df:
                insider_df["ShareChange"] = validate.finite_values("ShareChange", insider_df["ShareChange"])
                reported = insider_df["Cost"].map(lambda cost: cost is not pd.NA)
                validate.non_negative_values("Cost", insider_df.loc[reported, "Cost"])
            else:
                validate.non_negative_values("Cost", insider_df["Cost"])

        try:
            columns = ['tradeDate', 'Actions', 'Share Holding Ratio', 'Average Cost', 'Tooltip']
            records = []

            trade_dates = insider_df['Date'].unique()
            for trade_date_index in range(0, len(trade_dates)):
                trade_date = trade_dates[trade_date_index]
                df_trade_date = insider_df[insider_df['Date'] == trade_date].copy()

                unique_transactions = df_trade_date['Transaction'].unique()
                for transaction_type in unique_transactions:
                    df_transaction = df_trade_date[df_trade_date['Transaction'] == transaction_type].copy()

                    end_shares = df_transaction['#Shares Total'].sum()
                    shares = df_transaction['#Shares'].sum()
                    if "ShareChange" in df_transaction:
                        # Each trade reports the balance after that trade.
                        # Count only the final balance of each owner.
                        end_shares = df_transaction.groupby("Insider Trading")["#Shares Total"].last().sum()
                        start_shares = end_shares - df_transaction["ShareChange"].sum()
                    elif transaction_type in ['Sell', 'Sale']:
                        start_shares = end_shares + shares
                    else:
                        start_shares = end_shares - shares

                    if start_shares > 0:
                        share_holding_ratio = (end_shares / start_shares).__round__(2)
                    else:
                        share_holding_ratio = 1.01

                    average_cost = None
                    if shares and df_transaction["Cost"].notna().all():
                        value = (df_transaction["#Shares"] * df_transaction["Cost"]).sum()
                        average_cost = round(value / shares, 3)

                    data_tooltip = ''
                    data_tooltip = data_tooltip + 'Average Cost: {}; '.format(average_cost)
                    transaction_tooltip = ''
                    for transaction_index in range(0, len(df_transaction)):
                        inside_trader = df_transaction['Insider Trading'].iloc[transaction_index]
                        trader_intials = get_initials_from_name(inside_trader)
                        relationship = df_trade_date['Relationship'].iloc[0] + '_' + trader_intials
                        transaction_tooltip = transaction_tooltip + relationship + "; "
                    data_tooltip = data_tooltip + transaction_tooltip
                    row_array = [trade_date, transaction_type, share_holding_ratio, average_cost, data_tooltip]
                    records.append(dict(zip(columns, row_array)))

            self.insider_analysis_by_timeline_df = pd.DataFrame(records, columns=columns)
            return records
        except:
            self.status['insider'].update({'timeline': "Error"})
            return {}

    def call_analysis(self, option_data, current_price):
        self.status.update({'options': True})
        option_dates = list(option_data.keys())
        for option_date in option_dates:
            call_data = option_data[option_date]['calls']
            put_data = option_data[option_date]['puts']
            self.evaluate_call_data(option_date, call_data, current_price)
            self.evaluate_put_data(option_date, put_data, current_price)

        call_analysis_dict = self.call_effective_value_df.to_dict(orient='records')
        return call_analysis_dict

    def add_all_ta_features(self, df):
        from ta import add_all_ta_features
        from ta.utils import dropna
        self.status.update({'technical': True})
        df = df.copy()
        df = df.drop(columns=['Dividends', 'Stock Splits'])
        df = dropna(df)
        if self.cfg['source'] == 'yfinance':
            try:
                self.ta = add_all_ta_features(df, open="Open", high="High", low="Low", close="Close", volume="Volume")
            except:
                import pandas as pd
                self.ta = pd.DataFrame()

    def get_breakout_trend(self, df_data):
        self.status.update({'breakout_trend': True})
        import pandas as pd
        self.breakout_summary_array = []
        columns = ['Description', 'Value']
        df = pd.DataFrame(columns=columns)
        df.loc[len(df)] = self.check_if_price_above_150_and_200_moving(df_data)
        df.loc[len(df)] = self.check_if_150_moving_above_200_moving(df_data)
        df.loc[len(df)] = self.check_if_200_moving_up_for_1mo(df_data)
        df.loc[len(df)] = self.check_if_50_day_above_150_and_200_moving(df_data)
        df.loc[len(df)] = self.check_if_price_above_50_moving(df_data)
        df.loc[len(df)] = self.check_if_price_above_1p3_52wk_low(df_data)
        df.loc[len(df)] = self.check_if_price_near_52wk_high_range(df_data)

        return df

    def check_if_price_above_150_and_200_moving(self, df, close="Close"):
        description = 'Price Above 150 & 200 day avgs.'
        if df.iloc[-1][close] > df.iloc[-1]['150_day_rolling'] and df.iloc[-1][close] > df.iloc[-1]['200_day_rolling']:
            value = True
        else:
            value = False
        return [description, value]

    def check_if_150_moving_above_200_moving(self, df):
        description = '150 day avg. above 200 day avg.'
        if df.iloc[-1]['150_day_rolling'] > df.iloc[-1]['200_day_rolling']:
            value = True
        else:
            value = False
        return [description, value]

    def check_if_200_moving_up_for_1mo(self, df):
        description = '200 day avg. uptrend for 1 mo [n mo.]'
        no_of_months_trend_above = self.get_200_moving_up_for_n_mo(df)
        if no_of_months_trend_above >= 1:
            value = True
        else:
            value = False

        return [description, str(value) + " [{} mo.]".format(no_of_months_trend_above)]

    def get_200_moving_up_for_n_mo(self, df):
        """Count rising half-month windows on ordered, unique trading dates.

        Dates come from a Date column or a DatetimeIndex. Rolling averages
        must be finite positive reals after the initial 199-day warm-up.
        """
        dates = pd.Index(df["Date"]) if "Date" in df else df.index
        if (not isinstance(dates, pd.DatetimeIndex) or dates.empty or dates.hasnans
                or not dates.is_monotonic_increasing or not dates.is_unique):
            raise ValueError("Expected increasing trading dates")
        if "200_day_rolling" not in df:
            raise ValueError("Missing 200_day_rolling")
        rolling = df["200_day_rolling"]
        if (len(rolling) >= 200 and pd.api.types.is_float_dtype(rolling)
                and rolling.iloc[:199].isna().all()):
            rolling = rolling.iloc[199:]
            dates = dates[199:]
        values = validate.non_negative_values("200_day_rolling", rolling)
        if not values.size or (values == 0).any():
            raise ValueError("Expected positive rolling averages")
        differences = pd.Series(values).diff()
        months = 0.0
        for half_months in range(1, 11):
            start = dates[-1] - pd.DateOffset(days=15 * half_months)
            window = differences[dates > start]
            if start < dates[0] or window.empty or window.isna().any() or not (window > 0).all():
                break
            months = half_months / 2
        return months

    def check_if_50_day_above_150_and_200_moving(self, df):
        description = '50 day avg. Above 150 & 200 day avgs.'
        if df.iloc[-1]['50_day_rolling'] > df.iloc[-1]['150_day_rolling'] and df.iloc[-1]['50_day_rolling'] > df.iloc[
                -1]['200_day_rolling']:
            value = True
        else:
            value = False
        return [description, value]

    def check_if_price_above_50_moving(self, df, close='Close'):
        description = 'Price Above 50 day avg. [x; y %]'
        price_above_50_moving = (df.iloc[-1][close] - df.iloc[-1]['50_day_rolling']).__round__(1)
        percent_price_above_50_moving = ((df.iloc[-1][close] - df.iloc[-1]['50_day_rolling']) /
                                         df.iloc[-1]['50_day_rolling'] * 100).__round__(0)
        if price_above_50_moving > 0:
            value = True
        else:
            value = False
        return [description, str(value) + " [{}; {}%]".format(price_above_50_moving, percent_price_above_50_moving)]

    def check_if_price_above_1p3_52wk_low(self, df, close='Close'):
        description = 'Price 30% Above 52 wk low [% above]'
        fiftyTwoWeekLow = df[df['Date'] > datetime.datetime.now() + datetime.timedelta(days=-365)].Close.min()
        percent_above_52wklow = ((df.iloc[-1][close] / fiftyTwoWeekLow - 1) * 100).__round__(0)
        if percent_above_52wklow > 30:
            value = True
        else:
            value = False

        return [description, str(value) + " [{} %]".format(percent_above_52wklow)]

    def check_if_price_near_52wk_high_range(self, df, close='Close'):
        description = 'Price within 25% of 52 wk high range [% value]'
        fiftyTwoWeekHigh = df[df['Date'] > datetime.datetime.now() + datetime.timedelta(days=-365)].Close.max()
        percent_above_52wkhigh = ((df.iloc[-1][close] / fiftyTwoWeekHigh - 1) * 100).__round__(0)
        if percent_above_52wkhigh > -25:
            value = True
        else:
            value = False

        return [description, str(value) + " [{} %]".format(percent_above_52wkhigh)]

    def evaluate_call_data(self, option_date, option_data, current_price):
        # TODO Options transaction costs are not taken into account
        if self.call_effective_value_df.empty:
            import pandas as pd
            columns = ['expirationDate', 'strike', 'effectiveValuePerShare', 'Tooltip']
            self.call_effective_value_df = pd.DataFrame(columns=columns)

        for od_index in range(0, len(option_data)):
            strike = option_data['strike'].iloc[od_index]
            lastPrice = option_data['lastPrice'].iloc[od_index]
            bid = option_data['bid'].iloc[od_index]
            contract_cost = max(lastPrice, bid)
            tool_tip = "{0}, {1}".format(strike, option_date)
            if contract_cost > 0:
                effectiveValuePerShare = contract_cost + (current_price - strike)
                if effectiveValuePerShare < 0:
                    effectiveValuePerShare = 0
            else:
                effectiveValuePerShare = 0
            call_analysis_array = [option_date, strike, effectiveValuePerShare, tool_tip]
            self.call_effective_value_df.loc[len(self.call_effective_value_df)] = call_analysis_array

    def evaluate_put_data(self, option_date, put_data, current_price):
        pass

    def evaluate_returns(self):
        self.get_return_on_investment()

    def evaluate_returns_for_initial_investment(self):
        pass

    def get_return_on_investment(self):
        """Reinvest cash on unadjusted Tiingo prices in trading-date order.

        Histories require datetime dates, positive open/close prices and
        nonnegative dividends. Split factors, if supplied, must be positive.
        Initial investment and yearly payment are nonnegative. An optional
        purchase price is positive and the purchase date is a date or date
        string. All monetary inputs and split factors must be finite reals.
        An explicit purchase price and earlier date establish shares held
        before the first recorded trading day.
        """
        self.df_returns_arrays = []
        for index, history in enumerate(self.stock_data_array):
            stock = self.cfg.stocks[index]
            # Tiingo also uses date as a level of its (symbol, date) index.
            history = history.reset_index(drop=True)
            if history.empty or not {"date", "open", "close", "divCash"}.issubset(history):
                raise ValueError("Expected nonempty date, open, close and divCash columns")
            dates = history.date
            if not pd.api.types.is_datetime64_any_dtype(dates) or dates.isna().any():
                raise ValueError("Expected valid trading dates")
            for key in ("open", "close", "splitFactor", "divCash"):
                if key == "splitFactor" and key not in history:
                    continue
                values = validate.non_negative_values(key, history[key])
                if key != "divCash" and (values == 0).any():
                    raise ValueError(f"{key} must be positive")
                history[key] = values

            if "purchase_date" not in stock:
                purchase = pd.Timestamp(year=dates.min().year + 1, month=1, day=2, tz=dates.dt.tz)
            else:
                purchase = stock["purchase_date"]
                if not isinstance(purchase, (str, datetime.date)) or pd.isna(purchase):
                    raise ValueError("Expected a purchase date")
                purchase = pd.Timestamp(purchase)
                if pd.isna(purchase):
                    raise ValueError("Expected a purchase date")
                if purchase.tz is None:
                    purchase = purchase.tz_localize(dates.dt.tz)
                elif dates.dt.tz is None:
                    purchase = purchase.tz_localize(None)
            prices = history[dates >= purchase].sort_values("date", ignore_index=True)
            if prices.empty:
                raise ValueError("No prices on or after purchase_date")

            initial = validate.non_negative("initial_investment", stock.get("initial_investment", 1000))
            annual = validate.non_negative("yearly_payment", stock.get("yearly_payment", 1000))
            first = prices.iloc[0]
            first_price = (first.open + first.close) / 2
            price = validate.positive("purchase_price", stock.get("purchase_price", first_price))
            shares = initial / price
            held_before_history = "purchase_price" in stock and purchase.date() < first.date.date()
            # Invest each payment on the first available trading day on or
            # after the anniversary, after events on shares already held.
            payments = {}
            for year in range(1, prices.date.iloc[-1].year - purchase.year + 1):
                position = prices.date.searchsorted(purchase + pd.DateOffset(years=year))
                if position < len(prices) and annual:
                    payments[position] = payments.get(position, 0) + annual
            events = {0: shares}
            for i, row in enumerate(prices.itertuples(index=False)):
                # An explicit earlier purchase establishes pre-existing shares.
                # Shares bought at the first observed price miss that day's events.
                eligible = i > 0 or held_before_history
                factor = getattr(row, "splitFactor", 1) if eligible else 1
                dividend = row.divCash if eligible else 0
                if factor != 1 or dividend or i in payments:
                    shares *= factor
                    shares += (shares * dividend + payments.get(i, 0)) / ((row.open + row.close) / 2)
                    events[i] = shares
            events[len(prices) - 1] = shares
            result = prices.loc[list(events)].reset_index(drop=True)
            result["no_of_shares"] = list(events.values())
            result["value"] = result.close * result.no_of_shares
            result["cash_value"] = 0.0
            self.df_returns_arrays.append(result)

    def filter_call_analysis_data(self, n, current_price):
        from digitalmodel.infrastructure.utils.visualization.data_extraction import getClosestIntegerInList
        current_price = int(current_price)
        strike_prices = list(self.call_effective_value_df.strike.unique())
        strike_prices.sort()
        closest_value, closest_value_index = getClosestIntegerInList(strike_prices, current_price)
        nieghbours = int(n / 2)
        start_index = closest_value_index - nieghbours
        if start_index < 0:
            start_index = 0
        end_index = closest_value_index + nieghbours
        if end_index > len(strike_prices):
            end_index = len(strike_prices)
        strike_prices_filtered = strike_prices[start_index:end_index]
        self.call_effective_value_df_filtered = self.call_effective_value_df[
            self.call_effective_value_df['strike'].isin(strike_prices_filtered)].copy()
