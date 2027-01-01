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
        """Summarize finite trades by owner and security in filing order."""
        self.status['insider']['relation'] = False
        records = self._insider_rollup(insider_df, by_date=False)
        self.insider_analysis_by_relation_df = pd.DataFrame(records)
        self.status['insider']['relation'] = True
        return records

    def get_insider_analysis_by_timeline(self, insider_df):
        """Summarize finite trades by date, action and security in filing order."""
        self.status['insider']['timeline'] = False
        records = self._insider_rollup(insider_df, by_date=True)
        self.insider_analysis_by_timeline_df = pd.DataFrame(records)
        self.status['insider']['timeline'] = True
        return records

    def _insider_rollup(self, insider_df, *, by_date):
        """Aggregate dated trades with finite signed changes, nonnegative finite
        shares, balances and prices. Only pd.NA denotes an unreported SEC price.
        Form 4 "Holding" rows add untraded balances with zero shares and change.
        Form 4 rows require a table and title. Count the last balance for
        each owner, ownership form and nature within a security. by_date
        is a boolean selecting the date and transaction grouping.
        """
        if not isinstance(by_date, bool):
            raise TypeError("by_date must be boolean")
        if insider_df.empty:
            return []
        trades = insider_df.copy()
        for field in ("#Shares", "#Shares Total"):
            trades[field] = validate.non_negative_values(field, trades[field])
        security = []
        if "ShareChange" in trades:
            trades["ShareChange"] = validate.finite_values("ShareChange", trades["ShareChange"])
            security = ["trasactionType", "SecurityTitle", "ExercisePrice", "ExpirationDate"]
            for field in ("trasactionType", "SecurityTitle"):
                if field not in trades or not all(isinstance(v, str) and v.strip() for v in trades[field]):
                    raise ValueError(f"Missing Form 4 {field}")
            for form, nature in zip(trades["OwnershipForm"], trades["NatureOfOwnership"]):
                if (not isinstance(form, str) or form not in ("", "D", "I")
                        or not isinstance(nature, str) or (form == "I" and not nature.strip())):
                    raise ValueError("Invalid ownership form or nature")
            for field in ("Cost", "ExercisePrice"):
                reported = trades[field].map(lambda value: value is not pd.NA)
                validate.non_negative_values(field, trades.loc[reported, field])
        else:
            trades["Cost"] = validate.non_negative_values("Cost", trades["Cost"])

        keys = ["Date", "Transaction"] if by_date else ["Insider Trading"]
        held = trades["Transaction"] == "Holding" if security else pd.Series(False, index=trades.index)
        holdings, trades = trades[held], trades[~held]
        if security and ((holdings["ShareChange"] != 0).any() or (holdings["#Shares"] != 0).any()):
            raise ValueError("A Form 4 holding has no traded shares")
        # A holding joins the groups of its owner and security (and date, by date).
        match = ["Insider Trading"] + security + (["Date"] if by_date else [])
        holding_keys = holdings[match].astype(str).apply(tuple, axis=1)
        records = []
        for _, group in trades.groupby(keys + security, sort=False, dropna=False):
            first = group.iloc[0]
            shares = group["#Shares"].sum()
            if security:
                group_keys = set(group[match].astype(str).apply(tuple, axis=1))
                # Holdings come first so a same-date trade balance is the last one.
                balanced = pd.concat([holdings[holding_keys.isin(group_keys)], group])
                balanced = balanced.sort_values("Date", kind="stable")
                balances = balanced.groupby(
                    ["Insider Trading", "OwnershipForm", "NatureOfOwnership"], sort=False, dropna=False,
                ).agg(ending=("#Shares Total", "last"), change=("ShareChange", "sum"))
                end = balances.ending.sum()
                start = (balances.ending - balances.change).sum()
            else:
                # Finviz rows run newest first; undo each trade in its own direction.
                end = group["#Shares Total"].sum() if by_date else first["#Shares Total"]
                sold = group["Transaction"].isin(("Sell", "Sale"))
                start = end - group["#Shares"].where(~sold, -group["#Shares"]).sum()

            ratio = end / start if start > 0 else 1.01
            if not security:
                ratio = round(ratio, 2)
            cost = None
            if shares and group["Cost"].notna().all():
                cost = round((group["#Shares"] * group["Cost"]).sum() / shares, 3)
            actions = "; ".join(group["Transaction"].unique())
            owners = [f"{relation}_{get_initials_from_name(owner)}"
                      for relation, owner in zip(group["Relationship"], group["Insider Trading"])]
            row = {key: None if pd.isna(first[key]) else first[key] for key in security}
            end = float(end)
            row.update({"Actions": actions, "Share Holding Ratio": ratio,
                        "Average Cost": cost, "#Shares Total": end})
            if by_date:
                date = first["Date"]
                row["tradeDate"] = date if isinstance(date, str) else pd.Timestamp(date).date().isoformat()
                row["Tooltip"] = f"Average Cost: {cost}; " + "; ".join(owners)
            else:
                row["Relationship"] = owners[0]
                row["Tooltip"] = (f"{first['Relationship']}, Share End/Start # of {ratio}; "
                                  f"End Shares of {end}; Average Cost: {cost}, Actions: {actions}")
            records.append(row)
        return records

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
        """Use dated positive closes and their rolling means, retaining provider gaps."""
        if "Close" not in df_data:
            raise ValueError("Missing Close")
        trend = self.check_if_200_moving_up_for_1mo(df_data)
        dates = pd.DatetimeIndex(df_data["Date"] if "Date" in df_data else df_data.index)
        df_data = df_data.assign(Date=dates.tz_localize(None))
        self.status.update({'breakout_trend': True})
        self.breakout_summary_array = []
        columns = ['Description', 'Value']
        df = pd.DataFrame(columns=columns)
        df.loc[len(df)] = self.check_if_price_above_150_and_200_moving(df_data)
        df.loc[len(df)] = self.check_if_150_moving_above_200_moving(df_data)
        df.loc[len(df)] = trend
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

        Dates come from a Date column or a DatetimeIndex. Closes and mature
        rolling means must be finite positive reals. A missing provider close
        in a floating series restarts the 200-observation window. A history
        with no usable close is invalid.
        """
        dates = pd.Index(df["Date"]) if "Date" in df else df.index
        if (not isinstance(dates, pd.DatetimeIndex) or dates.empty or dates.hasnans
                or not dates.is_monotonic_increasing or not dates.is_unique):
            raise ValueError("Expected increasing trading dates")
        if "200_day_rolling" not in df:
            raise ValueError("Missing 200_day_rolling")
        rolling = df["200_day_rolling"]
        if "Close" in df:
            close = df["Close"]
            if pd.api.types.is_float_dtype(close) and close.hasnans:
                # Corporate actions can have no quote. Only the uninterrupted
                # tail can establish a current trend. Never bridge the gap.
                after_gap = len(close) - close.iloc[::-1].isna().argmax()
                close = close.dropna()
                rolling = rolling.iloc[after_gap:]
                dates = dates[after_gap:]
            closes = validate.non_negative_values("Close", close)
            if not closes.size or (closes == 0).any():
                raise ValueError("Expected positive Close values")
            if len(rolling) < 200:
                return 0.0
        if pd.api.types.is_float_dtype(rolling) and rolling.iloc[:199].isna().all():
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
        purchase price is positive. The purchase date is a calendar date,
        datetime or complete ISO date with optional time and offset.
        Use the calendar date in each label’s own time zone.
        All monetary inputs and split factors must be finite reals.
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

            # Compare daily labels without converting midnight to another zone.
            dates = dates.dt.tz_localize(None).dt.normalize()
            if "purchase_date" not in stock:
                purchase = pd.Timestamp(year=dates.min().year + 1, month=1, day=2)
            else:
                purchase = stock["purchase_date"]
                if isinstance(purchase, str):
                    try:
                        purchase = datetime.datetime.fromisoformat(purchase)
                    except ValueError as exc:
                        raise ValueError("Expected a purchase date in ISO format") from exc
                if not isinstance(purchase, datetime.date) or pd.isna(purchase):
                    raise ValueError("Expected a purchase date")
                purchase = pd.Timestamp(purchase).tz_localize(None).normalize()
            prices = history[dates >= purchase].sort_values("date", ignore_index=True)
            if prices.empty:
                raise ValueError("No prices on or after purchase_date")

            initial = validate.non_negative("initial_investment", stock.get("initial_investment", 1000))
            annual = validate.non_negative("yearly_payment", stock.get("yearly_payment", 1000))
            trading_dates = prices.date.dt.tz_localize(None).dt.normalize()
            first = prices.iloc[0]
            first_price = (first.open + first.close) / 2
            price = validate.positive("purchase_price", stock.get("purchase_price", first_price))
            shares = initial / price
            held_before_history = "purchase_price" in stock and purchase.date() < first.date.date()
            # Invest each payment on the first available trading day on or
            # after the anniversary, after events on shares already held.
            payments = {}
            for year in range(1, prices.date.iloc[-1].year - purchase.year + 1):
                position = trading_dates.searchsorted(purchase + pd.DateOffset(years=year))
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
