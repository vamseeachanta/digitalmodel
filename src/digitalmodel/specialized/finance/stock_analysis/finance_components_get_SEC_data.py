from decimal import Decimal, InvalidOperation
import logging
import re
import time
import traceback
import xml.etree.ElementTree as ET

import lxml
import pandas as pd
import xmltodict

from digitalmodel.common import validate
from digitalmodel.infrastructure.utils.visualization.data_extraction import ReadDataFromString, ReadURLData, RegEx

re_methods = RegEx()

SEC_EDGAR_RATE_LIMIT_SLEEP_INTERVAL = 0.2
read_string = ReadDataFromString()

sec_http_user_agent = {
    'User-Agent': 'Vamsee Achanta support@example.com',
    'Accept-Encoding': 'gzip, deflate',
    'Host': 'www.sec.gov'
}
read_url = ReadURLData(cfg={'headers': sec_http_user_agent})


class SECDataTicker():

    def __init__(self):
        pass

    def get_company_tickers_exchange(self):
        url = 'https://www.sec.gov/files/company_tickers_exchange.json'
        cfg = {'headers': sec_http_user_agent, 'url': url}
        data = read_url.get_response_data(cfg)
        time.sleep(SEC_EDGAR_RATE_LIMIT_SLEEP_INTERVAL)
        return data

    def get_company_tickers_mf(self):
        url = 'https://www.sec.gov/files/company_tickers_mf.json'
        cfg = {'headers': sec_http_user_agent, 'url': url}
        data = read_url.get_response_data(cfg)
        time.sleep(SEC_EDGAR_RATE_LIMIT_SLEEP_INTERVAL)
        return data

    def get_company_tickers(self):
        url = 'https://www.sec.gov/files/company_tickers.json'
        cfg = {'headers': sec_http_user_agent, 'url': url}
        data = read_url.get_response_data(cfg)
        time.sleep(SEC_EDGAR_RATE_LIMIT_SLEEP_INTERVAL)
        return data


class SECDataForm():

    def __init__(self):
        self.sec_analysis_filing_types = ['10-K', '10-Q', '3', '4', '8-K', 'SC 13D', 'SC 13G', '13F-HR', '13F-NT']

    def get_sec_form_data(self, ticker, cfg_sec):
        """Retrieve filings for a ticker and filing settings, retaining each Form 4 trade."""
        filing_type = str(cfg_sec.get("filing_type"))
        transactions = []
        include_amends = cfg_sec.get('include_amends')
        after_date = cfg_sec.get('after_date')
        before_date = cfg_sec.get('before_date')
        num_filings_to_download = cfg_sec.get('num_filings_to_download')

        sec_form_columns = self.get_columns_by_filing_type(filing_type)
        sec_form_data = pd.DataFrame(columns=sec_form_columns)

        try:
            from sec_edgar_downloader._utils import get_filing_urls_to_download
            filings_to_fetch = get_filing_urls_to_download(filing_type,
                                                           ticker,
                                                           num_filings_to_download=num_filings_to_download,
                                                           after_date=after_date,
                                                           before_date=before_date,
                                                           include_amends=include_amends)

            for filing in filings_to_fetch:
                time.sleep(SEC_EDGAR_RATE_LIMIT_SLEEP_INTERVAL)

                url = self.get_form_url_by_filing_type(filing_type, filing)
                cfg_temp = {'url': url}
                response_data = read_url.get_response_data(cfg_temp)
                try:
                    if filing_type == "4":
                        transactions.extend(self.parse_form_4_rows(response_data))
                    if filing_type == '13F-HR':
                        result = self.parse_form_13F_HR(response_data)
                        sec_form_data = result
                    if filing_type == '13F-NT':
                        result = self.parse_form_13F_NT(response_data)
                        sec_form_data = result
                    if filing_type == 'SC 13G':
                        result = self.parse_form_SC_13G(response_data)
                        result.update(cfg_temp)
                        sec_form_data = result

                    if filing_type == 'SC 13D':
                        result = self.parse_form_SC_13D(response_data)
                        result.update(cfg_temp)
                        sec_form_data = result
                except Exception as e:
                    print("Failed parsing URL {0} for ticker {1}".format(url, ticker))

            if filing_type == "4":
                sec_form_data = pd.DataFrame(transactions, columns=sec_form_columns)
                sec_form_data["Date"] = pd.to_datetime(sec_form_data["Date"])
                sec_form_data.sort_values("Date", kind="stable", inplace=True, ignore_index=True)
            logging.info("{0}".format({'sec_data_' + filing_type: True}))
        except:
            logging.debug(f"Unable to obtain SEC form data for filing type: {filing_type}".format(filing_type))
            print(f"Unable to obtain SEC form data for filing type: {filing_type}".format(filing_type))
            logging.info("StockAnalysis Data Error: (%s)" % traceback.format_exc())
            print("StockAnalysis Data Error: (%s)" % traceback.format_exc())
            logging.info("{0}".format({'sec_data_' + filing_type: False}))

        return sec_form_data

    def get_valid_forms(self, ticker):
        from sec_edgar_downloader._utils import get_filing_urls_to_download
        ticker_valid_filing_types = []
        for filing_type in self.sec_analysis_filing_types:
            filings_to_fetch = get_filing_urls_to_download(filing_type,
                                                           ticker,
                                                           num_filings_to_download=1,
                                                           after_date=None,
                                                           before_date=None,
                                                           include_amends=True)
            if len(filings_to_fetch) > 0:
                ticker_valid_filing_types.append(filing_type)

        return ticker_valid_filing_types

    def get_cusip(self, ticker, valid_sec_forms):
        cusip = None
        status = {}
        sec_form_data = {}
        cfg_sec = {}
        if 'SC 13G' in valid_sec_forms:
            cfg_sec = {
                'filing_type': 'SC 13G',
                'num_filings_to_download': 1,
                'include_amends': False,
                'after_date': None,
                'before_date': None
            }

            sec_form_data = self.get_sec_form_data(ticker, cfg_sec)
            cusip_url = sec_form_data.get('url', None)
            logging.debug(f"cusip_url: {cusip_url}".format(cusip_url))
            lines_with_cusip = sec_form_data.get('cusip', [])
            if len(lines_with_cusip) > 0:
                cusip = self.get_cusip_from_string(cusip, lines_with_cusip)
        elif (cusip is None) and ('SC 13D' in valid_sec_forms):
            cfg_sec = {
                'filing_type': 'SC 13D',
                'num_filings_to_download': 1,
                'include_amends': False,
                'after_date': None,
                'before_date': None
            }
            sec_form_data = self.get_sec_form_data(ticker, cfg_sec)
            cusip_url = sec_form_data.get('url', None)
            logging.debug(f"cusip_url: {cusip_url}".format(cusip_url))
            lines_with_cusip = sec_form_data.get('cusip', [])
            if len(lines_with_cusip) > 0:
                cusip = self.get_cusip_from_string(cusip, lines_with_cusip)

        status.update({'cusip_url': sec_form_data.get('url', None), 'cusip_form': cfg_sec.get('filing_type', None)})

        return cusip, status

    def get_cusip_from_string(self, cusip, lines_with_cusip):
        pattern_list = [r'CUSIP Number:', r'CUSIP No.']

        for line_with_cusip in lines_with_cusip:
            for pattern in pattern_list:
                if pattern in line_with_cusip:
                    cusip_array = re.findall(pattern + '(.*)', line_with_cusip)[0].split(' ')
                    for item in cusip_array:
                        if len(item) == 9:
                            cusip = item
                            return cusip

    def get_columns_by_filing_type(self, filing_type):
        """Accept a supported filing code as text or a finite positive whole number."""
        if not isinstance(filing_type, str):
            number = validate.positive("filing_type", filing_type)
            if not number.is_integer():
                raise ValueError("Expected an integer filing code")
            filing_type = str(int(number))
        if filing_type not in self.sec_analysis_filing_types:
            raise ValueError("Expected a supported filing code")
        if filing_type == "4":
            columns = [
                'trasactionType', 'Insider Trading', 'Relationship', 'Date', 'Transaction', 'Cost', '#Shares',
                'Value ($)', '#Shares Total', 'SEC Form 4', 'Insider_id', 'TransactionCode', 'ShareChange',
                'SecurityTitle', 'ExercisePrice', 'ExpirationDate', 'OwnershipForm',
                'NatureOfOwnership', 'ShareRatio'
            ]
        else:
            columns = None

        return columns

    def get_form_url_by_filing_type(self, filing_type, filing):
        url = None
        if filing_type == "4":
            url = filing.filing_details_url
        elif filing_type == '13F-HR':
            url = filing.full_submission_url
        elif filing_type == '13F-NT':
            url = filing.full_submission_url
        elif filing_type == 'SC 13D':
            url = filing.full_submission_url
        elif filing_type == 'SC 13G':
            url = filing.full_submission_url

        return url

    def parse_form_13F_HR(self, data):
        dict_obj_arrays = read_string.get_xml_dict_from_byte_data(data)

        infoTable = dict_obj_arrays[1]['informationTable']['infoTable']
        infoTable_df = pd.DataFrame(infoTable)
        json_obj = infoTable_df.to_json(orient='records')

        try:
            reportCalendarOrQuarter = dict_obj_arrays[0]['edgarSubmission']['formData']['coverPage'][
                'reportCalendarOrQuarter']
        except:
            reportCalendarOrQuarter = None
        try:
            signatureDate = dict_obj_arrays[0]['edgarSubmission']['formData']['signatureBlock']['signatureDate']
        except:
            signatureDate = None

        result = {
            'infoTable': json_obj,
            'reportCalendarOrQuarter': reportCalendarOrQuarter,
            'signatureDate': signatureDate
        }

        return result

    def parse_form_13F_NT(self, data):
        dict_obj_arrays = read_string.get_xml_dict_from_byte_data(data)

        infoTable = dict_obj_arrays[1]['informationTable']['infoTable']
        infoTable_df = pd.DataFrame(infoTable)
        json_obj = infoTable_df.to_json(orient='records')

        try:
            reportCalendarOrQuarter = dict_obj_arrays[0]['edgarSubmission']['formData']['coverPage'][
                'reportCalendarOrQuarter']
        except:
            reportCalendarOrQuarter = None
        try:
            signatureDate = dict_obj_arrays[0]['edgarSubmission']['formData']['signatureBlock']['signatureDate']
        except:
            signatureDate = None

        result = {
            'infoTable': json_obj,
            'reportCalendarOrQuarter': reportCalendarOrQuarter,
            'signatureDate': signatureDate
        }

        return result

    def parse_form_SC_13D(self, data_byte):
        lines_with_cusip_keywords = self.prepare_SC_13_form_for_cusip_extraction(data_byte)

        result = {'cusip': lines_with_cusip_keywords}
        return result

    def parse_form_SC_13G(self, data_byte):
        lines_with_cusip_keywords = self.prepare_SC_13_form_for_cusip_extraction(data_byte)

        result = {'cusip': lines_with_cusip_keywords}
        return result

    def prepare_SC_13_form_for_cusip_extraction(self, data_byte):
        cfg_temp = {'data_byte': data_byte, 'features': 'lxml'}
        text_without_html_tags = re_methods.get_without_html_tags(cfg_temp)
        pattern = [r'[^\x00-\x7F]+']
        replace_with = [' ']
        cfg_temp = {'data_string': text_without_html_tags, 'pattern': pattern, 'replace_with': replace_with}
        text_without_spaces = re_methods.replace_in_string(cfg_temp)
        pattern = '/n'
        replace_with = '\n'
        cfg_temp = {'data_string': text_without_spaces, 'pattern': pattern, 'replace_with': replace_with}
        clean_text_string = re_methods.replace_in_string(cfg_temp)
        pattern = [r'CUSIP No.(\s*)', r'CUSIP(\s*)No.(\s*)', r'CUSIP NO.(\s*)', r'CUSIP(\s*)NO.(\s*)']
        replace_with = r'CUSIP No. '
        cfg_temp = {'data_string': clean_text_string, 'pattern': pattern, 'replace_with': replace_with}
        clean_text_string_key_words_1 = re_methods.replace_in_string(cfg_temp)
        pattern = [r'CUSIP Number:(\s*)', r'CUSIP(\s*)Number:(\s*)', r'CUSIP NUMBER:(\s*)', r'CUSIP(\s*)NUMBER:(\s*)']
        replace_with = r'CUSIP Number: '
        cfg_temp = {'data_string': clean_text_string_key_words_1, 'pattern': pattern, 'replace_with': replace_with}
        clean_text_string_key_words_2 = re_methods.replace_in_string(cfg_temp)
        key_words = ['CUSIP No.', 'CUSIP Number:']
        cfg_temp = {
            'data_string': clean_text_string_key_words_2,
            'line': {
                'key_words': key_words,
                'transform': {
                    'scale': 1,
                    'shift': 0
                }
            }
        }
        lines_with_keywords = read_string.get_all_lines_containing_any_key_words(cfg_temp)

        return lines_with_keywords

    def parse_form_4(self, response_data):
        """Read Form 4 XML, returning a single row for one trade or a list for several."""
        rows = self.parse_form_4_rows(response_data)
        return rows[0] if len(rows) == 1 else rows

    def parse_form_4_rows(self, response_data):
        """Read ordinary and derivative transactions in Form 4 XML text or bytes.

        Each trade needs a security title, ISO date, direction, share count and ending
        holdings. A missing price is represented by pd.NA, distinct from a
        reported zero or a malformed numeric field. Exercise prices, if
        supplied, must be finite nonnegative decimals. They identify the
        derivative separately from its transaction price. Ownership, if reported,
        is D or I, with the nature of each indirect holding given as text.
        """
        if not isinstance(response_data, (str, bytes)):
            raise TypeError("Expected Form 4 XML text or bytes")
        document = xmltodict.parse(response_data)["ownershipDocument"]
        owner, relationship = self.get_owner_info(document["reportingOwner"])
        rows, holdings = [], []
        for kind in ("nonDerivative", "derivative"):
            table = document.get(kind + "Table") or {}
            for entry in ("Transaction", "Holding"):
                items = table.get(kind + entry, [])
                for item in items if isinstance(items, list) else [items]:
                    security = self._form_4_security(item)
                    if entry == "Holding":
                        # SEC Form 4 instruction 4(a)(i), p. 7: report total ownership
                        # of each class traded; 4(b)(iii), p. 8: one line per form.
                        total = self._form_4_amount(
                            "holdings", item["postTransactionAmounts"]["sharesOwnedFollowingTransaction"]["value"])
                        holdings.append((kind + "Table", total, security))
                        continue
                    date = item["transactionDate"]["value"]
                    if not isinstance(date, str) or not re.fullmatch(r"\d{4}-\d{2}-\d{2}", date):
                        raise ValueError("Expected a Form 4 transaction date")
                    cost, label, ratio, total, change, code = self.get_trasactionTable(pd.DataFrame([item]))
                    title, exercise, expiration, form, nature = security
                    rows.append([
                        kind + "Table", owner, relationship, pd.Timestamp(date), label,
                        cost if cost is not None else pd.NA, abs(change), None, total,
                        None, None, code, change, title, exercise, expiration, form, nature, ratio,
                    ])
        if not rows:
            raise ValueError("Missing Form 4 transactions")
        # A holding is a balance, not a trade: no shares, price, change or code.
        # It is repeated on each transaction date so both rollups can find it.
        for date in dict.fromkeys(row[3] for row in rows):
            for table, total, (title, exercise, expiration, form, nature) in holdings:
                rows.append([
                    table, owner, relationship, date, "Holding", pd.NA, 0.0, None, total,
                    None, None, None, 0.0, title, exercise, expiration, form, nature, None,
                ])
        return rows

    def _form_4_amount(self, key, value):
        """Read a finite nonnegative decimal XML field or real number."""
        if isinstance(value, str):
            if "_" in value:
                raise ValueError(f"Invalid {key}")
            try:
                value = Decimal(value)
            except InvalidOperation as exc:
                raise ValueError(f"Invalid {key}") from exc
        return validate.non_negative(key, value)

    def _form_4_security(self, item):
        """Return the title, exercise price, expiration, ownership form and nature."""
        title = (item.get("securityTitle") or {}).get("value")
        if not isinstance(title, str) or not title.strip():
            raise ValueError("Expected a Form 4 security title")
        # SEC Form 4 instructions, p. 8. A missing legacy ownership
        # block is unreported, not evidence of direct ownership.
        form = nature = ""
        if "ownershipNature" in item:
            ownership = item["ownershipNature"]
            if not isinstance(ownership, dict):
                raise ValueError("Invalid ownership block")
            direct = ownership.get("directOrIndirectOwnership")
            indirect = ownership.get("natureOfOwnership", {})
            if not isinstance(direct, dict) or not isinstance(indirect, dict):
                raise ValueError("Invalid ownership fields")
            form = direct.get("value")
            nature = indirect.get("value", "")
            if (form not in ("D", "I") or not isinstance(nature, str)
                    or (form == "I" and not nature.strip())):
                raise ValueError("Invalid ownership form or nature")
        exercise = (item.get("conversionOrExercisePrice") or {}).get("value", pd.NA)
        if exercise is not pd.NA:
            if not isinstance(exercise, str):
                raise ValueError("Invalid exercise price")
            exercise = self._form_4_amount("ExercisePrice", exercise)
        expiration = (item.get("expirationDate") or {}).get("value")
        if expiration is not None:
            expiration = pd.to_datetime(expiration, format="%Y-%m-%d", errors="raise").date().isoformat()
        return title.strip(), exercise, expiration, form, nature.strip()

    def get_owner_info(self, owner_data):
        if type(owner_data) is list:
            Owner = [item['reportingOwnerId']['rptOwnerName'] for item in owner_data]
            Owner = ' ; '.join(Owner)
            # TODO expand to entire array instead of first item
            Relationship = self.get_Relationship(owner_data[0])
        else:
            Owner = owner_data['reportingOwnerId']['rptOwnerName']
            Relationship = self.get_Relationship(owner_data)

        return Owner, Relationship

    def get_Relationship(self, owner_data):
        reportingOwnerRelationship = owner_data['reportingOwnerRelationship']
        officerTitle = None
        officerTitle = reportingOwnerRelationship.get('officerTitle', None)
        # officerTitle = [item['reportingOwnerRelationship']['officerTitle'] for item in owner_data]
        if officerTitle is not None:
            Relationship = officerTitle
        elif ('isDirector' in reportingOwnerRelationship) and (reportingOwnerRelationship['isDirector'] == '1' or
                                                               reportingOwnerRelationship['isDirector']):
            Relationship = 'Director'
        elif ('isOfficer' in reportingOwnerRelationship) and (reportingOwnerRelationship['isOfficer'] == '1' or
                                                              reportingOwnerRelationship['isOfficer']):
            Relationship = 'Officer'
        elif ('isTenPercentOwner'
              in reportingOwnerRelationship) and (reportingOwnerRelationship['isTenPercentOwner'] == '1' or
                                                  reportingOwnerRelationship['isTenPercentOwner']):
            Relationship = 'TenPercentOwner'
        elif ('isOther' in reportingOwnerRelationship) and (reportingOwnerRelationship['isOther'] == '1' or
                                                            reportingOwnerRelationship['isOther']):
            Relationship = 'Other'
        else:
            Relationship = None

        return Relationship

    def get_transaction_info(self, transaction_data):
        """Read a parsed ownership document with derivative or ordinary transactions."""
        if transaction_data.get("derivativeTable"):
            return "derivativeTable", *self.get_derivativeTrasactionTable(transaction_data["derivativeTable"])
        if transaction_data.get("nonDerivativeTable"):
            return "nonDerivativeTable", *self.get_nonDerivativeTrasactionTable(transaction_data["nonDerivativeTable"])
        raise ValueError("Missing Form 4 transactions")

    def get_nonDerivativeTrasactionTable(self, table_data):
        """Accept one parsed nonderivative transaction or a list of them."""
        rows = table_data["nonDerivativeTransaction"]
        return self.get_trasactionTable(pd.DataFrame(rows if isinstance(rows, list) else [rows]))

    def get_derivativeTrasactionTable(self, table_data):
        """Accept one parsed derivative transaction or a list of them."""
        rows = table_data["derivativeTransaction"]
        return self.get_trasactionTable(pd.DataFrame(rows if isinstance(rows, list) else [rows]))

    def get_trasactionTable(self, table_df):
        """Summarize Form 4 rows with A/D direction and optional transaction coding.

        Shares, ending holdings and reported prices must be finite nonnegative
        numbers or decimal XML fields. The direction determines share changes.
        Only the transaction code identifies a purchase or sale.
        """
        if table_df.empty:
            raise ValueError("Missing Form 4 transactions")
        changes, holdings, codes, labels = [], [], [], []
        total_value = 0.0
        priced = True
        # SEC Form 4 instructions, transaction codes (page 11).
        trades = {("S", "D"): "Sale", ("P", "A"): "Buy", ("F", "D"): "Withholding"}
        for row in table_df.to_dict("records"):
            amounts = row["transactionAmounts"]
            direction = amounts["transactionAcquiredDisposedCode"]["value"]
            if direction not in ("A", "D"):
                raise ValueError("Expected acquisition or disposition")
            coding = row.get("transactionCoding")
            code = coding.get("transactionCode") if isinstance(coding, dict) else None
            if code is not None and (not isinstance(code, str) or not re.fullmatch("[A-Z]", code)):
                raise ValueError("Invalid Form 4 transaction code")
            codes.append(code)
            labels.append(trades.get((code, direction), "Acquisition" if direction == "A" else "Disposition"))

            fields = {
                "shares": amounts["transactionShares"]["value"],
                "holdings": row["postTransactionAmounts"]["sharesOwnedFollowingTransaction"]["value"],
            }
            price = amounts.get("transactionPricePerShare")
            if isinstance(price, dict) and "value" in price:
                fields["price"] = price["value"]
            for key, value in fields.items():
                fields[key] = self._form_4_amount(key, value)
            changes.append(fields["shares"] if direction == "A" else -fields["shares"])
            holdings.append(fields["holdings"])
            unit_price = fields.get("price")
            if unit_price is None:
                priced = False
            else:
                total_value += unit_price * fields["shares"]

        starting = holdings[0] - changes[0]
        share_ratio = holdings[-1] / starting if starting > 0 else 5
        quantity = sum(abs(change) for change in changes)
        cost = total_value / quantity if priced and quantity else None
        if len(changes) == 1:
            cost = unit_price
        transaction = labels[0] if len(set(labels)) == 1 else "Mixed"
        code = codes[0] if len(set(codes)) == 1 else tuple(codes)
        return cost, transaction, share_ratio, holdings[-1], sum(changes), code
