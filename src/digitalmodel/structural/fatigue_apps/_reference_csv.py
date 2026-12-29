"""Read fatigue condition and history headers before pandas renames duplicates."""

from codecs import BOM_UTF8

import pandas as pd


class RepeatedHeaderError(ValueError):
    """An ambiguous history must not be treated as missing."""


def read_unique_csv(path, encoding=None):
    with open(path, "rb") as stream:
        if stream.read(len(BOM_UTF8)) == BOM_UTF8:
            encoding = "utf-8-sig"
        stream.seek(0)
        # Use the same parser and blank-line rules for the header and the data.
        header = pd.read_csv(stream, encoding=encoding, header=None, nrows=1,
                             dtype=str, keep_default_na=False).iloc[0].str.strip()
        repeated = header[header.duplicated()].unique()
        if len(repeated):
            raise RepeatedHeaderError(f"Repeated CSV columns {repeated.tolist()} in {path}")
        stream.seek(0)
        return pd.read_csv(stream, encoding=encoding)
