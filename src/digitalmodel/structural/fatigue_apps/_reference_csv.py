"""Read fatigue condition and history headers before pandas renames duplicates."""

from codecs import BOM_UTF8, lookup
from pathlib import Path

import pandas as pd
from pandas.io.common import get_handle


class RepeatedHeaderError(ValueError):
    """An ambiguous history must not be treated as missing."""


def read_unique_csv(path: str | Path, encoding: str = "utf-8-sig") -> pd.DataFrame:
    """Read a local CSV path with a Python text encoding.

    Named columns must be unique after trimming. Leave blank header cells
    to pandas, which assigns each an independent positional name.
    A UTF-8 signature overrides the history encoding. Pandas infers compression
    from the filename and retains its usual data types and missing values.
    """
    path = Path(path)
    if lookup(encoding).name != "utf-8-sig":
        with get_handle(path, "rb", compression="infer", is_text=False) as source:
            if source.handle.read(len(BOM_UTF8)) == BOM_UTF8:
                encoding = "utf-8-sig"

    # Pass the path on both reads so even non-seekable decompressors work.
    header = pd.read_csv(path, encoding=encoding, header=None, nrows=1,
                         dtype=str, keep_default_na=False).iloc[0].str.strip()
    named = header[header != ""]
    repeated = named[named.duplicated()].unique()
    if len(repeated):
        raise RepeatedHeaderError(f"Repeated CSV columns {repeated.tolist()} in {path}")
    return pd.read_csv(path, encoding=encoding)
