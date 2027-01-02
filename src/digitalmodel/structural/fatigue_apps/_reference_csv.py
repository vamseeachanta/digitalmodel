"""Check fatigue CSV records before pandas infers column names and indices."""

import csv
from codecs import BOM_UTF8, lookup
from pathlib import Path

import pandas as pd
from pandas.io.common import get_handle


class RepeatedHeaderError(ValueError):
    """An ambiguous history must not be treated as missing."""


def read_unique_csv(path: str | Path, encoding: str = "utf-8-sig") -> pd.DataFrame:
    """Read a nonblank local CSV path with a Python text encoding.

    Each record must match the header width. Named columns must be unique
    after trimming. Blank header cells retain their positional names.
    A UTF-8 signature overrides the history encoding. Pandas infers compression
    from the filename and retains its usual data types and missing values.
    """
    if isinstance(path, str) and not path.strip():
        raise ValueError("Expected a nonblank CSV path")
    path = Path(path)
    try:
        codec = lookup(encoding)
    except LookupError as exc:
        raise ValueError(f"Unknown CSV encoding {encoding!r}") from exc
    if codec.name != "utf-8-sig":
        with get_handle(path, "rb", compression="infer", is_text=False) as source:
            if source.handle.read(len(BOM_UTF8)) == BOM_UTF8:
                encoding = "utf-8-sig"

    # Check logical records before pandas can absorb surplus fields into an
    # index or pad short rows. Reopen the path for non-seekable decompressors.
    with get_handle(path, "r", encoding=encoding, compression="infer") as source:
        # Match pandas' blank lines without skipping a quoted space field.
        lines = (line if line.strip(" \t\r\n") else "\n" for line in source.handle)
        reader = csv.reader(lines, strict=True)
        header = None
        try:
            for row in reader:
                if not row:
                    continue
                if any("\0" in cell for cell in row):
                    raise ValueError(f"{path} line {reader.line_num}: NUL in CSV record")
                if header is None:
                    header = pd.Index(cell.strip() for cell in row)
                elif len(row) != len(header):
                    raise ValueError(
                        f"{path} line {reader.line_num}: CSV header has {len(header)} fields, "
                        f"row has {len(row)}"
                    )
        except csv.Error as exc:
            raise ValueError(f"{path} line {reader.line_num}: invalid CSV record: {exc}") from exc
    if header is None:
        raise ValueError(f"{path}: missing CSV header")
    named = header[header != ""]
    repeated = named[named.duplicated()].unique()
    if len(repeated):
        raise RepeatedHeaderError(f"Repeated CSV columns {repeated.tolist()} in {path}")
    frame = pd.read_csv(path, encoding=encoding)
    if not isinstance(frame.index, pd.RangeIndex):
        raise ValueError(f"{path}: expected rows matching the CSV header")
    return frame
