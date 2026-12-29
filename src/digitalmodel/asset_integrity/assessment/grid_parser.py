"""Grid parser for FFS wall thickness inspection data.

Normalises any supported input format to a 2-D pandas DataFrame where:
  rows  = longitudinal (axial) stations
  cols  = circumferential stations
  values = absolute wall thickness in inches (internal unit system)

Supported inputs:
  - pandas DataFrame (direct or C-scan percentage format)
  - CSV file-like object
  - NumPy 2-D array
  - XLSX handled externally via the existing ExcelRead helper; pass result here

API 579-1 Part 4 / Part 5 assessments expect absolute thickness in inches.
All unit conversion is performed here so downstream modules stay unit-agnostic.
"""

from __future__ import annotations

import csv
from io import StringIO
from itertools import pairwise
from numbers import Integral
from typing import IO, Optional, Union

import numpy as np
import pandas as pd
from pandas.io.common import get_handle

from digitalmodel.common.validate import (
    finite_values,
    non_negative,
    non_negative_values,
    positive,
)

# Conversion constant — 1 inch = 25.4 mm
_MM_PER_INCH = 25.4
_SUPPORTED_UNITS = {"in", "inch", "inches", "mm", "millimeter", "millimeters"}

# DataFrame ``attrs`` key recording where the axial row labels came from (#3851).
# ``"generated"`` marks labels the parser created (NumPy array, CSV without an
# index column); ``"supplied"`` marks a coordinate column read from the source.
# Absent means a caller-built DataFrame, judged from its index alone.
AXIAL_COORDINATES_ATTR = "ffs_axial_coordinates"
GENERATED_COORDINATES = "generated"
SUPPLIED_COORDINATES = "supplied"


def is_default_unit_range(index: pd.Index) -> bool:
    """True for ``RangeIndex(0, n, 1)``: indistinguishable from generated labels."""
    return (isinstance(index, pd.RangeIndex) and index.start == 0
            and index.step == 1)


def _grid_csv(source: Union[str, IO], skip_rows: int, skip_footer: int) -> StringIO:
    """Read a UTF-8 path or stream with nonnegative integer skips checked by from_csv."""
    grid = StringIO(newline="")
    pending = 0
    with get_handle(source, "r", compression="infer", encoding="utf-8-sig") as handles:
        # Text streams can retain a BOM and treat bare CR as part of a line.
        # Recognize all three line endings before skipping rows or counting gaps.
        lines = StringIO(handles.handle.read(), newline="")
        if skip_footer:
            lines = lines.readlines()[:-int(skip_footer)]
        for number, line in enumerate(lines):
            if number < skip_rows:
                continue
            if not grid.tell():
                line = line.removeprefix("\ufeff")
            # An explicit empty station (e.g. ",") is a record even at an edge.
            if not line.strip():
                pending += 1
                continue
            if pending and grid.tell():
                # A lone LF would join a preceding CR and erase one station.
                grid.write("\r\n" * pending)
            pending = 0
            grid.write(line)
    grid.seek(0)
    return grid


class GridParser:
    """Static helpers for normalising wall-thickness grid data."""

    @staticmethod
    def from_dataframe(
        df: pd.DataFrame,
        *,
        data_correction_factor: float = 1.0,
        input_units: str = "in",
        drop_all_nan_rows: bool = False,
    ) -> pd.DataFrame:
        """Normalise a DataFrame to absolute wall thickness in inches.

        Args:
            df: Source DataFrame.  Values may be absolute thickness (inches or
                mm) or C-scan percentages when data_correction_factor != 1.0.
            data_correction_factor: Positive multiplier. For a 0.833 in wall
                represented by 100, use 0.833 / 100.
            input_units: ``'in'`` / ``'inch'`` / ``'inches'`` (default) or
                ``'mm'`` / ``'millimeter'`` / ``'millimeters'``.  Applied
                *after* data_correction_factor.
            drop_all_nan_rows: When True, rows that are entirely NaN are
                removed.

        Returns:
            DataFrame of absolute wall thickness in inches.

        Raises:
            ValueError: If the grid, correction, units or readings are
                invalid (#3279 A03). A zero reading is a
                through-wall measurement and is retained.  NaN marks an
                unmeasured cell; it is preserved, never treated as sound wall.
        """
        if not isinstance(input_units, str):
            raise ValueError("input_units must be a unit name")
        if not isinstance(drop_all_nan_rows, (bool, np.bool_)):
            raise ValueError("drop_all_nan_rows must be boolean")
        try:
            data_correction_factor = positive("data_correction_factor", data_correction_factor)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

        normalised_units = input_units.lower().strip()
        if normalised_units not in _SUPPORTED_UNITS:
            raise ValueError(
                f"input_units '{input_units}' is not supported.  "
                f"Use one of: {sorted(_SUPPORTED_UNITS)}"
            )

        values = GridParser._values(df)
        result = pd.DataFrame(values.copy(), index=df.index, columns=df.columns)
        result.attrs = df.attrs

        # Apply vendor data correction factor (e.g. C-scan %)
        if data_correction_factor != 1.0:
            result = result * data_correction_factor

        # Unit conversion
        if normalised_units in {"mm", "millimeter", "millimeters"}:
            result = result / _MM_PER_INCH

        if drop_all_nan_rows:
            result = result.dropna(how="all")
            if result.empty:
                raise ValueError("drop_all_nan_rows removed every row")

        # Carry the axial-coordinate origin through normalisation, so a
        # generated label is never re-read as a supplied coordinate (#3851).
        origin = df.attrs.get(AXIAL_COORDINATES_ATTR)
        if drop_all_nan_rows and GridParser.axial_labels_generated(df):
            origin = GENERATED_COORDINATES
        if origin is not None:
            result.attrs[AXIAL_COORDINATES_ATTR] = origin

        GridParser.validate_readings(result, require_measured=False)
        return result

    @staticmethod
    def axial_coordinate_origin(df: pd.DataFrame) -> Optional[str]:
        """Return ``"generated"``, ``"supplied"`` or None (caller-built frame)."""
        return df.attrs.get(AXIAL_COORDINATES_ATTR)

    @staticmethod
    def axial_labels_generated(df: pd.DataFrame) -> bool:
        """True when the row labels carry no physical axial coordinate (#3851).

        Labels the parser generated (NumPy array, YAML list, CSV without an
        index column) are counts, not coordinates.  A caller-built frame with
        a default ``RangeIndex(0, n, 1)`` is indistinguishable from them and
        is treated the same way; a real 1 in pitch must be passed as
        ``row_spacing_in=1.0``.  A supplied coordinate column is never
        generated, whatever its values.
        """
        origin = df.attrs.get(AXIAL_COORDINATES_ATTR)
        if origin == GENERATED_COORDINATES:
            return True
        return origin != SUPPLIED_COORDINATES and is_default_unit_range(df.index)

    @staticmethod
    def _values(df: pd.DataFrame) -> np.ndarray:
        """Return the grid as floats, NaN marking each unmeasured cell.

        Accepted domain: a nonempty DataFrame whose columns are integer,
        unsigned, float (NumPy or pandas nullable) or object dtype.  A cell
        is unmeasured when it is None, a float NaN or ``pd.NA``.  Every other
        cell must be a finite real number or complete ASCII decimal text
        without underscores or NULs. Boolean, complex, datetime, timedelta
        (including ``NaT``), period and masked cells are refused.
        """
        if not isinstance(df, pd.DataFrame) or df.empty:
            raise ValueError("df must be a nonempty DataFrame")
        for column, dtype in df.dtypes.items():
            if dtype.kind not in "iufO":
                raise ValueError(
                    f"Thickness grid readings must be real numbers; column {column!r} is {dtype}"
                )
        cells = df.to_numpy(dtype=object)
        missing = np.fromiter(
            (cell is None or cell is pd.NA
             or (isinstance(cell, (float, np.floating)) and np.isnan(cell))
             for cell in cells.flat),
            dtype=bool, count=cells.size,
        ).reshape(cells.shape)
        readings = cells[~missing]
        for i, cell in enumerate(readings):
            if isinstance(cell, str):  # np.str_ subclasses str.
                if "\x00" in cell:
                    raise ValueError("Thickness grid readings must not contain NUL characters")
                # float also accepts grouped and non-ASCII digits that pandas refused.
                if "_" in cell or not cell.isascii():
                    raise ValueError("Thickness grid readings must use plain ASCII digits")
                try:
                    # pandas can drop fractional digits after many leading zeros.
                    readings[i] = float(cell)
                except (TypeError, ValueError) as exc:
                    raise ValueError(
                        f"Thickness grid readings must be real numbers, got {cell!r}"
                    ) from exc
        values = np.full(cells.shape, np.nan)
        if readings.size:
            values[~missing] = finite_values("Thickness grid readings", readings)
        return values

    @staticmethod
    def validate_readings(df: pd.DataFrame, *, require_measured: bool = True) -> int:
        """Reject a grid whose measured readings are not finite and nonnegative.

        NaN cells are unmeasured and are allowed (their count is reported by
        :meth:`unmeasured_count`); infinite or negative readings, and (when
        ``require_measured``) a grid without any measured cell, raise
        ``ValueError`` (#3279 A03).  Zero is
        a through-wall reading, not missing data.

        Returns:
            The number of measured (non-NaN) cells.
        """
        readings = GridParser._measured(df)
        if require_measured and not readings.size:
            raise ValueError("The thickness grid has no measured cell.")
        return int(readings.size)

    @staticmethod
    def _measured(df: pd.DataFrame) -> np.ndarray:
        """Return the finite, nonnegative readings of a grid accepted by ``_values``."""
        values = GridParser._values(df)
        return non_negative_values("Thickness grid readings", values[~np.isnan(values)])

    @staticmethod
    def unmeasured_count(df: pd.DataFrame) -> int:
        """Number of NaN (unmeasured) cells in the grid."""
        return int(np.isnan(GridParser._values(df)).sum())

    @staticmethod
    def from_csv(
        source: Union[str, IO],
        *,
        header: int | list[int] | tuple[int, ...] | None = None,
        data_correction_factor: float = 1.0,
        input_units: str = "in",
        skip_rows: int = 0,
        skip_footer: int = 0,
        index_col: Optional[int] = None,
    ) -> pd.DataFrame:
        """Parse a CSV file or file-like object into a wall-thickness DataFrame.

        A leading UTF-8 BOM is optional. CR, LF and CRLF delimit lines.
        Blank lines surrounding the CSV are padding. Interior blank lines
        represent unmeasured stations, as do explicit empty fields anywhere.
        Retained CSV records must be free of NUL characters and yield a
        nonempty grid of finite, nonnegative readings or missing cells.
        Counts and positions must be nonnegative Python or NumPy integers.
        Selected header rows must exist and have the same width. Short
        stations have unmeasured trailing fields. Extra fields are rejected.

        Args:
            source: File path string or file-like object.
            header: A row position, a nonempty list or tuple of strictly
                increasing positions, or None for a grid without column names.
            data_correction_factor: Finite, positive multiplier.
            input_units: Inch or millimeter unit name as in :meth:`from_dataframe`.
            skip_rows: Number of leading data rows to skip.
            skip_footer: Number of trailing data rows to skip.
            index_col: Position of the supplied axial coordinates (inches),
                or None for generated labels (#3851). Every record after
                the header is a station, even when only its label is present.

        Returns:
            Normalised DataFrame in inches.
        """
        headers = []
        if header is not None:
            headers = list(header) if isinstance(header, (list, tuple)) else [header]
            if not headers:
                raise ValueError("header must contain at least one row position")
        for key, positions in (
            ("skip_rows", [skip_rows]), ("skip_footer", [skip_footer]),
            ("index_col", [] if index_col is None else [index_col]), ("header", headers),
        ):
            for position in positions:
                if not isinstance(position, Integral):
                    raise ValueError(f"{key} must be a nonnegative integer")
                try:
                    non_negative(key, position)
                except TypeError as exc:
                    raise ValueError(str(exc)) from exc
        headers = [int(position) for position in headers]
        if any(left >= right for left, right in pairwise(headers)):
            raise ValueError("header positions must be strictly increasing")

        stream = _grid_csv(source, skip_rows, skip_footer)
        # The CSV reader can discard a suffix before _values sees the cell.
        if "\x00" in stream.getvalue():
            raise ValueError("Thickness grid readings must not contain NUL characters")
        # Pass only the selected labels and full-width stations to pandas.
        # A short first station can otherwise truncate every later station.
        if headers:
            rectangular = StringIO()
            writer = csv.writer(rectangular)
            records = csv.reader(stream, strict=True)
            try:
                for number, row in enumerate(records):
                    if number not in headers:
                        continue
                    if number == headers[0]:
                        width = len(row)
                    if not width or len(row) != width:
                        raise ValueError("CSV header rows must have the same nonzero width")
                    writer.writerow(row)
                    if number == headers[-1]:
                        break
                else:
                    raise ValueError("header is outside the CSV records")
                for row in records:
                    if len(row) > width:
                        raise ValueError("CSV station has more fields than the header")
                    writer.writerow(row + [""] * (width - len(row)))
            except csv.Error as exc:
                raise ValueError(f"Invalid CSV record: {exc}") from exc
            rectangular.seek(0)
            stream = rectangular
            headers = list(range(len(headers)))

        # With a multirow header, read_csv(index_col=...) can consume an
        # unmeasured first station as an index-name row. Read all fields first.
        df = pd.read_csv(
            stream, header=headers or None, skip_blank_lines=False, float_precision="round_trip"
        )
        # pandas can silently consume the first reading as an implicit index.
        if not is_default_unit_range(df.index):
            raise ValueError("CSV header does not match the number of readings")
        if index_col is not None:
            if index_col >= len(df.columns):
                raise ValueError("index_col is outside the CSV columns")
            df = df.set_index(df.columns[index_col])
        df.attrs[AXIAL_COORDINATES_ATTR] = (
            GENERATED_COORDINATES if index_col is None else SUPPLIED_COORDINATES
        )
        return GridParser.from_dataframe(
            df,
            data_correction_factor=data_correction_factor,
            input_units=input_units,
        )

    @staticmethod
    def from_numpy(
        array: np.ndarray,
        *,
        data_correction_factor: float = 1.0,
        input_units: str = "in",
    ) -> pd.DataFrame:
        """Convert a 2-D NumPy array to a wall-thickness DataFrame.

        Args:
            array: Nonempty 2-D array without masked entries. Measured cells
                must be finite, nonnegative reals or numeric text as in
                ``_values``. None, float NaN and ``pd.NA`` are unmeasured.
            data_correction_factor: Passed to :meth:`from_dataframe`.
            input_units: Passed to :meth:`from_dataframe`.

        Returns:
            Normalised DataFrame in inches.  Its row labels are recorded as
            generated: an array carries no axial coordinates (#3851).

        Raises:
            ValueError: If array is not 2-D.
        """
        if not isinstance(array, np.ndarray):
            raise ValueError("array must be a 2-D NumPy array")
        # pd.DataFrame turns a masked entry into NaN, an unmeasured cell.
        if np.ma.isMaskedArray(array) and np.ma.getmask(array).any():
            raise ValueError("array must not hold masked entries")
        if array.ndim != 2:
            raise ValueError(
                f"Expected a 2-D array; got ndim={array.ndim}.  "
                "Reshape the array before calling from_numpy()."
            )
        # pandas raises TypeError for a unitless datetime64 or timedelta64 NaT.
        if array.dtype.kind in "mM":
            raise ValueError(f"Thickness grid readings must be real numbers, got {array.dtype}")
        df = pd.DataFrame(array)
        df.attrs[AXIAL_COORDINATES_ATTR] = GENERATED_COORDINATES
        return GridParser.from_dataframe(
            df,
            data_correction_factor=data_correction_factor,
            input_units=input_units,
        )

    # ------------------------------------------------------------------
    # Summary statistics
    # ------------------------------------------------------------------

    @staticmethod
    def min_thickness(df: pd.DataFrame) -> float:
        """Return the minimum (non-NaN) thickness value in the grid (inches)."""
        measured = GridParser._measured(df)
        return float(measured.min()) if measured.size else float("nan")

    @staticmethod
    def max_thickness(df: pd.DataFrame) -> float:
        """Return the maximum (non-NaN) thickness value in the grid (inches)."""
        measured = GridParser._measured(df)
        return float(measured.max()) if measured.size else float("nan")

    @staticmethod
    def mean_thickness(df: pd.DataFrame) -> float:
        """Return the area-averaged mean over the measured cells (inches).

        Each measured cell has equal weight; a mean of column means is biased
        when columns hold unequal NaN counts (#3279 A04).
        """
        measured = GridParser._measured(df)
        return float(measured.mean()) if measured.size else float("nan")
