"""Offline AQWA binary plot curves, including time histories and RAOs.

Ansys Aqwa Reference Manual 2026 R1 §1.5 identifies PLT as binary.
The AqwaReader Manual 2026 R1, ch. 1, pp. 3–4 defines the four one-based
graphical selectors and illustrates COG Z and pitch RAO extraction. The
manual does not specify byte offsets. The little-endian sequential record
layout here was checked against vendor example files.

Observed layout, not documented by the manuals:
- Records have matching little-endian 32-bit byte counts before and after payloads.
- The 84-byte header payload holds the root count and an 80-byte label.
- The 44-byte group payload holds a count and a 40-byte label; the axis group
  gives the sample count before a separate float32 grid record.
- The 124-byte curve payload holds a flag, a 40-byte label and 20 unit characters
  in four-byte words, with blank or zero padding after each character.
- Curve flag 0 uses the plot grid; 100*N + 1 supplies a separate N-sample grid
  record before the values. Other flags are unsupported.
"""

from __future__ import annotations

import warnings
from collections.abc import Iterable, Iterator, Mapping
from io import BytesIO
from itertools import groupby
from pathlib import Path
from struct import Struct
from typing import BinaryIO

import numpy as np
import pandas as pd

Selector = tuple[int, int, int, int]
_INT = Struct("<i")
_FLOAT = np.dtype("<f4")


def _record(stream: BinaryIO, size: int) -> bytes:
    """Check both Fortran record markers before accepting a payload."""
    offset = stream.tell()
    marker = stream.read(4)
    if len(marker) != 4 or _INT.unpack(marker)[0] != size:
        raise ValueError(f"Expected a {size}-byte PLT record at byte {offset}")
    data = stream.read(size)
    if len(data) != size or stream.read(4) != marker:
        raise ValueError(f"Truncated or mismatched PLT record at byte {offset}")
    return data


def _heading(stream: BinaryIO, width: int = 40) -> tuple[int, str]:
    data = _record(stream, 4 + width)
    count = _INT.unpack_from(data)[0]
    if count < 0:
        raise ValueError("Negative PLT count")
    if count == 0:
        raise ValueError("Empty PLT count")
    return count, data[4:].decode("latin-1").rstrip(" ")


def _groups(stream: BinaryIO, count: int) -> Iterator[tuple[int, str, int]]:
    for index in range(1, count + 1):
        children, label = _heading(stream)
        yield index, label, children


def _samples(stream: BinaryIO, count: int) -> np.ndarray:
    return np.frombuffer(_record(stream, count * _FLOAT.itemsize), dtype=_FLOAT)


def _axis(label: str) -> tuple[str, str]:
    name, _, unit = label.partition("(")
    column = name.strip().lower()
    if not column or column == "value":
        raise ValueError(f"Invalid PLT axis {label!r}")
    return column, unit.removesuffix(")")


def _curve(
    stream: BinaryIO, grid: np.ndarray
) -> tuple[str, str, np.ndarray, np.ndarray]:
    data = _record(stream, 124)
    flag = _INT.unpack_from(data)[0]
    label = data[4:44].decode("latin-1").rstrip()
    # Each character of the unit occupies a four-byte word.
    if any(byte not in (0, 32) for index, byte in enumerate(data[44:]) if index % 4):
        raise ValueError("Unsupported PLT unit padding")
    unit = data[44::4].decode("latin-1").rstrip()
    if flag:
        # AQWA-GS can supply a separate abscissa per curve (100*N + 1).
        count, kind = divmod(flag, 100)
        if kind != 1 or count <= 0:
            raise ValueError(f"Unsupported PLT curve flag {flag}")
        grid = _samples(stream, count)
    return label, unit, grid, _samples(stream, len(grid))


def _plots(
    stream: BinaryIO,
    wanted: set[Selector] | None,
) -> Iterator[tuple[Selector, pd.DataFrame]]:
    roots, header = _heading(stream, 80)
    for i, first, n_second in _groups(stream, roots):
        count, axis = _heading(stream)
        column, x_unit = _axis(axis)
        grid = _samples(stream, count)
        for j, second, n_third in _groups(stream, n_second):
            for k, third, leaves in _groups(stream, n_third):
                for n in range(1, leaves + 1):
                    key = (i, j, k, n)
                    fourth, y_unit, x, y = _curve(stream, grid)
                    if wanted is not None and key not in wanted:
                        continue
                    frame = pd.DataFrame({column: x, "value": y})
                    frame.attrs.update(
                        header=header,
                        labels=(first, second, third, fourth),
                        axis=axis,
                        x_unit=x_unit,
                        y_unit=y_unit,
                    )
                    yield key, frame


def read_plt(
    path: str | Path,
    *,
    selectors: Iterable[Selector] | None = None,
) -> dict[Selector, pd.DataFrame]:
    """Read all curves or selected (PLT1, PLT2, PLT3, PLT4) keys in file order.

    Each frame has an axis column (e.g. time, frequency, direction) and value.
    Its attrs contain the four labels, axis label, x_unit and y_unit verbatim
    (e.g. seconds, RADIANS/SEC, DEGREES/M). No scaling or phase conversion is
    applied. A direction index is not a heading in degrees. Missing selectors
    raise KeyError. Only the declared plot tree is read; a RuntimeWarning
    reports the byte count of any trailing data.
    """
    wanted = None if selectors is None else set(selectors)
    with Path(path).open("rb") as stream:
        curves = dict(_plots(stream, wanted))
        tree_end = stream.tell()
        trailing = stream.seek(0, 2) - tree_end
        if trailing:
            warnings.warn(
                f"{trailing} trailing bytes after declared PLT plot tree",
                RuntimeWarning,
                stacklevel=2,
            )
    if wanted is not None and (missing := wanted.difference(curves)):
        raise KeyError(f"Missing PLT selectors: {sorted(missing)}")
    return curves


def write_plt(path: str | Path, curves: Mapping[Selector, pd.DataFrame]) -> None:
    """Round-trip small shared-grid plots from read_plt, retaining native units.

    Requires complete, contiguous one-based groups. Values are stored as
    float32. Unreferenced records beyond the plot tree are not reproduced.
    """
    if not curves:
        raise ValueError("No PLT curves")
    output = BytesIO()

    def record(data: bytes) -> None:
        marker = _INT.pack(len(data))
        output.write(marker + data + marker)

    def field(text: str, width: int) -> bytes:
        if len(text) > width:
            raise ValueError(f"PLT field exceeds {width} characters")
        return text.ljust(width).encode("latin-1")

    def shared_axis(keys: list[Selector]) -> None:
        first = curves[keys[0]]
        axis = first.attrs["axis"]
        column, unit = _axis(axis)
        grid = first[column]
        if grid.empty:
            raise ValueError("Cannot write an empty PLT grid")
        for key in keys:
            frame = curves[key]
            if list(frame) != [column, "value"] or frame.attrs["x_unit"] != unit:
                raise ValueError(f"Columns or units inconsistent with {axis!r}")
            if frame.attrs["axis"] != axis or not grid.equals(frame[column]):
                raise ValueError("PLT writer requires a shared grid per first level")
        record(_INT.pack(len(grid)) + field(axis, 40))
        record(grid.to_numpy(dtype=_FLOAT).tobytes())

    def group(keys: list[Selector], depth: int, label: str) -> None:
        children = [
            (index, list(items))
            for index, items in groupby(keys, key=lambda key: key[depth])
        ]
        record(_INT.pack(len(children)) + field(label, 40 if depth else 80))
        if depth == 1:
            shared_axis(keys)
        for expected, (index, subset) in enumerate(children, 1):
            if index != expected:
                raise ValueError("PLT selectors must be contiguous and one-based")
            frame = curves[subset[0]]
            name = frame.attrs["labels"][depth]
            if any(curves[key].attrs["labels"][depth] != name for key in subset):
                raise ValueError("Inconsistent PLT group labels")
            if depth < 3:
                group(subset, depth + 1, name)
            else:
                unit = field(frame.attrs["y_unit"], 20)
                words = bytearray(b" " * 80)
                words[::4] = unit
                record(_INT.pack(0) + field(name, 40) + words)
                record(frame["value"].to_numpy(dtype=_FLOAT).tobytes())

    header = next(iter(curves.values())).attrs["header"]
    if any(frame.attrs["header"] != header for frame in curves.values()):
        raise ValueError("Inconsistent PLT file headers")
    group(sorted(curves), 0, header)
    Path(path).write_bytes(output.getvalue())
