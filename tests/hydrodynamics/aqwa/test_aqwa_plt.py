"""Synthetic binary PLT fixtures for layout, selectors and malformed records.

All sample values are invented; no solver output or vendor files are used.
"""

from pathlib import Path
from struct import pack

import numpy as np
import pandas as pd
import pytest

from digitalmodel.hydrodynamics.aqwa import read_plt, write_plt
from digitalmodel.hydrodynamics.aqwa.aqwa_reader import AqwaReader


def _record(payload: bytes) -> bytes:
    return pack(f"<I{len(payload)}sI", len(payload), payload, len(payload))


def _group(count: int, label: str) -> bytes:
    return _record(pack("<I40s", count, label.encode().ljust(40)))


def _unit_words(unit: str, padding: bytes = b"   ") -> bytes:
    return b"".join(char.encode() + padding for char in unit.ljust(20))


def _leaf(label: str, unit: str, values: bytes, flag: int = 0) -> bytes:
    words = _unit_words(unit)
    return _record(pack("<I40s80s", flag, label.encode().ljust(40), words)) + values


def _plot(tree: bytes, roots: int = 1) -> bytes:
    return _record(pack("<I80s", roots, b"AQWA test".ljust(80))) + tree


_ZERO = _record(pack("<3f", 0, 0, 0))


def _time_history() -> bytes:
    return (
        _group(1, "Motion Analysis Time History -")
        + _group(3, "Time(seconds)")
        + _record(pack("<3f", 0, 1, 2))
        + _group(1, "Structure Number 1")
        + _group(3, "POSITION OF COG")
        + _leaf("in X direction", "METRES", _ZERO)
        + _leaf("in Y direction", "METRES", _ZERO)
        + _leaf(
            "in Z direction",
            "METRES",
            _record(pack("<3f", -1, -1.5, -2)),
        )
    )


def _rao() -> bytes:
    # Synthetic siblings exercise the pitch selector at (1, 5, 1, 5).
    tree = (
        _group(5, "STRUCTURE 1 PARAMETERS VERSUS FREQUENCY")
        + _group(3, "FREQUENCY(RADIANS/SEC)")
        + _record(pack("<3f", 1, 1.5, 2))
    )
    for direction in range(1, 6):
        tree += _group(1, f"-DIRECTION NUMBER {direction}")
        tree += _group(5, "FREE FLOATING RAOS -")
        for name in ("SURGE(X)", "SWAY(Y)", "HEAVE(Z)"):
            tree += _leaf(name, "DIMNSNLESS", _ZERO)
        tree += _leaf("ROLL(X)", "DEGREES/M", _ZERO)
        pitch = _record(pack("<3f", 0.5, 1, 1.5))
        tree += _leaf("PITCH(Y)", "DEGREES/M", pitch if direction == 5 else _ZERO)
    return tree


def test_cog_z(tmp_path: Path) -> None:
    """Select vertical position from an invented time history."""
    path = tmp_path / "time.PLT"
    path.write_bytes(_plot(_time_history()))
    curves = AqwaReader.read_plt(path)
    assert len(curves) == 3
    z = curves[1, 1, 1, 3]
    assert list(z) == ["time", "value"]
    assert z.attrs["labels"] == (
        "Motion Analysis Time History -",
        "Structure Number 1",
        "POSITION OF COG",
        "in Z direction",
    )
    assert (z.attrs["x_unit"], z.attrs["y_unit"]) == ("seconds", "METRES")
    np.testing.assert_allclose(z["time"], [0, 1, 2])
    np.testing.assert_allclose(z["value"], [-1, -1.5, -2])


def test_pitch_rao(tmp_path: Path) -> None:
    """Select pitch at direction index 5 from invented RAO curves."""
    path = tmp_path / "frequency.plt"
    path.write_bytes(_plot(_rao()))
    key = (1, 5, 1, 5)
    curves = read_plt(str(path), selectors=[key])
    assert list(curves) == [key]
    pitch = curves[key]
    assert list(pitch) == ["frequency", "value"]
    assert pitch.attrs["labels"][1:] == (
        "-DIRECTION NUMBER 5",
        "FREE FLOATING RAOS -",
        "PITCH(Y)",
    )
    assert (pitch.attrs["x_unit"], pitch.attrs["y_unit"]) == (
        "RADIANS/SEC",
        "DEGREES/M",
    )
    np.testing.assert_allclose(pitch.frequency, [1, 1.5, 2])
    np.testing.assert_allclose(pitch.value, [0.5, 1, 1.5])
    with pytest.raises(KeyError, match="Missing PLT selectors"):
        read_plt(path, selectors=[(1, 6, 1, 5)])


def test_round_trip_distinct_axes_and_repeated_labels(tmp_path: Path) -> None:
    source, copy = tmp_path / "mixed.plt", tmp_path / "copy.plt"
    source.write_bytes(_plot(_time_history() + _rao(), roots=2))
    curves = read_plt(source)
    assert len(curves) == 28
    assert curves[2, 1, 1, 5].value.eq(0).all()
    assert curves[2, 5, 1, 5].value.gt(0).all()
    write_plt(copy, curves)
    assert copy.read_bytes() == source.read_bytes()
    curves[1, 1, 1, 3].loc[2, "value"] = -1.5
    write_plt(copy, curves)
    restored = read_plt(copy)
    for key, frame in curves.items():
        pd.testing.assert_frame_equal(restored[key], frame)
        assert restored[key].attrs == frame.attrs


def test_local_grid_and_incompatible_write(tmp_path: Path) -> None:
    path = tmp_path / "local.plt"
    local = _record(pack("<2f", 1, 2)) + _record(pack("<2f", 10, 20))
    path.write_bytes(
        _plot(
            _group(1, "Time history")
            + _group(3, "Time(seconds)")
            + _ZERO
            + _group(1, "Cable")
            + _group(2, "Tension")
            + _leaf("Top", "N", _ZERO)
            + _leaf("Bottom", "N", local, flag=201)
        )
    )
    curves = read_plt(path)
    assert curves[1, 1, 1, 2].values.tolist() == [[1, 10], [2, 20]]
    with pytest.raises(ValueError, match="shared grid"):
        write_plt(path, curves)
    assert len(read_plt(path)) == 2


def test_writer_rejects_changed_units_or_renumbering(tmp_path: Path) -> None:
    path = tmp_path / "history.plt"
    path.write_bytes(_plot(_time_history()))
    curves = read_plt(path)
    curves[1, 1, 1, 1].attrs["x_unit"] = "hours"
    with pytest.raises(ValueError, match="units"):
        write_plt(path, curves)
    del curves[1, 1, 1, 1]
    with pytest.raises(ValueError, match="contiguous"):
        write_plt(path, curves)
    assert path.read_bytes() == _plot(_time_history())


@pytest.mark.parametrize(
    "payload",
    [
        b"",
        b"Time,Heave\n0,1\n",
        _plot(_time_history())[:-1],
        _plot(_time_history())[: -len(_ZERO)],
        _plot(_time_history())[:-4] + pack("<i", 4),
        _plot(_group(1, "History") + _group(4, "Time(seconds)") + _ZERO),
    ],
    ids=["empty", "text", "truncated", "between-records", "marker", "sample-count"],
)
def test_bad_records_raise_instead_of_returning_partial_data(
    tmp_path: Path, payload: bytes
) -> None:
    path = tmp_path / "bad.plt"
    path.write_bytes(payload)
    with pytest.raises(ValueError, match="PLT record"):
        read_plt(path)


@pytest.mark.parametrize("padding", [b"\0\0\0", b" \0 "], ids=["zero", "mixed"])
def test_unit_padding_accepts_blank_and_zero_bytes(
    tmp_path: Path, padding: bytes
) -> None:
    path = tmp_path / "units.plt"
    path.write_bytes(
        _plot(_time_history()).replace(
            _unit_words("METRES"), _unit_words("METRES", padding)
        )
    )
    assert read_plt(path)[1, 1, 1, 3].attrs["y_unit"] == "METRES"


@pytest.mark.parametrize(
    "unit_field",
    [b"DEGREES/M".ljust(80), b"M!".ljust(80)],
    ids=["plain-text", "nonblank-padding"],
)
def test_unexpected_unit_padding_raises(tmp_path: Path, unit_field: bytes) -> None:
    path = tmp_path / "units.plt"
    payload = _plot(_time_history())
    # Damage an unselected curve: selection must not hide unsupported layouts.
    offset = payload.rindex(_unit_words("METRES"))
    path.write_bytes(payload[:offset] + unit_field + payload[offset + 80 :])
    with pytest.raises(ValueError, match="Unsupported PLT unit padding"):
        read_plt(path, selectors=[(1, 1, 1, 1)])


@pytest.mark.parametrize(
    "payload",
    [
        _plot(_time_history(), roots=0),
        _plot(
            _time_history().replace(
                _group(1, "Motion Analysis Time History -"),
                _group(0, "Motion Analysis Time History -"),
                1,
            )
        ),
        _plot(
            _time_history().replace(
                _group(1, "Structure Number 1"), _group(0, "Structure Number 1"), 1
            )
        ),
        _plot(
            _time_history().replace(
                _group(3, "POSITION OF COG"), _group(0, "POSITION OF COG"), 1
            )
        ),
    ],
    ids=["first-level", "second-level", "third-level", "fourth-level"],
)
def test_zero_tree_counts_raise(tmp_path: Path, payload: bytes) -> None:
    path = tmp_path / "empty-group.plt"
    path.write_bytes(payload)
    with pytest.raises(ValueError, match="Empty PLT"):
        read_plt(path)


@pytest.mark.parametrize("trailing", [b"\x01", _rao()], ids=["one-byte", "extra-plot"])
@pytest.mark.parametrize("selectors", [None, [(1, 1, 1, 3)]], ids=["all", "selected"])
def test_trailing_bytes_warn_with_count(
    tmp_path: Path, trailing: bytes, selectors: list[tuple[int, int, int, int]] | None
) -> None:
    path = tmp_path / "trailing.plt"
    path.write_bytes(_plot(_time_history()))
    expected = read_plt(path, selectors=selectors)
    path.write_bytes(path.read_bytes() + trailing)
    with pytest.warns(
        RuntimeWarning, match=rf"{len(trailing)} trailing bytes"
    ) as caught:
        actual = read_plt(path, selectors=selectors)
    assert len(caught) == 1
    assert actual.keys() == expected.keys()
    for key in expected:
        pd.testing.assert_frame_equal(actual[key], expected[key])
        assert actual[key].attrs == expected[key].attrs


def test_empty_export_preserves_plot(tmp_path):
    path = tmp_path / "history.plt"
    original = _plot(_time_history())
    path.write_bytes(original)
    curves = read_plt(path)
    with pytest.raises(ValueError, match="empty"):
        write_plt(path, {k: frame.iloc[:0] for k, frame in curves.items()})
    assert path.read_bytes() == original
