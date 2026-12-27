#!/usr/bin/env python3
"""Register NDBC hourly extracts in a standalone wave_scatter catalogue.

Run from the checkout with project dependencies. Supply a nonempty YAML
'series' list as in the example. Quote publisher IDs, dates and inclusive
UTC hours. CSV paths are repository-relative outputs of
scripts/data/ndbc_stdmet_wave_hourly.py (direction_csv uses --mwd).
Give explicit hs_edges_m, tp_edges_s and not_established for each row.
Omit direction_csv when no direction table is supported.

Example:
  python scripts/reusable/register_ndbc_scatter_series.py examples/data_systems/ndbc/buoy_series.yml --out build/ndbc
  python -m pytest build/ndbc/test_scatter.py

Use load_wave_scatter(directory) on the output, or import RECORD_BUILDERS
from its builders.py to rebuild rows. Use a new directory for changed inputs.
"""

from __future__ import annotations

import argparse
import csv
import gzip
import json
import re
import sys
from datetime import datetime, timedelta, timezone
from pathlib import Path
from pprint import pformat

import yaml
from jsonschema import ValidationError

if __name__ == "__main__":
    sys.dont_write_bytecode = True
    root = Path(__file__).resolve().parents[2]
    sys.path[:0] = [str(root), str(root / "src")]

from digitalmodel.common import validate
from digitalmodel.data_systems import wave_scatter as scatter
from digitalmodel.data_systems.engineering_databases import (
    _citation_address,
    _finite,
    _UniqueSafeLoader,
    _validate,
)
from scripts.data import ndbc_stdmet_wave_hourly as extractor

ROOT = Path(__file__).resolve().parents[2]
ROW_FIELDS = (
    "id",
    "station",
    "citation_id",
    "hs_edges_m",
    "tp_edges_s",
    "not_established",
)
HOUR = timedelta(hours=1)


def read_series(path: Path, schema: dict) -> list[dict]:
    """Use the catalogue's field definitions and reject unknown or duplicate keys."""
    config = yaml.load(path.read_text(encoding="utf-8"), Loader=_UniqueSafeLoader)
    if not isinstance(config, dict) or config.keys() != {"series"}:
        raise ValueError("expected a mapping with a series list")
    series = config["series"]
    if not isinstance(series, list) or not series:
        raise ValueError("series must be a nonempty list")
    props = schema["properties"]["records"]["items"]["properties"]
    fields = {k: props[k] for k in ROW_FIELDS}
    fields["citation"] = schema["$defs"]["citation"]
    for key in ("start_utc", "end_utc", "hourly_csv", "direction_csv"):
        fields[key] = {"type": "string", "minLength": 1}
    _validate(
        {
            "$defs": schema["$defs"],
            "type": "array",
            "items": {
                "type": "object",
                "properties": fields,
                "required": [k for k in fields if k != "direction_csv"],
                "additionalProperties": False,
            },
        },
        series,
    )
    _finite(series)
    ids, citations = set(), {}
    for spec in series:
        if spec["id"] in ids:
            raise ValueError(f"duplicate row id {spec['id']}")
        ids.add(spec["id"])
        if not spec["station"]["publisher_id"].strip():
            raise ValueError("blank publisher_id")
        if any(not note.strip() for note in spec["not_established"]):
            raise ValueError("blank not_established limitation")
        cite = spec["citation"]
        _citation_address(cite["url"])
        if citations.setdefault(spec["citation_id"], cite) != cite:
            raise ValueError(f"conflicting citation {spec['citation_id']}")
    return series


def _hour(value: str) -> datetime:
    stamp = datetime.strptime(value, extractor.FORMAT).replace(tzinfo=timezone.utc)
    if stamp.minute or stamp.second or stamp.strftime(extractor.FORMAT) != value:
        raise ValueError(f"expected a whole UTC hour, got {value!r}")
    return stamp


# Plain ASCII decimal text as write_csv's ``:g`` gives it. float() alone would
# also take "nan", "inf", "1_0", " 6" and non-ASCII digits.
_DECIMAL = re.compile(r"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?", re.ASCII)


def _observation(name: str, text: str) -> float:
    """Accepted domain of one nonempty extract cell, matching the extractor.

    Hs (hs_m, wvht_m): finite, 0 <= Hs < 99 m (99 is NDBC's missing marker).
    Tp (tp_s, dpd_s): finite, 0 < Tp < 99 s; a nonpositive DPD holds no wave
    period (ndbc_stdmet_wave_hourly.parse drops it).
    MWD (mwd_deg): finite, 0 to 360 degrees inclusive (999 is missing).
    Anything but plain decimal text is refused.
    """
    if not _DECIMAL.fullmatch(text):
        raise ValueError(f"{name} must be plain decimal text")
    value = float(text)
    if name == "mwd_deg":
        return validate.in_range(name, value, 0.0, 360.0)
    if name in ("tp_s", "dpd_s"):
        number = validate.positive(name, value)
    else:
        number = validate.non_negative(name, value)
    return validate.in_range(name, number, 0.0, extractor.MISSING, high_inclusive=False)


def _extract(spec: dict, key: str) -> list[dict]:
    """Check the extractor's complete grid, including explicitly empty hours."""
    relative = Path(spec[key])
    path = (ROOT / relative).resolve()
    if (
        relative.is_absolute()
        or ".." in relative.parts
        or not path.is_relative_to(ROOT)
    ):
        raise ValueError(f"{key} must stay within the repository")
    if not path.is_file():
        raise ValueError(f"missing {key} file {relative}")
    direction = key == "direction_csv"
    headers = (
        [["time_utc", "mwd_deg"]]
        if direction
        else [["time_utc", "hs_m", "tp_s"], ["time_utc", "wvht_m", "dpd_s"]]
    )
    start, end = _hour(spec["start_utc"]), _hour(spec["end_utc"])
    if end < start:
        raise ValueError("end_utc precedes start_utc")
    # DictReader alone silently accepts truncated and extra fields.
    opener = gzip.open if not direction and path.suffix == ".gz" else open
    with opener(path, "rt", encoding="utf-8", newline="") as handle:
        reader = csv.reader(handle, strict=True)
        header = next(reader, None)
        if header not in headers:
            raise ValueError(f"invalid {key} header in {relative}")
        count = 0
        for count, line in enumerate(reader, 1):
            expected = start + (count - 1) * HOUR
            if len(line) != len(header) or line[0] != expected.strftime(
                extractor.FORMAT
            ):
                raise ValueError(
                    f"{relative} line {count + 1}: expected {header} at {expected}"
                )
            if not direction and bool(line[1]) != bool(line[2]):
                raise ValueError(f"{relative} line {count + 1}: unpaired Hs/Tp")
            for name, value in zip(header[1:], line[1:]):
                if not value:
                    continue
                try:
                    _observation(name, value)
                except (TypeError, ValueError) as exc:
                    raise ValueError(
                        f"{relative} line {count + 1}: invalid observation {value!r}"
                        f" ({exc})"
                    ) from exc
        if count != (end - start) // HOUR + 1:
            raise ValueError(
                f"{relative} does not span the declared observation period"
            )
    return (
        scatter.read_hourly_direction(path) if direction else scatter.read_hourly(path)
    )


def build_record(spec: dict) -> dict:
    """Build one catalogue row without filling gaps or widening approved bins."""
    rows = _extract(spec, "hourly_csv")
    valid = [r for r in rows if r["hs_m"] is not None]
    if not valid:
        raise ValueError("no valid Hs/Tp hours")
    hs, tp = spec["hs_edges_m"], spec["tp_edges_s"]
    row = {
        **{k: spec[k] for k in ROW_FIELDS},
        "status": "cited",
        "period_basis": "dominant_wave_period_dpd",
        "record": scatter.record_summary(rows),
        "counts": scatter.count_scatter(
            [r["hs_m"] for r in valid], [r["tp_s"] for r in valid], hs, tp
        ),
        "wave_direction": None,
    }
    if "direction_csv" in spec:
        directions = _extract(spec, "direction_csv")
        paired = [
            (r, d["mwd_deg"])
            for r, d in zip(rows, directions, strict=True)
            if d["mwd_deg"] is not None
        ]
        if any(r["hs_m"] is None for r, _ in paired):
            raise ValueError("MWD without Hs and Tp")
        if not paired:
            raise ValueError("no MWD observations, omit direction_csv for no table")
        # The distribution wrappers fix Hs to HS_EDGES_M. Use the underlying
        # catalogue counters so both tables respect the supplied edges.
        width = scatter.DIRECTION_SECTOR_WIDTH_DEG
        angles = [deg for _, deg in paired]
        common = {
            "sector_width_deg": width,
            "sector_centres_deg": [i * width for i in range(round(360 / width))],
            "valid_hours": len(paired),
            "missing_direction_hours": len(valid) - len(paired),
        }
        row["wave_direction"] = {
            **common,
            "basis": "mean_wave_direction_mwd_from_true_north",
            "hs_edges_m": hs,
            "counts": scatter.count_direction_table(
                [r["hs_m"] for r, _ in paired], angles, hs
            ),
        }
        row["wave_direction_tp"] = {
            **common,
            "basis": "dominant_period_dpd_by_mwd_from_true_north",
            "tp_edges_s": tp,
            "counts": scatter.count_tp_direction_table(
                [r["tp_s"] for r, _ in paired], angles, tp
            ),
        }
    scatter._check_row(row)
    return row


_BUILDERS = '''"""Generated NDBC registrations. Run from the repository root."""
from functools import partial

from scripts.reusable.register_ndbc_scatter_series import build_record

SERIES = {series}
RECORD_BUILDERS = tuple(partial(build_record, spec) for spec in SERIES)
'''

_TESTS = '''"""Check every registered row against the raw hourly extracts."""
import csv
import gzip
import runpy
from datetime import datetime, timedelta
from itertools import groupby
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.wave_scatter import load_wave_scatter
from scripts.reusable.register_ndbc_scatter_series import ROOT

HERE = Path(__file__).resolve().parent
REGISTRY = runpy.run_path(str(HERE / "builders.py"))
SERIES = REGISTRY["SERIES"]
ROWS = load_wave_scatter(HERE)


def read_csv(name):
    opener = gzip.open if name.endswith(".gz") else open
    with opener(ROOT / name, "rt", newline="", encoding="utf-8") as handle:
        rows = csv.reader(handle)
        next(rows)
        return list(rows)


def test_registered_builders():
    assert len(ROWS) == len(SERIES)
    for spec, build, row in zip(SERIES, REGISTRY["RECORD_BUILDERS"], ROWS, strict=True):
        assert row == {**build(), "citation": spec["citation"]}


@pytest.mark.parametrize("spec,row", zip(SERIES, ROWS), ids=[s["id"] for s in SERIES])
def test_histograms_and_coverage(spec, row):
    raw = read_csv(spec["hourly_csv"])
    start = datetime.fromisoformat(spec["start_utc"])
    end = datetime.fromisoformat(spec["end_utc"])
    hours = (end - start) // timedelta(hours=1) + 1
    assert len(raw) == hours
    for i, (stamp, hs, tp) in enumerate(raw):
        assert datetime.fromisoformat(stamp) == start + timedelta(hours=i)
        assert bool(hs) == bool(tp)
    present = [bool(h and t) for _, h, t in raw]
    gaps = [len(list(run)) for ok, run in groupby(present) if not ok]
    assert row["record"] == {
        "start_utc": spec["start_utc"], "end_utc": spec["end_utc"],
        "record_hours": hours, "valid_hours": sum(present),
        "missing_hours": hours - sum(present), "gap_count": len(gaps),
        "longest_gap_hours": max(gaps, default=0),
    }
    hs, tp = np.array([(float(h), float(t)) for _, h, t in raw if h and t]).T
    bins = [spec["hs_edges_m"], spec["tp_edges_s"]]
    assert hs.min() >= 0 and tp.min() > 0
    assert hs.max() < bins[0][-1] and tp.max() < bins[1][-1]
    expected = np.histogram2d(hs, tp, bins=bins)[0]
    assert expected.sum() == sum(present)
    np.testing.assert_array_equal(expected, row["counts"])
    if "direction_csv" not in spec:
        assert row["wave_direction"] is None and "wave_direction_tp" not in row
        return
    mwd = read_csv(spec["direction_csv"])
    assert [r[0] for r in raw] == [d[0] for d in mwd]
    assert all(ok or not d for ok, (_, d) in zip(present, mwd))
    triples = [(float(h), float(t), float(d)) for (_, h, t), (_, d) in zip(raw, mwd) if d]
    h, t, deg = np.array(triples).T
    for key, values, edges in zip(("wave_direction", "wave_direction_tp"), (h, t), bins):
        table = row[key]
        width = table["sector_width_deg"]
        centres = np.arange(0, 360, width)
        np.testing.assert_array_equal(centres, table["sector_centres_deg"])
        sectors = np.append(centres, 360)
        counts = np.histogram2d(values, (deg + width / 2) % 360, bins=[edges, sectors])[0]
        np.testing.assert_array_equal(counts, table["counts"])
        assert counts.sum() == table["valid_hours"] == len(triples)
        assert table["missing_direction_hours"] == sum(present) - len(triples)
'''


def generate(path: Path, out: Path, dry: bool) -> None:
    schema_text = (scatter.DEFAULT_CATALOGUE / "schema.json").read_text(
        encoding="utf-8"
    )
    schema = json.loads(schema_text)
    series = read_series(path, schema)
    rows = []
    for spec in series:
        try:
            rows.append(build_record(spec))
        except (ValueError, OSError, EOFError, csv.Error) as exc:
            raise ValueError(f"{spec['id']}: {exc}") from exc
    data = {k: v["const"] for k, v in schema["properties"].items() if "const" in v}
    data["records"] = rows
    sources = {
        "schema_version": data["schema_version"],
        "citation_schema": "schema.json#/$defs/citation",
        "citations": {s["citation_id"]: s["citation"] for s in series},
    }
    _validate(schema, data)
    _validate({"$defs": schema["$defs"], "$ref": "#/$defs/sources"}, sources)
    files = {
        "builders.py": _BUILDERS.format(series=pformat(series, width=96, compact=True)),
        "schema.json": schema_text,
        "data.json": json.dumps(data, indent=1, allow_nan=False) + "\n",
        "sources.yml": yaml.safe_dump(sources, sort_keys=False),
        "test_scatter.py": _TESTS,
    }
    if (
        out.is_symlink()
        or (out.exists() and not out.is_dir())
        or out.resolve().is_relative_to(scatter.DEFAULT_CATALOGUE.resolve())
    ):
        raise ValueError("choose a separate output directory")
    # Preflight the whole bundle before creating anything. Never replace edits.
    pending = []
    for name, content in files.items():
        target = out / name
        if target.is_symlink() or (
            target.exists()
            and (not target.is_file() or target.read_bytes() != content.encode("utf-8"))
        ):
            raise ValueError(f"refusing to overwrite {target}")
        if not target.exists():
            pending.append(target)
    if not dry and pending:
        out.mkdir(parents=True, exist_ok=True)
        for target in pending:
            with target.open("x", encoding="utf-8", newline="\n") as handle:
                handle.write(files[target.name])
    for row in rows:
        table = row["wave_direction"]
        mwd = f"{table['valid_hours']} MWD hours" if table else "no direction table"
        print(f"{row['id']}: {row['record']['valid_hours']} valid hours, {mwd}")
    action = "would create" if dry else "created"
    print(f"{out}: {action} {len(pending)} files")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("buoy_series", type=Path, help="YAML series definitions")
    parser.add_argument(
        "--out", type=Path, required=True, help="standalone catalogue directory"
    )
    parser.add_argument(
        "--dry", action="store_true", help="compute and validate without writing"
    )
    args = parser.parse_args(argv)
    try:
        generate(args.buoy_series, args.out, args.dry)
    except ValidationError as exc:
        parser.error(f"{exc.json_path}: {exc.message}")
    except (
        OSError,
        ValueError,
        TypeError,
        OverflowError,
        RecursionError,
        csv.Error,
        yaml.YAMLError,
    ) as exc:
        parser.error(str(exc))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
