"""Write the declared-layout SVG of every S-lay campaign case (#2431).

``write_campaign_schematics(campaign, output)`` reads ``case-table.yml`` in the
campaign folder, takes the ``cases`` list in its order, reads each
``models/<id>/master.yml`` with ``slay_layout_reader.read_layout`` and writes
``<id>.svg`` from ``slay_layout_svg.render_svg`` into ``output`` as UTF-8 bytes
with LF line ends. It returns the written paths in case order. Every case is
read and drawn before the first file is written, so a bad case writes nothing.
The figures show declared inputs only; no configuration is solved.

Accepted input: ``campaign`` and ``output`` are ``str`` or ``os.PathLike``
paths whose ``os.fspath`` is a non-empty ``str`` (anything else raises
``TypeError``; ``Path("")`` equals ``Path(".")`` and so means the current
folder). The case table must be a mapping whose ``cases`` is a non-empty list
of mappings, each with a unique ``id`` string of letters, digits, ``_`` or
``-`` (so an id cannot leave the output folder); otherwise ``ValueError``.

Command line::

    python -m digitalmodel.solvers.orcaflex.slay_layout_campaign \\
        --campaign docs/domains/pipeline-installation/slay-campaign \\
        --output docs/domains/pipeline-installation/slay-campaign/schematics
"""

from __future__ import annotations

import argparse
import os
import re
from pathlib import Path

import yaml

from digitalmodel.solvers.orcaflex.slay_layout_reader import read_layout
from digitalmodel.solvers.orcaflex.slay_layout_svg import render_svg

_ID = re.compile(r"[A-Za-z0-9][A-Za-z0-9_-]*")


def _path(name: str, value: object) -> Path:
    if isinstance(value, bytes) or not isinstance(value, (str, os.PathLike)):
        raise TypeError(f"{name} must be a str or os.PathLike path, got {type(value).__name__}")
    text = os.fspath(value)  # str(PathLike) is its repr, not its file-system path
    if not isinstance(text, str):
        raise TypeError(f"{name} must be a str path, got {type(text).__name__} from __fspath__")
    if not text:
        raise TypeError(f"{name} must be a non-empty path")
    return Path(text)


def case_ids(campaign: str | os.PathLike) -> list[str]:
    """Return the case ids of ``campaign/case-table.yml`` in table order."""
    table_path = _path("campaign", campaign) / "case-table.yml"
    try:
        table = yaml.safe_load(table_path.read_text(encoding="utf-8"))
    except (OSError, yaml.YAMLError) as exc:
        raise ValueError(f"cannot read case-table.yml: {exc}") from exc
    if not isinstance(table, dict):
        raise ValueError("case-table.yml must be a mapping")
    cases = table.get("cases")
    if not isinstance(cases, list) or not cases:
        raise ValueError("case-table.yml must have a non-empty cases list")
    ids: list[str] = []
    seen = set()
    for i, case in enumerate(cases):
        ident = case.get("id") if isinstance(case, dict) else None
        if not isinstance(ident, str) or not _ID.fullmatch(ident):
            raise ValueError(f"cases[{i}] id must be letters, digits, _ or -, got {ident!r}")
        if ident.casefold() in seen:
            raise ValueError(f"duplicate case id {ident!r}")
        seen.add(ident.casefold())
        ids.append(ident)
    return ids


def write_campaign_schematics(
    campaign: str | os.PathLike, output: str | os.PathLike
) -> list[Path]:
    """Write ``<id>.svg`` for each campaign case into ``output``; return the paths."""
    root = _path("campaign", campaign)
    out = _path("output", output)
    drawings = []
    for ident in case_ids(root):
        master = root / "models" / ident / "master.yml"
        if not master.is_file():
            raise ValueError(f"case {ident!r} has no model at {master}")
        drawings.append((out / f"{ident}.svg", render_svg(read_layout(master))))
    out.mkdir(parents=True, exist_ok=True)
    for path, svg in drawings:
        path.write_bytes(svg.encode("utf-8"))
    return [path for path, _ in drawings]


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--campaign", required=True, help="campaign folder with case-table.yml")
    parser.add_argument("--output", required=True, help="folder for the <id>.svg files")
    args = parser.parse_args(argv)
    for path in write_campaign_schematics(args.campaign, args.output):
        print(path)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
