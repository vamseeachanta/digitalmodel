"""Check a figure output path before matplotlib saves to it (#6919 follow-up).

``Figure.savefig(path)`` takes the format from the file extension. When the
name has none (``"polar"``, ``"polar."``, ``".png"`` or ``""``), matplotlib
falls back to ``savefig.format`` and writes ``<path>.png``, so a function that
returns the path it was given returns a file that does not exist.
``figure_path`` refuses such a path, and a format matplotlib cannot write,
before anything is drawn; the path it returns is then the file written.
"""

from __future__ import annotations

import os
from pathlib import Path

__all__ = ["figure_path"]


def figure_path(out_path: str | os.PathLike) -> Path:
    """Return ``Path(out_path)`` if its extension names a format matplotlib writes.

    The extension is read as matplotlib reads it (``os.path.splitext``, case
    ignored). A path with no extension or an unsupported one raises
    ``ValueError``; a path that is not a string or path-like raises
    ``TypeError``. Imports matplotlib, so call it after the optional import.
    """
    if not isinstance(out_path, (str, os.PathLike)):
        raise TypeError(f"out_path must be a str or path-like, got {out_path!r}")
    text = os.fspath(out_path)
    if not isinstance(text, str):
        raise TypeError(f"out_path must be a text path, got {out_path!r}")
    from matplotlib.backend_bases import FigureCanvasBase

    suffix = os.path.splitext(text)[1][1:].lower()
    supported = FigureCanvasBase.get_supported_filetypes()
    if suffix not in supported:
        raise ValueError(
            f"out_path {text!r} must end in a figure format extension "
            f"({', '.join('.' + s for s in sorted(supported))}); "
            "without one matplotlib would write a different file")
    return Path(text)
