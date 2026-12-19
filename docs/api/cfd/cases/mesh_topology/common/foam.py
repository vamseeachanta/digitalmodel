"""Minimal readers for ASCII OpenFOAM meshes, fields and logs (mesh topology study)."""

from __future__ import annotations

import re
from pathlib import Path

import numpy as np

_LIST = re.compile(r"^\s*(\d+)\s*\(", re.M)


def _body(text: str) -> tuple[int, str]:
    """Strip the FoamFile header; return (count, text after the opening paren)."""
    i = text.find("}") if "FoamFile" in text else 0
    m = _LIST.search(text, i + 1)
    if not m:
        raise ValueError("no list found")
    return int(m.group(1)), text[m.end():]


def read_points(path: Path) -> np.ndarray:
    n, body = _body(Path(path).read_text(encoding="utf-8"))
    vals = re.findall(r"\(([^()]*)\)", body)[:n]
    return np.array([list(map(float, v.split())) for v in vals])


def read_faces(path: Path) -> list[list[int]]:
    n, body = _body(Path(path).read_text(encoding="utf-8"))
    return [list(map(int, f.split())) for f in re.findall(r"\d+\(([^()]*)\)", body)[:n]]


def read_labels(path: Path) -> np.ndarray:
    n, body = _body(Path(path).read_text(encoding="utf-8"))
    return np.array(body.split(None, n)[:n], dtype=int)


def read_boundary(path: Path) -> dict[str, dict[str, int | str]]:
    text = Path(path).read_text(encoding="utf-8")
    out = {}
    for m in re.finditer(r"(\w+)\s*\{([^{}]*)\}", text[text.find("}") + 1:]):
        d = dict(re.findall(r"(\w+)\s+([^;\s]+);", m.group(2)))
        if "nFaces" in d:
            out[m.group(1)] = {"type": d.get("type", ""), "nFaces": int(d["nFaces"]),
                               "startFace": int(d["startFace"])}
    return out


def _values(text: str, n: int, kind: str) -> np.ndarray:
    if kind == "scalar":
        return np.array(text.split(None, n)[:n], dtype=float)
    vals = re.findall(r"\(([^()]*)\)", text)[:n]
    return np.array([list(map(float, v.split())) for v in vals])


def read_internal(path: Path) -> np.ndarray:
    text = Path(path).read_text(encoding="utf-8")
    m = re.search(r"internalField\s+nonuniform\s+List<(\w+)>\s*(\d+)\s*\(", text)
    if not m:
        raise ValueError(f"{path}: internalField is not a nonuniform list")
    return _values(text[m.end():], int(m.group(2)), m.group(1))


def read_patch_value(path: Path, patch: str, n_faces: int) -> np.ndarray:
    """``value`` of one boundary patch, expanding a uniform value to n_faces."""
    text = Path(path).read_text(encoding="utf-8")
    i = text.find("boundaryField")
    m = re.search(rf"\b{re.escape(patch)}\s*\{{", text[i:])
    if not m:
        raise KeyError(f"{path}: no patch {patch}")
    sub = text[i + m.end():]
    mu = re.search(r"value\s+uniform\s+(\([^()]*\)|[^;\s]+)\s*;", sub)
    mn = re.search(r"value\s+nonuniform\s+List<(\w+)>\s*(\d+)\s*\(", sub)
    if mn and (not mu or mn.start() < mu.start()):
        return _values(sub[mn.end():], int(mn.group(2)), mn.group(1))
    if mu:
        v = mu.group(1).strip("()").split()
        arr = np.array(list(map(float, v)))
        return np.tile(arr, (n_faces, 1)) if arr.size > 1 else np.full(n_faces, arr[0])
    raise ValueError(f"{path}: patch {patch} has no value")


def latest_time(case: Path) -> Path:
    best = None
    for p in Path(case).iterdir():
        try:
            t = float(p.name)
        except ValueError:
            continue
        if t > 0 and (best is None or t > best[0]):
            best = (t, p)
    if best is None:
        raise FileNotFoundError(f"no time directory in {case}")
    return best[1]


def clock_time(log: Path) -> float | None:
    hits = re.findall(r"ClockTime = ([\d.]+) s", Path(log).read_text(encoding="utf-8", errors="replace"))
    return float(hits[-1]) if hits else None


def parabolic_peak(x: np.ndarray, y: np.ndarray) -> tuple[float, float]:
    """Location and value of the maximum of y(x), refined by a parabola through
    the largest sample and its neighbours."""
    k = int(np.argmax(y))
    if 0 < k < len(y) - 1:
        x0, x1, x2 = x[k - 1:k + 2]
        y0, y1, y2 = y[k - 1:k + 2]
        den = (x0 - x1) * (x0 - x2) * (x1 - x2)
        a = (x2 * (y1 - y0) + x1 * (y0 - y2) + x0 * (y2 - y1)) / den
        b = (x2 ** 2 * (y0 - y1) + x1 ** 2 * (y2 - y0) + x0 ** 2 * (y1 - y2)) / den
        if a < 0:
            xp = -b / (2 * a)
            c = y1 - a * x1 ** 2 - b * x1
            return float(xp), float(a * xp ** 2 + b * xp + c)
    return float(x[k]), float(y[k])
