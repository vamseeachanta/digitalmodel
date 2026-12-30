"""Accessors for the ``riser-w5-channels/1`` result schema (see ``global_model/w5_channels.py`` on the W4 runner).

Statics hold one value per quantity (``points.<p>.static``, ``range_graphs.<line>.<var>``, ``stroke.static``).
Dynamics hold statistics over the main stage (``points.<p>.stats``), coincident rows (``points.<p>.extremes`` and
``points.<p>.tm_hull``: every variable at one time step ``t``), range-graph envelopes
(``range_graphs.<line>.<var>_max`` / ``_min``) and ``stroke.stats``. Every accessor raises :class:`MissingChannel`
with the dotted channel name when a channel is absent.
"""

from __future__ import annotations

from typing import Any

from digitalmodel.common import validate as _v

SCHEMA = "riser-w5-channels/1"


class MissingChannel(KeyError):
    """A channel needed by a check is absent from a results file."""

    def __init__(self, channel: str):
        super().__init__(channel)
        self.channel = channel

    def __str__(self) -> str:
        return f"missing channel: {self.channel}"


def w5(doc: dict[str, Any]) -> dict[str, Any]:
    try:
        w = doc["channels"]["w5"]
    except (KeyError, TypeError):
        raise MissingChannel("channels.w5") from None
    if w.get("schema") not in (None, SCHEMA):
        raise ValueError(f"unsupported channel schema {w.get('schema')!r}")
    return w


def is_dynamic(w: dict[str, Any]) -> bool:
    return w.get("analysis") == "dynamics"


def _point(w: dict[str, Any], point: str) -> dict[str, Any]:
    try:
        return w["points"][point]
    except KeyError:
        raise MissingChannel(f"points.{point}") from None


def point_value(w: dict[str, Any], point: str, var: str, stat: str) -> float:
    """Read a finite real static value or main-stage max, min or mean at a named point."""
    p = _point(w, point)
    try:
        value = p["stats"][var][stat] if is_dynamic(w) else p["static"][var]
    except KeyError:
        where = f"stats.{var}.{stat}" if is_dynamic(w) else f"static.{var}"
        raise MissingChannel(f"points.{point}.{where}") from None
    try:
        return _v.finite(var, value)
    except TypeError as exc:
        raise TypeError(f"{point}.{var} requires a finite float, got {type(value).__name__}") from exc
    except ValueError as exc:
        raise MissingChannel(f"points.{point}.{var} ({exc})") from exc


def point_rows(w: dict[str, Any], point: str) -> list[dict[str, Any]]:
    """Coincident load rows (same time step, same location). Statics: the one static row, ``t`` = None."""
    p = _point(w, point)
    if not is_dynamic(w):
        if "static" not in p:
            raise MissingChannel(f"points.{point}.static")
        return [{**p["static"], "t": None}]
    if "extremes" not in p:
        raise MissingChannel(f"points.{point}.extremes")
    return list(p["extremes"]) + list(p.get("tm_hull") or [])


def row_value(row: dict[str, Any], point: str, var: str) -> float:
    """A variable of one coincident row (from :func:`point_rows`); raises :class:`MissingChannel` naming the point,
    the row (its driver / kind, or ``static``) and the variable when the row does not carry it."""
    try:
        return float(row[var])
    except KeyError:
        if row.get("driver"):
            tag = f"{row.get('driver')}.{row.get('kind')}"
        else:
            tag = "static" if row.get("t") is None else f"t={row.get('t')}"
        raise MissingChannel(f"points.{point}.{tag}.{var}") from None


def extreme_row(w: dict[str, Any], point: str, driver: str, kind: str) -> dict[str, Any] | None:
    """The coincident row at the extreme of ``driver`` (dynamics), or None."""
    if not is_dynamic(w):
        return None
    for r in _point(w, point).get("extremes", []):
        if r.get("driver") == driver and r.get("kind") == kind:
            return r
    return None


def range_series(w: dict[str, Any], line: str, var: str, kind: str) -> list[tuple[float | None, float]]:
    """Read finite, one-dimensional W5 samples against their arc lengths in metres.

    Governing stress, moment, wall tension and minimum effective tension
    need one sample per station. A legacy graph without axis_of must have
    one arc grid and every column must cover that grid. Stress ranges are
    nonnegative. Diagnostic channels may have unlocated samples.
    """
    try:
        rg = w["range_graphs"][line]
    except (KeyError, TypeError):
        raise MissingChannel(f"range_graphs.{line}") from None
    key = f"{var}_{kind}" if is_dynamic(w) else var
    channel = f"range_graphs.{line}.{key}"
    paired = var in ("vm", "zz_range", "m", "tw") or (var == "te" and kind == "min")
    validate = _v.non_negative_values if var == "zz_range" else _v.finite_values
    try:
        values = validate(key, rg[key])
        if paired:
            # A truncated node profile can be as long as the midpoint grid.
            if "axis_of" in rg:
                name = rg["axis_of"][key]
            else:
                name, = [k for k in rg if isinstance(k, str) and k.startswith("arc") and k.endswith("_m")]
                for column, samples in rg.items():
                    if column not in (key, name) and _v.finite_values(column, samples).shape != values.shape:
                        raise MissingChannel(channel)
            if not isinstance(name, str) or not name:
                raise TypeError("expected a named axis")
            axis = _v.finite_values("arc", rg[name])
            if axis.ndim != 1 or not axis.size or axis.shape != values.shape:
                raise MissingChannel(channel)
            return list(zip(axis.tolist(), values.tolist()))

        name = rg.get("axis_of", {}).get(key, "arc1_m")
        axis = _v.finite_values("arc", rg.get(name, []))
        if not axis.size and name != "arc1_m":
            axis = _v.finite_values("arc", rg.get("arc1_m", []))
    except ValueError as exc:
        raise MissingChannel(f"{channel} ({exc})") from exc
    except (AttributeError, KeyError, TypeError) as exc:
        raise MissingChannel(channel) from exc
    if axis.ndim != 1 or values.ndim != 1:
        raise MissingChannel(channel)
    return [(float(axis[i]) if i < axis.size else None, float(v)) for i, v in enumerate(values)]


def range_extreme(w: dict[str, Any], line: str, var: str, kind: str) -> tuple[float, float | None]:
    """(value, arc length) of the largest (``kind`` = max) or smallest range-graph value along ``line``."""
    s = range_series(w, line, var, kind)
    arc, v = max(s, key=lambda p: p[1]) if kind == "max" else min(s, key=lambda p: p[1])
    return v, arc


def stroke_range(w: dict[str, Any]) -> tuple[float, float, float]:
    """(min, max, mean) of the telescopic-joint stroke channel; statics give the static value three times."""
    s = w.get("stroke")
    if s is None:
        raise MissingChannel("stroke")
    if is_dynamic(w):
        try:
            return float(s["stats"]["min"]), float(s["stats"]["max"]), float(s["stats"]["mean"])
        except KeyError:
            raise MissingChannel("stroke.stats") from None
    if "static" not in s:
        raise MissingChannel("stroke.static")
    v = float(s["static"])
    return v, v, v


def contents(w: dict[str, Any]) -> dict[str, float]:
    c = w.get("contents")
    if not c or "density_kg_m3" not in c or "pressure_ref_z_m" not in c:
        raise MissingChannel("contents")
    return c
