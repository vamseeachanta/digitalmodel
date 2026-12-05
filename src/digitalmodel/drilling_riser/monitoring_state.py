# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Derive one synthetic monitoring record from caller-supplied inputs (#1622).

Pure, standard library only. Every input is explicit; no limit, watch level,
staleness rule, bound or unit is defaulted. The baseline and telemetry-window
digests and the window quality are opaque caller values, not built or
authenticated here. Records stay ``synthetic_unverified`` and are accepted by
``monitoring_replay.append_records`` unchanged. The seven states do not map to
DecisionState or the decision-spine labels.

Envelope lookup: a query on a node uses that node; between nodes it uses the
largest response over all enclosing grid nodes. A gap (null response or a
missing cell) among them gives UNCOMPUTED; a query outside the node range gives
OUT_OF_DOMAIN. Nothing is interpolated, clamped or extrapolated, and the
maximum makes no conservatism claim: the response between nodes is unbounded.
"""
from __future__ import annotations

import itertools
import math
import re
from typing import Any

from .monitoring_replay import _IDENTITY, _digest, _validate_record

_QUALITY = {"ok", "stale", "invalid"}


def _number(value: Any) -> bool:
    return type(value) is int or (type(value) is float and math.isfinite(value))


def _text(value: Any) -> bool:
    return isinstance(value, str) and bool(value.strip())


def _quantity(value: Any, unit: str, name: str) -> float:
    if (not isinstance(value, dict) or set(value) != {"value", "unit"}
            or not _number(value["value"]) or value["unit"] != unit):
        raise ValueError(f"{name} must be a finite quantity in {unit}")
    return value["value"]


def _grid(envelope: Any) -> tuple[list, dict]:
    if not isinstance(envelope, dict) or set(envelope) != {
            "version", "sha256", "response_unit", "axes", "cells"}:
        raise ValueError("envelope fields")
    if envelope["sha256"] != _digest({k: v for k, v in envelope.items() if k != "sha256"}):
        raise ValueError("envelope sha256 does not match its content")
    if not _text(envelope["version"]) or not _text(envelope["response_unit"]):
        raise ValueError("envelope version and response_unit")
    axes = envelope["axes"]
    if not isinstance(axes, list) or not axes:
        raise ValueError("envelope axes")
    names = set()
    for axis in axes:
        if (not isinstance(axis, dict) or set(axis) != {"name", "unit", "nodes"}
                or not _text(axis["name"]) or not _text(axis["unit"]) or axis["name"] in names
                or not isinstance(axis["nodes"], list) or len(axis["nodes"]) < 2
                or not all(_number(n) for n in axis["nodes"])
                or any(b <= a for a, b in zip(axis["nodes"], axis["nodes"][1:]))):
            raise ValueError("envelope axis must have a unique name, unit and increasing nodes")
        names.add(axis["name"])
    cells = {}
    for cell in envelope["cells"] if isinstance(envelope["cells"], list) else [None]:
        if not isinstance(cell, dict) or set(cell) != {"node", "response"}:
            raise ValueError("envelope cell fields")
        node = cell["node"]
        if (not isinstance(node, list) or len(node) != len(axes)
                or any(v not in a["nodes"] or not _number(v) for v, a in zip(node, axes))):
            raise ValueError("envelope cell node is not a grid node")
        if tuple(node) in cells:
            raise ValueError("duplicate envelope cell")
        if cell["response"] is not None and not _number(cell["response"]):
            raise ValueError("envelope cell response must be finite or null")
        cells[tuple(node)] = cell["response"]
    return axes, cells


def _criterion(criterion: Any, unit: str) -> tuple[float, float]:
    if not isinstance(criterion, dict) or set(criterion) != {"id", "citation", "limit", "watch"}:
        raise ValueError("criterion fields")
    if not _text(criterion["id"]) or not _text(criterion["citation"]):
        raise ValueError("criterion id and citation")
    limit = _quantity(criterion["limit"], unit, "criterion limit")
    watch = _quantity(criterion["watch"], unit, "criterion watch")
    if not watch < limit:
        raise ValueError("criterion watch must be below limit")
    return limit, watch


def _correction(correction: Any, unit: str) -> tuple[str, float | None, bool]:
    if correction is None:
        return "uncorrected", None, True
    if (not isinstance(correction, dict)
            or set(correction) != {"model_version", "corrected", "reviewed_bounds"}
            or not _text(correction["model_version"])
            or not isinstance(correction["reviewed_bounds"], dict)
            or set(correction["reviewed_bounds"]) != {"lower", "upper"}):
        raise ValueError("correction fields")
    value = _quantity(correction["corrected"], unit, "corrected response")
    lower = _quantity(correction["reviewed_bounds"]["lower"], unit, "correction lower bound")
    upper = _quantity(correction["reviewed_bounds"]["upper"], unit, "correction upper bound")
    if not lower <= upper:
        raise ValueError("correction bounds are not ordered")
    return correction["model_version"], value, lower <= value <= upper


def _query(query: Any, axes: list) -> dict | None:
    if not isinstance(query, dict) or set(query) != {a["name"] for a in axes}:
        return None
    for axis in axes:
        point = query[axis["name"]]
        if (not isinstance(point, dict) or set(point) != {"value", "unit"}
                or not _number(point["value"]) or point["unit"] != axis["unit"]):
            return None
    return {name: dict(point) for name, point in query.items()}


def _enclosing(value: float, nodes: list) -> list | None:
    if value < nodes[0] or value > nodes[-1]:
        return None
    if value in nodes:
        return [value]
    upper = next(n for n in nodes if n > value)
    return [nodes[nodes.index(upper) - 1], upper]


def derive_record(*, identity: dict, ordinal: int, window: dict, envelope: dict,
                  query: dict, criterion: dict, correction: dict | None = None) -> dict:
    """Return one journal record; ValueError on malformed configuration."""
    axes, cells = _grid(envelope)
    unit = envelope["response_unit"]
    limit, watch = _criterion(criterion, unit)
    version, corrected, in_bounds = _correction(correction, unit)
    if (not isinstance(window, dict) or set(window) != {"sha256", "quality"}
            or window["quality"] not in _QUALITY or not isinstance(window["sha256"], str)
            or not re.fullmatch(r"[0-9a-f]{64}", window["sha256"])):
        raise ValueError("window must carry a sha256 and a quality of ok, stale or invalid")
    if not isinstance(identity, dict) or set(identity) != set(_IDENTITY):
        raise ValueError("identity fields")

    point = _query(query, axes)
    state, margin = None, None
    if window["quality"] == "invalid" or point is None:
        state = "INVALID"
    elif window["quality"] == "stale":
        state = "STALE"
    else:
        brackets = [_enclosing(point[a["name"]]["value"], a["nodes"]) for a in axes]
        if any(b is None for b in brackets):
            state = "OUT_OF_DOMAIN"
        else:
            responses = [cells.get(node) for node in itertools.product(*brackets)]
            if any(r is None for r in responses):
                state = "UNCOMPUTED"
            elif not in_bounds:
                state = "INVALID"  # never clamped back into the reviewed bounds
            else:
                decision = max(responses) if corrected is None else max(max(responses), corrected)
                value = limit - decision
                if not math.isfinite(value):
                    raise ValueError("margin exceeds floating-point range")
                margin = {"value": value, "unit": unit}
                state = "ALARM" if decision >= limit else "WATCH" if decision >= watch else "NORMAL"

    record = dict(schema_version=1, ordinal=ordinal, state=state,
                  qualification="synthetic_unverified", telemetry_window_sha256=window["sha256"],
                  **{key: identity[key] for key in _IDENTITY},
                  envelope_query=point, criterion={"id": criterion["id"], "citation": criterion["citation"]},
                  margin=margin, correction_model_version=version)
    _validate_record(record)
    return record
