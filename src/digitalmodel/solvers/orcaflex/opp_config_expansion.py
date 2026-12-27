"""Offline expansion of high-level OrcaFlex post-process flags into concrete config.

The ``orcaflex-strength-post`` template (and similar generic templates) supplies
only the high-level form::

    orcaflex:
      postprocess:
        summary:
          flag: True
        RangeGraph:
          flag: True
    parameters:
      VarNames:
        Line: [Effective tension, Wall tension, Bend moment, Curvature, Bend radius]

but the post-processors consume an expanded config that *nothing* derives from the
above:

  * ``cfg["summary_settings"]["groups"]``  (read in ``opp_summary.get_summary_for_file``)
  * ``cfg["RangeGraph"]``  as a list of per-variable specs (read in
    ``opp_range_graph.postProcessRange``)

This module bridges that gap.  :func:`expand_high_level_postprocess` is a *pure*
function: given the high-level cfg plus the list of Line object names (which in a
real run come from ``OrcFxAPI`` via the loaded model, but are just strings here)
it emits the concrete per-Line ``summary_settings`` / ``RangeGraph`` blocks.

It is intentionally backward compatible: if the explicit blocks are already
present, or the high-level flags are off, the cfg is returned unchanged so the
detailed strength inputs keep working exactly as before.
"""

# Standard library imports
import copy
import logging
import os
from pathlib import Path

# AdditionalData names consumed by opp_range_graph.postProcessRange when building
# the per-variable RangeGraph DataFrame. "Max" is the canonical strength stat.
DEFAULT_RANGE_GRAPH_ADDITIONAL_DATA = ["Max"]
DEFAULT_SIMULATION_PERIOD = "WholeSimulation"
DEFAULT_STATISTIC_TYPE = "Max"


def check_labels(items, reserved=()):
    """Reject ambiguous group or column labels before constructing output."""
    seen = set(reserved)
    for item in items:
        label = item["Label"]
        if label in seen:
            raise ValueError(f"duplicate or reserved label {label!r}")
        seen.add(label)


def _destination_key(path):
    return os.path.normcase(os.path.abspath(path)).casefold()


def recorded_exports(cfg, skip=None):
    """Return the CSV paths already recorded in ``cfg[basename]``, by type.

    ``skip`` leaves out one export type, the one about to be rewritten.
    """
    block = cfg.get(cfg["meta"]["basename"]) or {}
    found = []
    for kind in ("summary", "linked_statistics"):
        if kind != skip:
            found += [(kind, group) for group in (block.get(kind) or {}).get("groups", [])]
    if skip != "time_series":
        for record in block.get("time_series") or []:
            found += [("time_series", group) for group in record["time_series"]["groups"]]
    # Only file records carry a path under "data".
    return [(kind, group["data"]) for kind, group in found
            if isinstance(group, dict) and isinstance(group.get("data"), str)]


def record_exports(cfg, kind, groups):
    """Add ``groups`` to ``cfg[basename][kind]["groups"]``, keeping earlier records.

    An earlier record of the same kind is replaced only when the new save rewrote
    its file, so a group absent from this save keeps its destination and later
    saves of any type still refuse that path.
    """
    block = cfg.setdefault(cfg["meta"]["basename"], {})
    rewritten = {_destination_key(group["data"]) for group in groups}
    kept = [
        group for group in (block.get(kind) or {}).get("groups", [])
        if not (isinstance(group, dict) and isinstance(group.get("data"), str)
                and _destination_key(group["data"]) in rewritten)
    ]
    block[kind] = {"groups": kept + list(groups)}


def check_export_paths(exports):
    """Refuse two exports, of any type, that would write the same file.

    ``exports`` is a sequence of ``(kind, path)``. Paths are compared after
    case folding, as on a case-insensitive file system.
    """
    seen = {}
    for kind, path in exports:
        key = _destination_key(path)
        if key in seen:
            raise ValueError(
                f"output collision: {kind} and {seen[key]} exports both write {path}"
            )
        seen[key] = kind


def planned_exports(cfg):
    """Return ``(kind, path)`` for every CSV post-processing will write."""
    post = cfg["orcaflex"]["postprocess"]
    folder = cfg["Analysis"]["result_folder"]
    exports = []
    if post.get("summary", {}).get("flag"):
        for group in cfg.get("summary_settings", {}).get("groups", []):
            name = f"{cfg['Analysis']['file_name']}_{group['Label']}.csv"
            exports.append(("summary", os.path.join(folder, name)))
    if post.get("linked_statistics", {}).get("flag"):
        for group in cfg.get("linked_statistics_settings", {}).get("groups", []):
            name = f"{cfg['Analysis']['file_name_for_overwrite']}_linked_{group['Label']}.csv"
            exports.append(("linked_statistics", os.path.join(folder, name)))
    if post.get("time_series", {}).get("flag") and cfg.get("time_series_settings", {}).get("data"):
        for sim in cfg["file_management"]["input_files"]["sim"]:
            for group in cfg["time_series_settings"]["groups"]:
                name = f"{Path(sim).stem}_{group['Label']}.csv"
                exports.append(("time_series", os.path.join(folder, name)))
    return exports


def _high_level_flag(cfg, name):
    return (
        cfg.get("orcaflex", {})
        .get("postprocess", {})
        .get(name, {})
        .get("flag", False)
    )


def _var_names_for(cfg, object_type="Line"):
    return (
        cfg.get("parameters", {})
        .get("VarNames", {})
        .get(object_type, [])
    )


def build_summary_settings(var_names, object_names):
    """Build a ``summary_settings`` dict from variable + object names.

    One group per variable (e.g. "Effective tension"), each group holding one
    per-object ``Column`` running a Range Graph max over the whole simulation.
    Mirrors the shape consumed by ``opp_summary.get_summary_for_file``.
    """
    groups = []
    for var_name in var_names:
        columns = []
        for object_name in object_names:
            columns.append(
                {
                    "Command": "Range Graph",
                    "ObjectName": object_name,
                    "SimulationPeriod": DEFAULT_SIMULATION_PERIOD,
                    "ArcLength": [],
                    "Variable": var_name,
                    "Statistic_Type": DEFAULT_STATISTIC_TYPE,
                    "Label": object_name,
                }
            )
        groups.append({"Label": var_name, "Columns": columns})
    return {"groups": groups}


def build_range_graph(var_names, object_names):
    """Build a ``RangeGraph`` list (per object x variable).

    Mirrors the shape consumed by ``opp_range_graph.postProcessRange``:
    each entry carries ObjectName / SimulationPeriod / Variable / ArcLength /
    AdditionalData.
    """
    range_graph = []
    for object_name in object_names:
        for var_name in var_names:
            range_graph.append(
                {
                    "ObjectName": object_name,
                    "SimulationPeriod": DEFAULT_SIMULATION_PERIOD,
                    "Variable": var_name,
                    "ArcLength": [],
                    "AdditionalData": list(DEFAULT_RANGE_GRAPH_ADDITIONAL_DATA),
                }
            )
    return range_graph


def expand_high_level_postprocess(cfg, object_names, object_type="Line"):
    """Expand high-level summary/RangeGraph flags into concrete per-object config.

    Pure / offline: ``object_names`` is a plain list of object (Line) names; in a
    real run they are read from the loaded OrcFxAPI model, but the expansion
    itself needs no license.

    Backward compatible:
      * the high-level flag must be on, AND
      * the concrete block must be absent (or empty),
    otherwise that block is left untouched.

    Returns the (mutated) cfg for convenience.
    """
    var_names = _var_names_for(cfg, object_type)

    # ---- summary -------------------------------------------------------
    if _high_level_flag(cfg, "summary"):
        existing = cfg.get("summary_settings")
        already_expanded = bool(existing) and bool(existing.get("groups"))
        if not already_expanded:
            if var_names and object_names:
                cfg["summary_settings"] = build_summary_settings(
                    var_names, object_names
                )
            else:
                logging.warning(
                    "summary.flag is True but cannot expand summary_settings: "
                    "var_names=%s object_names=%s",
                    var_names,
                    object_names,
                )

    # ---- RangeGraph ----------------------------------------------------
    if _high_level_flag(cfg, "RangeGraph"):
        existing = cfg.get("RangeGraph")
        already_expanded = isinstance(existing, list) and len(existing) > 0
        if not already_expanded:
            if var_names and object_names:
                cfg["RangeGraph"] = build_range_graph(var_names, object_names)
            else:
                logging.warning(
                    "RangeGraph.flag is True but cannot expand RangeGraph: "
                    "var_names=%s object_names=%s",
                    var_names,
                    object_names,
                )

    return cfg


def get_object_names_from_model(model, of_objects, object_type="Line"):
    """Return the names of all objects of ``object_type`` in a loaded model.

    Thin, license-dependent wrapper: enumerates the model objects via the
    existing :class:`OrcaFlexObjects` helper and filters by type name.  Returns
    an empty list if the model is ``None`` or enumeration fails, so callers stay
    robust offline.
    """
    if model is None:
        return []
    try:
        object_df = of_objects.get_model_objects(model)["object_df"]
    except Exception as e:  # pragma: no cover - defensive
        logging.warning("Could not enumerate model objects: %s", e)
        return []
    if object_df is None or object_df.empty:
        return []
    matched = object_df[object_df["ObjectTypeName"] == object_type]
    return list(matched["ObjectName"])
