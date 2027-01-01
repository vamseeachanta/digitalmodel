"""Pressure results shared by the common and custom sizing engines."""

from collections.abc import MutableMapping
from operator import index

from digitalmodel.common.validate import finite, non_negative
from digitalmodel.infrastructure.utils.update_deep import update_deep_dictionary

_UNINDEXED = object()


class PressureResults:
    """Index each case and report the wall and pressure envelope during a full sweep."""

    _result_key = "Result"

    def _clear_load_indices(self, pipe_flag):
        """Forget only the selected pipe's indexed pressure results, even for an empty sweep."""
        if not isinstance(pipe_flag, str) or pipe_flag not in ("Outer_Pipe", "Inner_Pipe"):
            raise ValueError("pipe_flag must be Outer_Pipe or Inner_Pipe")
        results = self.cfg.get(self._result_key)
        if results is None or results.get(pipe_flag) is None:
            return
        pipe = results[pipe_flag]
        for condition in ("internal_pressure", "external_pressure", "collapse_propagation"):
            codes = pipe.get(condition)
            if codes is None:
                continue
            for result in codes.values():
                if isinstance(result, MutableMapping):
                    result.pop("by_load_index", None)
                    result.pop("governing_load_index", None)

    def update_pressure_results(
        self,
        minimum_thickness,
        pipe_flag,
        pressure,
        specification_code,
        thickness,
        load_condition,
        custom_tag,
        load_condition_index=_UNINDEXED,
    ):
        """Record finite nonnegative walls and a finite pressure under nonblank text keys.

        Pressure limits can include a signed reference pressure even when
        differential capacity is zero. Walls and pressures are real scalars.
        Supply a nonnegative integer design index for a sweep. Omit it for
        a standalone summary. A fully consumed wall can have zero capacity.
        Stored indices may also be canonical decimal strings after JSON.
        Each index must be unique. The highest index wins an equal-wall tie.
        """
        minimum_thickness = non_negative("minimum_thickness", minimum_thickness)
        thickness = non_negative("thickness", thickness)
        if load_condition_index is not _UNINDEXED:
            non_negative("load_condition_index", load_condition_index)
            try:
                load_condition_index = index(load_condition_index)
            except TypeError as exc:
                raise ValueError("load_condition_index must be an integer") from exc

        path = (self._result_key, pipe_flag, load_condition, specification_code)
        if any(not isinstance(key, str) or not key.strip() for key in (*path, custom_tag)):
            raise ValueError("pressure result keys must be nonempty strings")
        pressure = finite("pressure", pressure)
        result = self.cfg
        for key in path:
            if result.get(key) is None:
                result[key] = {}
            result = result[key]

        values = {
            "thickness": {custom_tag: thickness},
            "Design_WT_Max_Pressure": {custom_tag: pressure},
            "minimum_thickness": {custom_tag: minimum_thickness},
        }
        if load_condition_index is not _UNINDEXED:
            # JSON turns integer keys into strings. Rebuild from the rows, so
            # a stale governing index can never hide a larger retained wall.
            cases = {}
            maximum = (minimum_thickness, load_condition_index)
            for key, row in result.get("by_load_index", {}).items():
                if isinstance(key, str):
                    parsed = int(key)
                    if str(parsed) != key:
                        raise ValueError(f"invalid stored load index {key!r}")
                    key = parsed
                non_negative("stored load index", key)
                i = index(key)
                if i in cases:
                    raise ValueError(f"duplicate load index {i}")
                cases[i] = row
                walls = row.get("minimum_thickness") if isinstance(row, MutableMapping) else None
                if not isinstance(walls, MutableMapping):
                    raise ValueError("each stored case requires a minimum_thickness mapping")
                if i != load_condition_index and custom_tag in walls:
                    wall = non_negative("minimum_thickness", walls[custom_tag])
                    maximum = max(maximum, (wall, i))
            update_deep_dictionary(cases, {load_condition_index: values})
            result["by_load_index"] = cases
            result.setdefault("governing_load_index", {})[custom_tag] = maximum[1]
            if getattr(self, "_sweeping", False):
                # Keep each indexed row intact. Only the sweep summary is an
                # envelope. Recalculating one case still reports that case.
                values["minimum_thickness"][custom_tag] = maximum[0]
                values["Design_WT_Max_Pressure"][custom_tag] = min(
                    row["Design_WT_Max_Pressure"][custom_tag] for row in cases.values()
                    if custom_tag in row["Design_WT_Max_Pressure"]
                )
        update_deep_dictionary(result, values)
