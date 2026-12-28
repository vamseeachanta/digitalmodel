"""Pressure results shared by the common and custom sizing engines."""

from collections.abc import MutableMapping
from operator import index

from digitalmodel.common.validate import non_negative
from digitalmodel.infrastructure.utils.update_deep import update_deep_dictionary

_UNINDEXED = object()


class PressureResults:
    """Keep the legacy last-case summary and index the current sweep separately."""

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
        """Record finite nonnegative walls and pressure under nonempty text keys.

        Supply a nonnegative integer design index for a sweep. Omit it for
        a standalone summary. A fully consumed wall can have zero capacity.
        Equal minimum walls are governed by the last design index.
        """
        minimum_thickness = non_negative("minimum_thickness", minimum_thickness)
        pressure = non_negative("pressure", pressure)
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
            cases = result.setdefault("by_load_index", {})
            governing = result.setdefault("governing_load_index", {})
            previous = governing.get(custom_tag)
            previous_max = (
                (cases[previous]["minimum_thickness"][custom_tag], previous)
                if previous in cases else None
            )
            update_deep_dictionary(cases, {load_condition_index: values})
            if previous_max is None or (minimum_thickness, load_condition_index) >= previous_max:
                governing[custom_tag] = load_condition_index
            elif previous == load_condition_index:
                # Only a decrease of the governing wall needs a scan.
                _, governing[custom_tag] = max(
                    (row["minimum_thickness"][custom_tag], i)
                    for i, row in cases.items()
                    if custom_tag in row["minimum_thickness"]
                )
        update_deep_dictionary(result, values)
