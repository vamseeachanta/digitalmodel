import pandas as pd
import math

# #3838: routed through the facade instead of `import OrcFxAPI`, so the binding
# is not loaded before a version can be selected.
from digitalmodel.solvers.orcaflex.orcaflex_api import available, lazy_api

OrcFxAPI = lazy_api() if available() else None
if OrcFxAPI is None:
    print("OrcaFlex license not available. Run on different computer")


class OPPRangeGraph:
    def __init__(self) -> None:
        pass

    def get_RangeGraph(
        self, OrcFXAPIObject, TimePeriod, VariableName, arclengthRange, objectExtra
    ):
        try:
            output = OrcFXAPIObject.RangeGraph(
                VariableName, TimePeriod, arclengthRange=arclengthRange
            )
        except:
            output = OrcFXAPIObject.RangeGraph(
                VariableName,
                TimePeriod,
                objectExtra=objectExtra,
                arclengthRange=arclengthRange,
            )
        return output

    @staticmethod
    def _arclength_range(arc_length):
        """Return the OrcFxAPI arclength range for a RangeGraph ArcLength list.

        ``[]`` or ``None`` means the whole line. One value is a single point,
        two values are a from/to interval. Anything else raises: before #4951
        a bad value fell through a bare ``except`` to the whole line, so the
        results described a different location without saying so.
        """
        if arc_length is None or len(arc_length) == 0:
            return None
        if len(arc_length) == 1:
            return OrcFxAPI.arSpecifiedArclengths(arc_length[0], arc_length[0])
        if len(arc_length) == 2:
            return OrcFxAPI.arSpecifiedArclengths(arc_length[0], arc_length[1])
        raise ValueError(
            f"ArcLength must have 0, 1 or 2 values; got {list(arc_length)!r}"
        )

    def postProcessRange(self, model, cfg, FileObjectName=None):
        """Range-graph DataFrames for one simulation, one per ``cfg["RangeGraph"]`` entry.

        Each DataFrame has the arc length in column ``X`` and one column per
        ``AdditionalData`` statistic, named ``"<Variable> <statistic>"``
        (for example ``"Effective tension Max"``). Column ``<Variable>`` holds
        the first listed statistic, which is what the range plotters read.

        ``FileObjectName`` is unused and kept for call compatibility. Every
        entry must name its ``ObjectName``; a missing or unknown object raises
        instead of falling back to a placeholder name.

        #4951: this method used undefined ``of_objects``, ``self.cfg`` and
        ``Visualization`` and so raised on every call; ``opp.py`` logged the
        error and continued with no range data. Each statistic also wrote to
        the same column, keeping only the last one.
        """
        # Imported here: orcaflex_objects is a sibling module of the same layer.
        from digitalmodel.solvers.orcaflex.orcaflex_objects import OrcaFlexObjects

        of_objects = OrcaFlexObjects()

        if cfg.get("RangeGraph_settings", {}).get("add_effective_tension_to_cfg"):
            # The cfg_array this option appended to belongs to the legacy
            # OrcaFlexAnalysis class and does not exist here; parallel workers
            # cannot return it either. Refuse rather than ignore the request.
            raise NotImplementedError(
                "RangeGraph_settings.add_effective_tension_to_cfg is not "
                "supported by OPPRangeGraph.postProcessRange"
            )

        RangeFile = []
        for entry in cfg["RangeGraph"]:
            OrcFXAPIObject = model[entry["ObjectName"]]
            TimePeriod = of_objects.get_TimePeriodObject(entry["SimulationPeriod"])
            VariableName = entry["Variable"]
            arclengthRange = self._arclength_range(entry.get("ArcLength"))
            output = OrcFXAPIObject.RangeGraph(
                VariableName, TimePeriod, arclengthRange=arclengthRange
            )

            statistics = list(entry.get("AdditionalData") or [])
            if not statistics:
                raise ValueError(
                    f"RangeGraph entry for {entry['ObjectName']!r} / "
                    f"{VariableName!r} lists no AdditionalData statistic"
                )

            RangeDF = pd.DataFrame({"X": list(output.X)})
            for statistic in statistics:
                values = list(getattr(output, statistic))
                if VariableName == "API STD 2RD Method 1":
                    # The existing square-root transform is kept for Max and
                    # Min only: it is monotone, so it commutes with an extreme
                    # but not with a mean (sqrt(mean(x)) != mean(sqrt(x))).
                    if statistic not in ("Max", "Min"):
                        raise ValueError(
                            f"{statistic!r} of {VariableName!r} is not "
                            "established; only Max and Min are supported"
                        )
                    values = [math.sqrt(x) for x in values]
                RangeDF[f"{VariableName} {statistic}"] = values
            RangeDF[VariableName] = RangeDF[f"{VariableName} {statistics[0]}"]
            RangeFile.append(RangeDF)

        return RangeFile
