import pandas as pd
import numpy as np

from digitalmodel.codes import API_STD_2RD
from digitalmodel.common.validate import finite_values, non_negative_values

# #3838: routed through the facade instead of `import OrcFxAPI`, so the binding
# is not loaded before a version can be selected.
from digitalmodel.solvers.orcaflex.orcaflex_api import available, lazy_api

OrcFxAPI = lazy_api() if available() else None
if OrcFxAPI is None:
    print("OrcaFlex license not available. Run on different computer")


# #2519: the square root kept for this OrcaFlex result is labelled with its
# standard. The edition is the one the repo cites elsewhere (codes.API_STD_2RD);
# neither it nor a clause was checked against an official copy.
API_2RD_METHOD_1 = "API STD 2RD Method 1"
API_2RD_TRANSFORM = {
    "operation": "square root of the OrcaFlex result",
    "standard": API_STD_2RD.standard,
    "edition": API_STD_2RD.edition,
    "title": "Dynamic Risers for Floating Production Systems",
    "clause": "unconfirmed: no clause number or title was checked",
    "status": "UNVERIFIED",
}


def _text(name, value):
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{name} must be non-empty text, got {value!r}")
    return value


def _range_graph_units(line, names):
    """Units of each named range-graph variable, as OrcFxAPI reports them."""
    units = {info.VarName: info.VarUnits for info in line.varDetails(OrcFxAPI.rtRangeGraph)}
    missing = [name for name in names if not isinstance(units.get(name), str)]
    if missing:
        raise ValueError(f"OrcaFlex reports no units for range-graph variable(s) {missing}")
    return {name: units[name] for name in names}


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

        ``DataFrame.attrs["units"]`` maps every column to the units OrcFxAPI
        reports through ``varDetails(rtRangeGraph)``: ``X`` takes those of
        ``"Arc length"``. A variable without reported units, a non-finite
        channel value, or a non-text ``Variable`` or statistic raises
        ``ValueError`` (#2519). For ``"API STD 2RD Method 1"`` the square-root
        columns are listed in ``attrs["transforms"]`` with API STD 2RD (2013);
        edition and clause are UNVERIFIED, and a negative value is refused.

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
            VariableName = _text("RangeGraph Variable", entry["Variable"])
            statistics = list(entry.get("AdditionalData") or [])
            for statistic in statistics:
                _text("RangeGraph AdditionalData statistic", statistic)
            arclengthRange = self._arclength_range(entry.get("ArcLength"))
            output = OrcFXAPIObject.RangeGraph(
                VariableName, TimePeriod, arclengthRange=arclengthRange
            )

            if not statistics:
                raise ValueError(
                    f"RangeGraph entry for {entry['ObjectName']!r} / "
                    f"{VariableName!r} lists no AdditionalData statistic"
                )
            # #2519: every column records the units OrcaFlex reports for it.
            units = _range_graph_units(OrcFXAPIObject, ["Arc length", VariableName])
            column_units = {"X": units["Arc length"]}
            transforms = {}

            RangeDF = pd.DataFrame({"X": finite_values("RangeGraph X", output.X)})
            for statistic in statistics:
                column = f"{VariableName} {statistic}"
                values = finite_values(column, getattr(output, statistic))
                if VariableName == API_2RD_METHOD_1:
                    # The existing square-root transform is kept for Max and
                    # Min only: it is monotone, so it commutes with an extreme
                    # but not with a mean (sqrt(mean(x)) != mean(sqrt(x))).
                    if statistic not in ("Max", "Min"):
                        raise ValueError(
                            f"{statistic!r} of {VariableName!r} is not "
                            "established; only Max and Min are supported"
                        )
                    values = np.sqrt(non_negative_values(column, values))
                    transforms[column] = dict(API_2RD_TRANSFORM)
                RangeDF[column] = values
                column_units[column] = units[VariableName]
            RangeDF[VariableName] = RangeDF[f"{VariableName} {statistics[0]}"]
            column_units[VariableName] = units[VariableName]
            RangeDF.attrs["units"] = column_units
            if transforms:
                transforms[VariableName] = transforms[f"{VariableName} {statistics[0]}"]
                RangeDF.attrs["transforms"] = transforms
            RangeFile.append(RangeDF)

        return RangeFile
