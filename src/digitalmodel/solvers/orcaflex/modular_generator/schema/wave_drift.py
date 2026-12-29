"""Typed slow-drift data for vessels: the QTF method and the effects to include.

The drift method and its QTFs belong to the vessel type (one set per draught);
the included effects, the calculation mode and the dividing period belong to the
vessel. ``docs/domains/orcaflex/slow-drift-method.md`` says which method to use.
"""

from __future__ import annotations

import cmath
import math
from collections import defaultdict
from copy import deepcopy
from functools import partial
from typing import Annotated, Any, Literal

from pydantic import (
    BaseModel, BeforeValidator, ConfigDict, Field, StrictFloat, field_validator, model_validator,
)

from digitalmodel.common.validate import finite_values

METHOD_NAMES = {"newman": "Newman's approximation", "full_qtf": "Full QTFs"}
DOFS = ("Surge", "Sway", "Heave", "Roll", "Pitch", "Yaw")

# Column names of a full QTF table. OrcaFlex writes the sum-frequency QTFs under
# the same names; both tables share one layout.
FULL_QTF_COLUMNS = (
    "RAOPeriodOrFrequency1", "RAOPeriodOrFrequency2", "RAODirection1", "RAODirection2",
    *(f"RAO{dof}{part}" for dof in DOFS for part in ("Amp", "Phase")),
)
FULL_QTF_KEY = ", ".join(FULL_QTF_COLUMNS)
_QTFRows = Annotated[list[list[StrictFloat]], BeforeValidator(partial(finite_values, "full_qtfs"))]


class _Strict(BaseModel):
    model_config = ConfigDict(extra="forbid", allow_inf_nan=False)


class VesselTypeWaveDrift(_Strict):
    """Wave drift QTF method and, for full QTFs, the table itself.

    Attributes:
        method: ``newman`` uses the mean drift QTFs only; ``full_qtf`` uses a QTF
            for every pair of wave components.
        draught: Draught the data apply to; None for every draught.
        cutoff_period: Full QTFs only. Drift load at difference periods shorter
            than this is left out (s). Match the range of the diffraction run.
        qtf_origin: Point the drift loads act at, in vessel axes (m).
        full_qtfs: Full QTF rows: period 1, period 2, direction 1, direction 2,
            then amplitude and phase for surge, sway, heave, roll, pitch, yaw.
            Units are kN/m2 and kN.m/m2, with the vessel type's conventions.
            None keeps the rows already in the draught's ``WaveDrift`` data.
    """

    method: Literal["newman", "full_qtf"]
    draught: str | None = None
    cutoff_period: StrictFloat | None = Field(default=None, ge=0)
    qtf_origin: list[StrictFloat] | None = Field(default=None, min_length=3, max_length=3)
    full_qtfs: _QTFRows | None = Field(default=None, min_length=1)

    @field_validator("full_qtfs")
    @classmethod
    def _check_table(cls, rows: list[list[float]] | None) -> list[list[float]] | None:
        """Check finite real rows with nonnegative periods and headings in degrees.

        Compare headings modulo a full turn without changing the exported rows.
        """
        if rows is None:
            return None
        pairs: dict[tuple[float, float], set[tuple[float, float]]] = defaultdict(set)
        for number, row in enumerate(rows, 1):
            if len(row) != len(FULL_QTF_COLUMNS):
                raise ValueError(
                    f"row {number} has {len(row)} values, not {len(FULL_QTF_COLUMNS)}"
                )
            period_1, period_2, x, y = row[:4]
            directions = (x % 360, y % 360)
            if period_1 < 0 or period_2 < 0:
                raise ValueError(f"row {number}: periods must not be negative")
            if (period_1, period_2) in pairs[directions]:
                raise ValueError(f"row {number} repeats an earlier pair")
            pairs[directions].add((period_1, period_2))
        # Orcina allows unidirectional tables (only equal direction pairs).
        # Once any row couples two directions, every ordered pair is needed.
        headings = {d for pair in pairs for d in pair}
        bidirectional = any(d1 != d2 for d1, d2 in pairs)
        if bidirectional and len(pairs) != len(headings) ** 2:
            raise ValueError("full QTFs need every ordered direction pair")
        for (direction_1, direction_2), found in pairs.items():
            periods = {p for pair in found for p in pair}
            lower = {(a, b) for a in periods for b in periods if b <= a}
            upper = {(b, a) for a, b in lower}
            if found not in (lower, upper, lower | upper):
                raise ValueError(
                    f"directions {direction_1:g}, {direction_2:g}: give every pair of "
                    "periods, or the whole upper or lower triangle"
                )
        # The vessel type supplies the units only at apply time. Reject
        # tables inconsistent under both conventions even before that.
        try:
            cls._check_phases(rows, "degrees")
        except ValueError as degrees_error:
            try:
                cls._check_phases(rows, "radians")
            except ValueError:
                raise degrees_error from None
        return rows

    @staticmethod
    def _check_phases(rows: list[list[float]], units: str) -> None:
        """Check validated finite QTF rows in degrees or radians, headings in degrees."""
        if units not in ("degrees", "radians"):
            raise ValueError(f"Unknown RAOPhaseUnitsConvention {units!r}")
        half_turn = math.pi if units == "radians" else 180.0
        seen = {}
        for number, row in enumerate(rows, 1):
            a, b, x, y = row[:4]
            x, y = x % 360, y % 360
            reverse = seen.get((b, a, y, x))
            values = []
            for i, (dof, amplitude, phase) in enumerate(zip(DOFS, row[4::2], row[5::2])):
                if a == b and x == y and amplitude and abs(math.remainder(phase, half_turn)) > 1e-6:
                    raise ValueError(
                        f"row {number}: {dof.lower()} mean drift must have phase "
                        f"0 or {half_turn:g} {units}, got {phase:g}"
                    )
                value = cmath.rect(amplitude, phase * math.pi / half_turn)
                if reverse and not cmath.isclose(value, reverse[i].conjugate(), abs_tol=1e-12):
                    raise ValueError(f"row {number}: {dof} reciprocal QTFs must be conjugates")
                values.append(value)
            seen[a, b, x, y] = values

    @model_validator(mode="after")
    def _full_qtf_data_only_for_full_qtfs(self) -> "VesselTypeWaveDrift":
        if self.method == "newman" and (
            self.cutoff_period is not None or self.full_qtfs is not None
        ):
            raise ValueError("cutoff_period and full_qtfs need method 'full_qtf'")
        return self

    def apply(self, properties: dict[str, Any], vessel_type: str) -> dict[str, Any]:
        """Return vessel type properties with the drift data written into them."""
        draughts = properties.get("Draughts")
        if not isinstance(draughts, list) or not draughts:
            raise ValueError(f"{vessel_type}: wave_drift needs Draughts in properties")
        selected = [
            i for i, d in enumerate(draughts)
            if self.draught is None or d.get("Name") == self.draught
        ]
        if not selected:
            raise ValueError(f"{vessel_type}: no draught named {self.draught!r}")
        units = properties.get("RAOPhaseUnitsConvention", "degrees")
        result = dict(properties)
        result["Draughts"] = [
            self._apply_to_draught(d, vessel_type, units) if i in selected else d
            for i, d in enumerate(draughts)
        ]
        return result

    def _apply_to_draught(self, draught: dict[str, Any], vessel_type: str, units: str) -> dict[str, Any]:
        block = deepcopy(draught.get("WaveDrift")) or {}
        label = f"{vessel_type}, draught {draught.get('Name')!r}"
        if self.qtf_origin is not None:
            block["RAOOrigin"] = list(self.qtf_origin)
        if self.method == "full_qtf":
            block.pop("RAOs", None)  # mean drift rows: hidden under full QTFs
            if self.full_qtfs is not None:
                for key in [k for k in block if _is_full_qtf_key(k)]:
                    del block[key]
            if self.cutoff_period is not None:
                # Written before the table, as in OrcaFlex's own files.
                block = {
                    **{k: v for k, v in block.items() if not _is_full_qtf_key(k)},
                    "QTFCutoffPeriod": self.cutoff_period,
                    **{k: v for k, v in block.items() if _is_full_qtf_key(k)},
                }
            if self.full_qtfs is not None:
                block[FULL_QTF_KEY] = [list(row) for row in self.full_qtfs]
            if not any(_is_full_qtf_key(k) and v for k, v in block.items()):
                raise ValueError(
                    f"{label}: method 'full_qtf' has no QTF rows; give full_qtfs "
                    "(mean drift QTFs alone suit only 'newman')"
                )
            for key, rows in block.items():
                if _is_full_qtf_key(key):
                    if self.full_qtfs is None:
                        rows = VesselTypeWaveDrift(method="full_qtf", full_qtfs=rows).full_qtfs
                    self._check_phases(rows, units)
        elif not block.get("RAOs"):
            raise ValueError(f"{label}: method 'newman' needs mean drift QTFs in WaveDrift")
        result = {
            k: v for k, v in draught.items()
            if k not in ("WaveDriftQTFMethod", "WaveDrift")
        }
        # The method decides which data the block may hold, so it comes first.
        result["WaveDriftQTFMethod"] = METHOD_NAMES[self.method]
        result["WaveDrift"] = block
        return result


def _is_full_qtf_key(key: str) -> bool:
    return "RAOPeriodOrFrequency1" in key


class VesselSlowDrift(_Strict):
    """Second-order effects included in a vessel's calculated motion.

    Attributes:
        drift_load: Wave drift load (2nd order).
        drift_damping: Wave drift damping.
        manoeuvring_load: Manoeuvring load (Munk moment) on the slow motion.
        calculation_mode: ``Filtering``, or ``QTF modification`` where a long
            slender hull shows unrealistic roll under filtering.
        motion_treated_as: How the vessel motion splits into slow drift and wave
            motion.
        dividing_period: Splits a mixed motion (s): longer is slow drift, shorter is
            wave motion. Choose it between the longest wave period and the
            shortest mooring period.
    """

    drift_load: bool = True
    drift_damping: bool = True
    manoeuvring_load: bool = True
    calculation_mode: Literal["Filtering", "QTF modification"] = "Filtering"
    motion_treated_as: Literal[
        "Both low and wave frequency", "Low frequency", "Wave frequency"
    ] = "Both low and wave frequency"
    dividing_period: StrictFloat | None = Field(default=None, gt=0)

    @model_validator(mode="after")
    def _dividing_period_goes_with_mixed_motion(self) -> "VesselSlowDrift":
        mixed = self.motion_treated_as == "Both low and wave frequency"
        if mixed and self.dividing_period is None:
            raise ValueError(
                "dividing_period is needed when the motion is both low and wave frequency"
            )
        if not mixed and self.dividing_period is not None:
            raise ValueError(
                "dividing_period applies only to motion_treated_as "
                "'Both low and wave frequency'"
            )
        return self

    def apply(self, properties: dict[str, Any], vessel: str) -> dict[str, Any]:
        """Return vessel properties with the slow-drift settings written last."""
        motion = str(properties.get("PrimaryMotion", ""))
        if not motion.startswith("Calculated"):
            raise ValueError(
                f"{vessel}: slow_drift acts only on a calculated motion; "
                f"PrimaryMotion is {motion or 'not set'!r}"
            )
        native: dict[str, Any] = {
            "IncludeWaveDriftLoad2ndOrder": self.drift_load,
            "IncludeWaveDriftDamping": self.drift_damping,
            "IncludeManoeuvringLoad": self.manoeuvring_load,
            "PrimaryMotionIsTreatedAs": self.motion_treated_as,
        }
        if self.dividing_period is not None:
            native["PrimaryMotionDividingPeriod"] = self.dividing_period
        native["CalculationMode"] = self.calculation_mode
        kept = {
            k: v for k, v in properties.items()
            if k not in native and k != "PrimaryMotionDividingPeriod"
        }
        return {**kept, **native}
