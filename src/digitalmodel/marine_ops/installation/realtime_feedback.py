"""Real-time motion feedback data models (Phase 3 — design only).

Defines the data model and criteria checker for real-time MRU data
ingestion and go/no-go decision making during installation operations.
Dashboard UI is deferred — this module provides the computation layer.

References:
    DNV-ST-N001 (2021) -- Marine Operations and Marine Warranty
"""
from __future__ import annotations

import math

import numpy as np
from dataclasses import dataclass, field
from datetime import datetime
from enum import Enum

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite
from .models import GoNoGoState, InstallationPhase, InstallationCriteria


#: Fewest readings from which the buffer computes a significant heave.
MIN_READINGS_FOR_STATISTICS = 10


@dataclass
class MRUReading:
    """Single MRU/IMU measurement sample.

    Attributes
    ----------
    timestamp : datetime
        Measurement time.
    heave_m : float
        Heave displacement [m].
    roll_deg : float
        Roll angle [deg].
    pitch_deg : float
        Pitch angle [deg].
    surge_m : float
        Surge displacement [m].
    sway_m : float
        Sway displacement [m].
    yaw_deg : float
        Yaw angle [deg].
    """

    timestamp: datetime
    heave_m: float = 0.0
    roll_deg: float = 0.0
    pitch_deg: float = 0.0
    surge_m: float = 0.0
    sway_m: float = 0.0
    yaw_deg: float = 0.0


@dataclass
class MRUBuffer:
    """Rolling buffer of MRU readings for statistical processing.

    Attributes
    ----------
    window_seconds : float
        Duration of the rolling window [s].
    readings : list[MRUReading]
        Buffered readings within the window.
    """

    window_seconds: float = 1200.0  # 20 minutes default
    readings: list[MRUReading] = field(default_factory=list)

    def add(self, reading: MRUReading) -> None:
        """Add a reading and trim old data outside the window."""
        self.readings.append(reading)
        cutoff = reading.timestamp.timestamp() - self.window_seconds
        self.readings = [
            r for r in self.readings
            if r.timestamp.timestamp() >= cutoff
        ]

    def significant_heave(self) -> float:
        """Significant single-amplitude heave from the buffer, 2 * std [m].

        Uses the same basis as the planning path
        (``crane_tip_significant_motion``, 2*sqrt(m0)) and as
        ``InstallationCriteria.max_crane_tip_heave_m`` (single amplitude).
        The significant double amplitude would be 4 * std. The buffer
        returned 4 * std until #6249, twice the value the limit is set for.
        """
        if len(self.readings) < MIN_READINGS_FOR_STATISTICS:
            return 0.0
        heaves = np.array([r.heave_m for r in self.readings])
        return 2.0 * float(np.std(heaves))

    def max_roll(self) -> float:
        """Maximum roll in buffer [deg]."""
        if not self.readings:
            return 0.0
        return max(abs(r.roll_deg) for r in self.readings)

    def max_pitch(self) -> float:
        """Maximum pitch in buffer [deg]."""
        if not self.readings:
            return 0.0
        return max(abs(r.pitch_deg) for r in self.readings)


@dataclass
class CriteriaExceedance:
    """Record of a criteria exceedance event."""

    timestamp: datetime
    criterion: str
    measured_value: float
    allowable_value: float
    phase: InstallationPhase


@dataclass
class InstallationStateMachine:
    """Go/no-go state machine for installation operations.

    Tracks the current installation phase and decision state,
    with history of state transitions and exceedances.
    """

    current_phase: InstallationPhase = InstallationPhase.LIFT_OFF
    current_state: GoNoGoState = GoNoGoState.NO_GO
    criteria: InstallationCriteria = field(default_factory=InstallationCriteria)
    exceedances: list[CriteriaExceedance] = field(default_factory=list)
    state_history: list[tuple[datetime, GoNoGoState, InstallationPhase]] = field(
        default_factory=list
    )

    def check_criteria(self, buffer: MRUBuffer) -> GoNoGoState:
        """Evaluate current motions against criteria.

        Parameters
        ----------
        buffer : MRUBuffer
            Rolling buffer of MRU measurements. Accepted domain: each
            timestamp is a ``datetime`` that converts to a finite POSIX time
            (``pd.NaT`` does not), times strictly increase and none is later
            than now; heave, roll and pitch pass ``validate.finite``. Any other
            reading gives NO_GO with an ``invalid_mru_reading`` exceedance.

        Returns
        -------
        GoNoGoState
            Current go/no-go state.
        """
        now = datetime.now()
        # A missing, date-only, time-only or NaN timestamp cannot be placed in
        # the window. Refuse it before trimming, so the refusal is recorded as
        # NO_GO and an earlier GO does not stay in force.
        # pandas NaT is a datetime whose timestamp() raises ValueError, and an
        # out-of-order reading could be trimmed away unseen. Convert every
        # timestamp and check the strict order before trimming.
        try:
            if any(not isinstance(r.timestamp, datetime) for r in buffer.readings):
                raise TypeError("timestamp must be a datetime")
            stamps = [finite("timestamp", r.timestamp.timestamp()) for r in buffer.readings]
        except (TypeError, ValueError, OverflowError, OSError):
            stamps = None
        if stamps is None or any(not a < b for a, b in zip(stamps, stamps[1:])):
            self.exceedances.append(self._invalid_reading(now))
            return self._set_state(GoNoGoState.NO_GO, now)
        cutoff = now.timestamp() - buffer.window_seconds
        buffer.readings = [r for r, t in zip(buffer.readings, stamps) if t >= cutoff]
        # Too few readings gave a significant heave of 0.0 and so GO with no
        # data, and max() dropped a NaN roll or pitch after the first reading.
        # Both now give NO_GO with the reason recorded as an exceedance.
        refusal = self._data_refusal(buffer, now)
        if refusal is not None:
            self.exceedances.append(refusal)
            return self._set_state(GoNoGoState.NO_GO, now)
        sig_heave = buffer.significant_heave()
        # Heave is measured at the tip. Use interval slopes and the same
        # single-amplitude convention (2 sigma) as the planning check.
        times = [r.timestamp.timestamp() for r in buffer.readings]
        heaves = [float(r.heave_m) for r in buffer.readings]
        velocity = 2.0 * float(np.std(np.diff(heaves) / np.diff(times)))

        exceedance_found = False

        if not within_limit(sig_heave, self.criteria.max_crane_tip_heave_m):
            self.exceedances.append(CriteriaExceedance(
                timestamp=now,
                criterion="significant_heave_single_amplitude",
                measured_value=sig_heave,
                allowable_value=self.criteria.max_crane_tip_heave_m,
                phase=self.current_phase,
            ))
            exceedance_found = True

        if not within_limit(velocity, self.criteria.max_crane_tip_velocity_m_s):
            self.exceedances.append(CriteriaExceedance(
                now, "significant_tip_velocity", velocity,
                self.criteria.max_crane_tip_velocity_m_s, self.current_phase,
            ))
            exceedance_found = True

        # Angle between the rotated vertical and gravity, at each instant.
        max_tilt = max(
            math.degrees(math.acos(math.cos(math.radians(r.roll_deg))
                                   * math.cos(math.radians(r.pitch_deg))))
            for r in buffer.readings
        )
        if not within_limit(max_tilt, self.criteria.max_tilt_deg):
            self.exceedances.append(CriteriaExceedance(
                timestamp=now,
                criterion="tilt",
                measured_value=max_tilt,
                allowable_value=self.criteria.max_tilt_deg,
                phase=self.current_phase,
            ))
            exceedance_found = True

        if exceedance_found:
            new_state = GoNoGoState.NO_GO
        elif sig_heave > 0.8 * self.criteria.max_crane_tip_heave_m:
            new_state = GoNoGoState.MARGINAL
        else:
            new_state = GoNoGoState.GO

        return self._set_state(new_state, now)

    def _set_state(self, new_state: GoNoGoState, now: datetime) -> GoNoGoState:
        if new_state != self.current_state:
            self.state_history.append((now, new_state, self.current_phase))
            self.current_state = new_state
        return new_state

    def _data_refusal(self, buffer: MRUBuffer, now: datetime) -> CriteriaExceedance | None:
        """The exceedance that blocks a decision on ``buffer``, or None when it is usable."""
        count = len(buffer.readings)
        if count < MIN_READINGS_FOR_STATISTICS:
            return CriteriaExceedance(
                timestamp=now, criterion="insufficient_mru_data",
                measured_value=float(count),
                allowable_value=float(MIN_READINGS_FOR_STATISTICS),
                phase=self.current_phase,
            )
        previous = -math.inf
        for reading in buffer.readings:
            stamp = reading.timestamp.timestamp()
            if not previous < stamp <= now.timestamp():
                return self._invalid_reading(now)
            try:
                for name in ("heave_m", "roll_deg", "pitch_deg"):
                    finite(name, getattr(reading, name))
            except (TypeError, ValueError):
                return self._invalid_reading(now)
            previous = stamp
        return None

    def _invalid_reading(self, now: datetime) -> CriteriaExceedance:
        return CriteriaExceedance(
            timestamp=now, criterion="invalid_mru_reading",
            measured_value=float("nan"), allowable_value=float("nan"),
            phase=self.current_phase,
        )

    def advance_phase(self, next_phase: InstallationPhase) -> None:
        """Advance to the next installation phase."""
        self.current_phase = next_phase
        self.state_history.append(
            (datetime.now(), self.current_state, next_phase)
        )
