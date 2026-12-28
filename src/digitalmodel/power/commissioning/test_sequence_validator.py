"""Commissioning validator — FAT/SAT/IST test sequence generator.

Generates structured test sequences for power system commissioning phases
(Factory Acceptance Test, Site Acceptance Test, Integrated Systems Test),
validates results against expected sequences, and produces punch lists.
"""

import csv
import re
from dataclasses import dataclass
from datetime import datetime, time, timedelta
from decimal import MAX_EMAX, MAX_PREC, MIN_EMIN, Decimal, InvalidOperation, localcontext
from enum import Enum

from digitalmodel.common import validate

# ISO 8601 extended forms accepted for result timestamps: YYYY-MM-DD, optionally
# followed by T or a space and HH[:MM[:SS[.fff]]] with an optional zone, or a time alone.
_DATE = re.compile(r"(\d{4}-\d{2}-\d{2})(?:[T ](.+))?", re.ASCII | re.DOTALL)
# Check the offset fields before fromisoformat can normalize e.g. +00:60.
_CLOCK = re.compile(
    r"\d{2}(?::(\d{2})(?::(\d{2})(?:[.,](\d{1,6}))?)?)?"
    r"(?:Z|[+-](?:[01]\d|2[0-3]):[0-5]\d)?",
    re.ASCII,
)


class CommissioningPhase(str, Enum):
    """Commissioning test phases."""

    FAT = "fat"  # Factory Acceptance Test
    SAT = "sat"  # Site Acceptance Test
    IST = "ist"  # Integrated Systems Test


@dataclass
class TestStep:
    """A single test step in a commissioning sequence."""

    step_id: str
    phase: CommissioningPhase
    description: str
    preconditions: list[str]
    action: str
    acceptance_criteria: str
    dependencies: list[str]  # step_ids that must pass first


@dataclass
class TestResult:
    """Result of executing a test step.

    Use an ISO date or datetime, a same-day clock time, or MM/DD/YYYY
    for timestamp. A date alone does not establish order within a day.
    """

    step_id: str
    status: str  # "pass" | "fail" | "not_run"
    actual_value: str
    notes: str
    timestamp: str


_VALID_SEVERITIES = {"critical", "major", "minor"}


@dataclass
class PunchItem:
    """An outstanding item from failed or incomplete tests."""

    step_id: str
    description: str
    phase: CommissioningPhase
    severity: str  # "critical" | "major" | "minor"
    action_required: str

    def __post_init__(self):
        if self.severity not in _VALID_SEVERITIES:
            raise ValueError(
                f"severity must be one of {_VALID_SEVERITIES}, got '{self.severity}'"
            )


# Phase-specific step templates
_FAT_TEMPLATES = [
    ("insulation_resistance", "Insulation resistance test", ["power_off"], "Apply 1kV DC for 60s", "R >= 100 MOhm"),
    ("hi_pot", "High potential test", ["insulation_resistance_pass"], "Apply test voltage per IEC 62271", "No breakdown"),
    ("relay_settings", "Protection relay settings verification", ["power_off"], "Inject test currents", "Trip times within tolerance"),
    ("breaker_trip", "Circuit breaker trip test", ["relay_settings_verified"], "Trigger trip signal", "Breaker opens within spec"),
    ("control_logic", "Control logic functional test", ["breaker_trip_pass"], "Exercise all control sequences", "All sequences execute correctly"),
]

_SAT_TEMPLATES = [
    ("cable_megger", "Cable megger test", ["cables_terminated"], "Apply 1kV DC megger", "R >= 1 MOhm per km"),
    ("grounding_continuity", "Grounding continuity test", ["grounding_installed"], "Measure ground resistance", "R <= 1 Ohm"),
    ("phase_rotation", "Phase rotation verification", ["cables_connected"], "Measure phase sequence", "ABC sequence confirmed"),
    ("protection_coordination", "Protection coordination test", ["relay_settings_verified"], "Inject fault currents", "Correct trip sequence"),
    ("functional_interlock", "Functional interlock test", ["protection_coordination_pass"], "Exercise all interlocks", "All interlocks function"),
]

_IST_TEMPLATES = [
    ("load_test", "Load test", ["all_systems_energized"], "Apply rated load for 4h", "No overheating or trips"),
    ("failover", "Failover test", ["load_test_pass"], "Simulate primary failure", "Backup assumes load within spec"),
    ("scada_integration", "SCADA integration test", ["communications_verified"], "Monitor all points", "All SCADA points respond"),
    ("emergency_shutdown", "Emergency shutdown test", ["scada_integration_pass"], "Trigger ESD", "System shuts down safely"),
    ("performance_verification", "Performance verification", ["load_test_pass", "failover_pass"], "Run 24h performance test", "KPIs within targets"),
]

_PHASE_TEMPLATES = {
    CommissioningPhase.FAT: _FAT_TEMPLATES,
    CommissioningPhase.SAT: _SAT_TEMPLATES,
    CommissioningPhase.IST: _IST_TEMPLATES,
}


class CommissioningSequenceGenerator:
    """Generates structured test sequences for commissioning phases."""

    def __init__(self, system_config: dict):
        self._config = system_config
        self._subsystems = system_config.get("subsystems", [])

    def generate_sequence(self, phase: CommissioningPhase) -> list[TestStep]:
        """Generate ordered test steps for a commissioning phase."""
        templates = _PHASE_TEMPLATES[phase]
        prefix = phase.value.upper()
        steps = []
        id_map: dict[str, str] = {}  # template_name -> step_id

        for i, (name, desc, preconditions, action, criteria) in enumerate(templates, 1):
            step_id = f"{prefix}-{i:03d}"
            id_map[name] = step_id

        # Build steps with resolved dependencies
        for i, (name, desc, preconditions, action, criteria) in enumerate(templates, 1):
            step_id = f"{prefix}-{i:03d}"
            deps = []
            # Link to previous step if index > 0
            if i > 1:
                prev_name = templates[i - 2][0]
                deps.append(id_map[prev_name])

            steps.append(
                TestStep(
                    step_id=step_id,
                    phase=phase,
                    description=desc,
                    preconditions=preconditions,
                    action=action,
                    acceptance_criteria=criteria,
                    dependencies=deps,
                )
            )

        # Add per-subsystem steps
        base_idx = len(templates) + 1
        for j, subsystem in enumerate(self._subsystems):
            step_id = f"{prefix}-{base_idx + j:03d}"
            steps.append(
                TestStep(
                    step_id=step_id,
                    phase=phase,
                    description=f"{subsystem} commissioning check",
                    preconditions=[],
                    action=f"Verify {subsystem} per specifications",
                    acceptance_criteria=f"{subsystem} meets acceptance criteria",
                    dependencies=[steps[-1].step_id] if steps else [],
                )
            )

        return steps

    def generate_all_phases(self) -> dict[CommissioningPhase, list[TestStep]]:
        """Generate test sequences for all commissioning phases."""
        return {phase: self.generate_sequence(phase) for phase in CommissioningPhase}

    def validate_dependencies(self, steps: list[TestStep]) -> list[str]:
        """Validate that all dependency references are valid. Returns error strings."""
        valid_ids = {s.step_id for s in steps}
        errors = []
        for step in steps:
            for dep in step.dependencies:
                if dep not in valid_ids:
                    errors.append(
                        f"Step {step.step_id} references unknown dependency '{dep}'"
                    )
        return errors


_REQUIRED_CSV_COLUMNS = {"step_id", "status", "actual_value", "notes", "timestamp"}
_STATUSES = ("pass", "fail", "not_run")
_OHMS_PER_UNIT = {"Ohm": 1, "kOhm": 10**3, "MOhm": 10**6, "GOhm": 10**9}
_NUMBER = r"[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][+-]?[0-9]+)?"
_UNIT = "(" + "|".join(_OHMS_PER_UNIT) + ")"
# Only a bare inclusive limit is judged; e.g. "R >= 1 MOhm per km" needs a length and stays advisory.
_RESISTANCE_CRITERION = re.compile(rf"R (>=|<=) ({_NUMBER}) {_UNIT}")
_RESISTANCE_READING = re.compile(rf"\s*({_NUMBER}) ?{_UNIT}\s*")


def _display(value: object, *, quoted: bool = True) -> str:
    """Keep diagnostics and punch items usable beyond Python's integer digit limit."""
    try:
        return repr(value) if quoted else str(value)
    except ValueError:
        return f"<{type(value).__name__}>"


def _ohms(name: str, number: str, unit: str) -> Decimal:
    """Return a finite, nonnegative resistance in ohms, scaled to the unit without rounding.

    The default Decimal context rounds a product to 28 digits, which would put a
    29-digit reading just below a limit onto the limit; the widest context keeps it exact.
    The sign is checked on the Decimal too, since a float check rounds -1e-400 to -0.0.
    Both the written exponent and the normalized value must be in range.
    """
    if not isinstance(number, str):
        raise ValueError(f"{name} must be numeric text")
    try:
        value = Decimal(number)
    except InvalidOperation as exc:
        raise ValueError(f"{name} is out of range, got {number!r}") from exc
    # Decimal can store a subnormal, and a leading 10 can mask an excessive
    # negative exponent on normalization. MAX_EMAX consists entirely of nines.
    exponent = number.lower().partition("e")[2].lstrip("+-0")
    if len(exponent) > len(str(MAX_EMAX)) or value.adjusted() < MIN_EMIN:
        raise ValueError(f"{name} is out of range, got {number!r}")
    validate.non_negative(name, value)
    if value < 0:
        raise ValueError(f"{name} must be finite and nonnegative, got {number!r}")
    with localcontext() as ctx:
        ctx.prec, ctx.Emax, ctx.Emin = MAX_PREC, MAX_EMAX, MIN_EMIN
        ctx.clamp = 0
        return value * _OHMS_PER_UNIT[unit]


class TestResultsValidator:
    """Validates test results against an expected test sequence."""

    def __init__(self, sequence: list[TestStep]):
        self._sequence = sequence
        self._step_map = {s.step_id: s for s in sequence}

    def _assess(self, step: TestStep, r: TestResult) -> tuple[str | None, str | None, bool]:
        """Return (effective status, error, overridden by the resistance criterion).

        Accepts status "pass", "fail" or "not_run"; any other status is an error
        and counts nowhere. A "pass" on a step whose criterion is "R >= x <unit>"
        or "R <= x <unit>" (units Ohm, kOhm, MOhm, GOhm; limit inclusive) becomes
        "fail" when the reading misses the limit or is not a finite, nonnegative
        "<number> <unit>" text. Elsewhere the stated status stands; a non-text
        reading (e.g. None from a short CSV row) is then only reported as an error.
        """
        status = r.status.strip().lower() if isinstance(r.status, str) else None
        if status not in _STATUSES:
            return None, f"Step {r.step_id}: unknown status {_display(r.status)}", False
        criteria = step.acceptance_criteria
        criterion = _RESISTANCE_CRITERION.fullmatch(criteria) if isinstance(criteria, str) else None
        if not isinstance(r.actual_value, str):
            error = f"Step {r.step_id}: actual_value must be text, got {_display(r.actual_value)}"
            if status == "pass" and criterion is not None:
                return "fail", f"{error} for {criteria!r}", True
            return status, error, False
        if status != "pass" or criterion is None:
            return status, None, False
        try:
            reading = _RESISTANCE_READING.fullmatch(r.actual_value)
            if reading is None:
                raise ValueError(f"reading must be '<number> <unit>', got {r.actual_value!r}")
            actual = _ohms("actual_value", *reading.groups())
        except ValueError as exc:
            return "fail", f"Step {r.step_id}: {exc} for {step.acceptance_criteria!r}", True
        limit = _ohms("acceptance limit", criterion[2], criterion[3])
        met = actual >= limit if criterion[1] == ">=" else actual <= limit
        return ("pass", None, False) if met else ("fail", None, True)

    def load_results_csv(self, filepath: str) -> list[TestResult]:
        """Load test results from a CSV file."""
        with open(filepath, newline="") as f:
            reader = csv.DictReader(f)
            columns = set(reader.fieldnames or [])
            missing = _REQUIRED_CSV_COLUMNS - columns
            if missing:
                raise ValueError(f"CSV missing columns: {sorted(missing)}")
            return [
                TestResult(
                    step_id=row["step_id"],
                    status=row["status"],
                    actual_value=row["actual_value"],
                    notes=row["notes"],
                    timestamp=row["timestamp"],
                )
                for row in reader
            ]

    @staticmethod
    def _unique(results: list[TestResult]) -> dict[str, TestResult]:
        by_id = {}
        for result in results:
            if result.step_id in by_id:
                raise ValueError(f"duplicate result for {result.step_id}")
            by_id[result.step_id] = result
        return by_id

    @staticmethod
    def _span(text: str):
        """Return (earliest instant, resolution, dated) of a date, datetime or time.

        Accept calendar dates (YYYY-MM-DD or MM/DD/YYYY), bare clocks,
        and ISO dates with a clock and optional Z or ±HH:MM (00–23 hours,
        00–59 minutes). Only dated clocks may have an offset.
        The resolution is the unit of the last field given: a date alone covers
        its whole day, ``09:00`` covers a minute and ``09:00:00.5`` a tenth of a
        second. Return None for text that is not one of these forms.
        """
        if not isinstance(text, str):
            return None
        text = text.strip()
        if "/" in text:
            try:
                return datetime.strptime(text, "%m/%d/%Y"), timedelta(days=1), True
            except ValueError:
                return None
        dated = _DATE.fullmatch(text)
        date_part, clock_text = dated.groups() if dated else (None, text)
        clock = None if clock_text is None else _CLOCK.fullmatch(clock_text)
        if clock_text is not None and clock is None:
            return None
        if clock is None:
            resolution = timedelta(days=1)
        elif clock.group(3):
            resolution = timedelta(seconds=10.0 ** -len(clock.group(3)))
        elif clock.group(2):
            resolution = timedelta(seconds=1)
        elif clock.group(1):
            resolution = timedelta(minutes=1)
        else:
            resolution = timedelta(hours=1)
        try:
            if date_part is None:
                start = datetime.combine(datetime.min.date(), time.fromisoformat(text))
                if start.tzinfo is not None:
                    return None  # a time zone without a date has no defined instant
            else:
                start = datetime.fromisoformat(text)
        except ValueError:
            return None
        return start, resolution, date_part is not None

    @classmethod
    def _earlier(cls, first: str, second: str) -> bool | None:
        """Return None for two date-only entries on the same day.

        Otherwise require the whole first period to precede the second.
        Mixed precision, including a date paired with a clock reading on
        that date, does not establish strict order if the periods overlap.
        """
        a, b = cls._span(first), cls._span(second)
        if a is None or b is None:
            return False
        (start_a, res_a, dated_a), (start_b, _, dated_b) = a, b
        if a == b and res_a == timedelta(days=1):
            return None
        if dated_a != dated_b:  # a time of day alone cannot be placed against a date
            return False
        try:
            return start_a + res_a <= start_b
        except (TypeError, OverflowError):  # naive against aware, or past datetime.max
            return False

    def validate(self, results: list[TestResult]) -> dict:
        """Validate results against expected sequence.

        A blocked pass counts as not_run and names the unmet dependency.
        Duplicate step IDs raise ValueError. Two date-only entries on the
        same day retain their reported passes with an order warning.
        Earlier dates establish order and reversed dates block the pass.
        When either entry includes a time, strict order is required.
        """
        by_id = self._unique(results)
        errors = [f"Unknown step_id '{key}'" for key in by_id if key not in self._step_map]
        warnings = []
        credited = {}
        failed = not_run = 0
        # Follow the planned sequence, independent of CSV row order.
        for step in self._sequence:
            r = by_id.get(step.step_id)
            if r is None:
                not_run += 1
                continue
            status, error, _ = self._assess(step, r)
            if error:
                errors.append(error)
            if status == "pass":
                for dep in step.dependencies:
                    earlier = self._earlier(credited[dep], r.timestamp) if dep in credited else False
                    if earlier is None:
                        warnings.append(
                            f"Step {r.step_id}: order after {dep} not established from date alone"
                        )
                    elif not earlier:
                        errors.append(f"Step {r.step_id} requires an earlier pass for {dep}")
                        not_run += 1
                        break
                else:
                    credited[r.step_id] = r.timestamp
            elif status == "fail":
                failed += 1
            elif status == "not_run":
                not_run += 1

        return {
            "passed": len(credited),
            "failed": failed,
            "not_run": not_run,
            "errors": errors,
            "warnings": warnings,
        }

    def generate_punch_list(self, results: list[TestResult]) -> list[PunchItem]:
        """Generate a critical punch item for each failed result, including a
        "pass" whose reading misses its resistance criterion."""
        punch_items = []
        for r in self._unique(results).values():
            step = self._step_map.get(r.step_id)
            if step is None:
                continue
            status, _, overridden = self._assess(step, r)
            if status != "fail":
                continue
            description = f"{step.description}: {_display(r.actual_value, quoted=False)}"
            if overridden:
                description += f" (criterion: {step.acceptance_criteria})"
            punch_items.append(
                PunchItem(
                    step_id=r.step_id,
                    description=description,
                    phase=step.phase,
                    severity="critical",
                    action_required=f"Investigate and retest: {r.notes}" if r.notes else "Investigate and retest",
                )
            )
        return punch_items

    def export_punch_list_csv(self, punch_items: list[PunchItem], filepath: str) -> None:
        """Export punch list to CSV file."""
        fieldnames = ["step_id", "description", "phase", "severity", "action_required"]
        with open(filepath, "w", newline="") as f:
            writer = csv.DictWriter(f, fieldnames=fieldnames)
            writer.writeheader()
            for item in punch_items:
                writer.writerow({
                    "step_id": item.step_id,
                    "description": item.description,
                    "phase": item.phase.value,
                    "severity": item.severity,
                    "action_required": item.action_required,
                })

    def export_punch_list_markdown(self, punch_items: list[PunchItem]) -> str:
        """Export punch list as a markdown table string."""
        lines = [
            "| Step ID | Description | Phase | Severity | Action Required |",
            "|---------|-------------|-------|----------|-----------------|",
        ]
        for item in punch_items:
            lines.append(
                f"| {item.step_id} | {item.description} | {item.phase.value} | "
                f"{item.severity} | {item.action_required} |"
            )
        return "\n".join(lines)
