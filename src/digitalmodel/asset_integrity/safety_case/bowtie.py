"""Bow-tie model with LOPA barrier credit and the required SIL of a new SIF (#3841).

One top event sits between threats (left) and consequences (right). Preventive
barriers sit on threat paths; mitigative barriers sit on consequence paths.

LOPA arithmetic (CCPS 2001, Layer of Protection Analysis, chapter 7; IEC
61511-3:2016 Annex F method), all frequencies per year:

    threat path        f_i   = F_i x prod(PFD of credited preventive barriers)
    top event          f_top = sum(f_i); share_i = f_i / f_top
    consequence path   f_c   = sum(f_i x prod(mitigative PFDs credited on i))
                               x prod(conditional modifiers)
    new SIF            PFD_req = f_tol / f_c(without the SIF)

Conditional modifiers (ignition, occupancy) are enabling conditions; they are
kept apart from barriers and never reported as barriers.

Credit rules (CCPS 2015, Guidelines for Initiating Events and Independent
Protection Layers, independence criteria):

* a barrier that shares an element ID with its threat's initiating cause is
  not credited;
* a BPCS layer is credited at no better than the cited IEC 61511-1 limit
  (``data/lopa_criteria.yml``);
* of barriers on one path that share an element ID, the lower credited PFD is
  credited first; a later barrier sharing an element with one already
  credited is reported as not credited, with the shared element named.
* mitigation cannot reuse a failed initiating element or an element already
  credited in prevention on the same threat.

The required SIL is the band of the required PFD from
``sil_analysis.classify_sil`` (lower edge inclusive). The SIF's own PFDavg
must still be no greater than the required PFD; ``SIFRequirement.check``
tests that, because a PFD in the same band may exceed the requirement.

The input boundary follows ``mah_register``: Pydantic, extra fields refused,
non-finite numbers refused, every number carries a basis. Values in the
examples and tests are invented inputs, not cited failure data.
"""

from __future__ import annotations

import json
import math
from dataclasses import dataclass, replace
from decimal import Decimal
from enum import Enum
from fractions import Fraction as _Rational
from pathlib import Path
from types import MappingProxyType
from typing import Annotated, Literal, Mapping

import yaml
from pydantic import (
    BaseModel,
    ConfigDict,
    Field,
    StringConstraints,
    field_serializer,
    field_validator,
    model_validator,
)

from digitalmodel.common import validate
from digitalmodel.foam_system.sizing import Citation
from digitalmodel.subsea.hipps.sil_analysis import (
    SIL,
    classify_sil,
    pfd_avg_1oo1,
    pfd_avg_1oo2,
)
from digitalmodel.technical_safety.criteria import _UniqueKeyLoader, validate_citation

from .mah_register import MajorAccidentHazard, Number

CRITERIA_PATH = Path(__file__).resolve().parent / "data" / "lopa_criteria.yml"
DEFAULT_CRITERIA = "iec_61511_1_2016"

Text = Annotated[str, StringConstraints(strip_whitespace=True, min_length=1)]
Frequency = Annotated[Number, Field(strict=True, gt=0, allow_inf_nan=False)]
Probability = Annotated[Number, Field(strict=True, gt=0, le=1, allow_inf_nan=False)]
Positive = Annotated[Number, Field(strict=True, gt=0, allow_inf_nan=False)]
Fraction = Annotated[Number, Field(strict=True, ge=0, le=1, allow_inf_nan=False)]


class _Model(BaseModel):
    model_config = ConfigDict(extra="forbid", frozen=True, revalidate_instances="always")


# -- criteria ---------------------------------------------------------------


class CitedLimit(_Model):
    """A positive limit and its mandatory citation sidecar."""

    value: Positive
    unit: Text
    citation: Citation

    _citation_valid = field_validator("citation")(validate_citation)


class LopaCriteria(_Model):
    """One edition of LOPA credit limits; status says whether it was verified."""

    standard: Text
    edition: Text
    status: Literal["unverified", "verified", "project"]
    values: Mapping[Literal["bpcs_max_rrf"], CitedLimit]

    @model_validator(mode="after")
    def check_values(self) -> LopaCriteria:
        if not self.values:
            raise ValueError("values must be non-empty")
        if self.values["bpcs_max_rrf"].value < 1:
            raise ValueError("bpcs_max_rrf must be >= 1 so 1 / RRF cannot exceed 1")
        for key, limit in self.values.items():
            if (limit.citation.standard, limit.citation.edition) != (
                self.standard,
                self.edition,
            ):
                raise ValueError(f"{key}: citation must match the edition")
        object.__setattr__(self, "values", MappingProxyType(dict(self.values)))
        return self

    @field_serializer("values")
    def serialize_values(self, values):
        return dict(values)

    def require(self, key: str) -> CitedLimit:
        if key not in self.values:
            raise ValueError(f"missing criterion {key!r} in {self.edition!r}")
        return self.values[key]

    @property
    def bpcs_min_pfd(self) -> float:
        """Lowest PFD creditable for a BPCS layer, 1 / RRF_max."""
        return 1.0 / self.require("bpcs_max_rrf").value


def load_lopa_criteria(
    key: str = DEFAULT_CRITERIA, path: Path | None = None
) -> LopaCriteria:
    """Load one exact edition key from the criteria file; no fallback."""
    payload = yaml.load(
        Path(path or CRITERIA_PATH).read_text(encoding="utf-8"),
        Loader=_UniqueKeyLoader,
    )
    if not isinstance(payload, dict) or payload.get("schema_version") != 1:
        raise ValueError("LOPA criteria schema_version must be 1")
    editions = payload.get("editions")
    if not isinstance(editions, dict) or key not in editions:
        raise ValueError(f"unknown LOPA criteria edition {key!r}")
    return LopaCriteria.model_validate(editions[key])


# -- input model ------------------------------------------------------------


class BarrierSide(str, Enum):
    PREVENTIVE = "preventive"
    MITIGATIVE = "mitigative"


class Threat(_Model):
    """Initiating event; ``initiating_elements`` are the IDs that fail to cause it."""

    threat_id: Text
    description: Text
    frequency_per_year: Frequency
    frequency_basis: Text
    initiating_elements: tuple[Text, ...] = ()


class ConditionalModifier(_Model):
    """Enabling condition (for example ignition probability), not a barrier."""

    name: Text
    probability: Probability
    basis: Text


class Consequence(_Model):
    consequence_id: Text
    description: Text
    modifiers: tuple[ConditionalModifier, ...] = ()
    tolerable_frequency_per_year: Frequency | None = None
    tolerable_basis: Text | None = None

    @model_validator(mode="after")
    def tolerable_needs_basis(self) -> Consequence:
        if (self.tolerable_frequency_per_year is None) != (
            self.tolerable_basis is None
        ):
            raise ValueError(
                "tolerable_frequency_per_year and tolerable_basis go together"
            )
        return self


class SIFReliability(_Model):
    """SIF PFDavg from IEC 61508-6 Annex B simplified equations (sil_analysis)."""

    architecture: Literal["1oo1", "1oo2"]
    lambda_du_per_hour: Positive
    proof_test_interval_hours: Positive
    beta: Fraction = 0.0

    @model_validator(mode="after")
    def check(self) -> SIFReliability:
        if self.architecture == "1oo1" and self.beta != 0.0:
            raise ValueError("beta applies to 1oo2 only")
        if not 0.0 < self.pfd_avg <= 1.0:
            raise ValueError(f"SIF PFDavg {self.pfd_avg:.3g} is outside (0, 1]")
        return self

    @property
    def pfd_avg(self) -> float:
        if self.architecture == "1oo1":
            return pfd_avg_1oo1(self.lambda_du_per_hour, self.proof_test_interval_hours)
        return pfd_avg_1oo2(
            self.lambda_du_per_hour, self.proof_test_interval_hours, self.beta
        )


class Barrier(_Model):
    """A barrier on one path; give exactly one of ``pfd`` or ``sif``."""

    barrier_id: Text
    name: Text
    side: BarrierSide
    path: Text
    pfd: Probability | None = None
    sif: SIFReliability | None = None
    pfd_basis: Text
    elements: tuple[Text, ...] = ()
    bpcs: bool = False

    @model_validator(mode="after")
    def one_pfd_source(self) -> Barrier:
        if (self.pfd is None) == (self.sif is None):
            raise ValueError(f"{self.barrier_id}: give exactly one of pfd or sif")
        return self

    @property
    def pfd_value(self) -> float:
        return self.pfd if self.pfd is not None else self.sif.pfd_avg


class BowTie(_Model):
    """One top event with its threats, consequences and barriers."""

    top_event: Text
    threats: Annotated[tuple[Threat, ...], Field(min_length=1)]
    consequences: Annotated[tuple[Consequence, ...], Field(min_length=1)]
    barriers: tuple[Barrier, ...] = ()

    @model_validator(mode="after")
    def check_ids_and_paths(self) -> BowTie:
        threat_ids = [t.threat_id for t in self.threats]
        consequence_ids = [c.consequence_id for c in self.consequences]
        ids = threat_ids + consequence_ids + [b.barrier_id for b in self.barriers]
        if len(ids) != len(set(ids)):
            raise ValueError("threat, consequence and barrier IDs must be unique")
        for barrier in self.barriers:
            allowed = (
                threat_ids
                if barrier.side is BarrierSide.PREVENTIVE
                else consequence_ids
            )
            if barrier.path not in allowed:
                kind = (
                    "threat"
                    if barrier.side is BarrierSide.PREVENTIVE
                    else "consequence"
                )
                raise ValueError(
                    f"{barrier.barrier_id}: path {barrier.path!r} is not a known "
                    f"{kind} for a {barrier.side.value} barrier"
                )
        return self

    @classmethod
    def from_file(cls, path: str | Path) -> BowTie:
        """Read YAML (duplicate keys refused) or ``.json`` (duplicate keys refused).

        Write YAML exponents with a decimal point (``1.0e-5``); YAML 1.1 reads
        ``1e-5`` as text, which the strict number fields refuse.
        """
        path = Path(path)
        text = path.read_text(encoding="utf-8")
        if path.suffix.lower() == ".json":

            def unique(pairs):
                keys = [k for k, _ in pairs]
                if len(keys) != len(set(keys)):
                    raise ValueError("duplicate JSON key")
                return dict(pairs)

            payload = json.loads(text, object_pairs_hook=unique)
        else:
            payload = yaml.load(text, Loader=_UniqueKeyLoader)
        return cls.model_validate(payload)


# -- results ----------------------------------------------------------------


@dataclass(frozen=True)
class BarrierCredit:
    """The common PFD is None when credit varies. Then each threat has its own entry."""

    barrier_id: str
    name: str
    side: BarrierSide
    path: str
    claimed_pfd: float
    credited_pfd: float | None
    capped: bool
    shared_elements: tuple[str, ...]
    conflicts_with: str | None
    reason: str
    credited_pfd_by_threat: tuple[tuple[str, float | None], ...] = ()
    #: Every credited barrier that holds one of ``shared_elements``.
    conflicting_barrier_ids: tuple[str, ...] = ()

    @property
    def credited(self) -> bool:
        return self.credited_pfd is not None


@dataclass(frozen=True)
class SIFCheck:
    pfd: float
    sil: SIL
    meets: bool


@dataclass(frozen=True)
class SIFRequirement:
    """Required PFD for a new SIF; ``sil`` is ``None`` when no SIF is needed."""

    tolerable_frequency_per_year: float
    frequency_without_sif_per_year: float
    required_pfd: float
    sif_needed: bool
    sil: SIL | None
    message: str

    def check(self, pfd: float) -> SIFCheck:
        """Check a finite PFD in (0, 1] against the target and the SIL 4 limit."""
        pfd = _finite_positive("pfd", pfd)
        sil = classify_sil(pfd).sil
        meets = self.required_pfd >= 1e-5 and pfd <= self.required_pfd
        return SIFCheck(pfd=pfd, sil=sil, meets=meets)


@dataclass(frozen=True)
class ThreatPath:
    threat_id: str
    initiating_frequency_per_year: float
    credited_barrier_ids: tuple[str, ...]
    frequency_per_year: float
    share: float

    @property
    def unprotected(self) -> bool:
        return not self.credited_barrier_ids


@dataclass(frozen=True)
class ConsequencePath:
    """Common barrier IDs and threats without any credited mitigation."""

    consequence_id: str
    top_event_frequency_per_year: float
    modifiers: tuple[ConditionalModifier, ...]
    modifier_product: float
    credited_barrier_ids: tuple[str, ...]
    frequency_per_year: float
    sif_requirement: SIFRequirement | None
    unprotected_threat_ids: tuple[str, ...]

    @property
    def unprotected(self) -> bool:
        """True if any contributing threat lacks credited mitigation."""
        return bool(self.unprotected_threat_ids)


@dataclass(frozen=True)
class BowTieResult:
    top_event: str
    top_event_frequency_per_year: float
    threats: tuple[ThreatPath, ...]
    consequences: tuple[ConsequencePath, ...]
    barrier_credits: tuple[BarrierCredit, ...]
    governing_threat_id: str
    criteria_label: str

    @property
    def unprotected_paths(self) -> tuple[str, ...]:
        """Threats without prevention and consequences with a gap in mitigation."""
        return tuple(t.threat_id for t in self.threats if t.unprotected) + tuple(
            c.consequence_id for c in self.consequences if c.unprotected
        )


# -- analysis ---------------------------------------------------------------


def _finite_positive(name: str, value: object) -> float:
    """Return ``value`` as a float; accept only a finite real scalar > 0.

    Python and NumPy integers and floats, Decimal and Fraction are accepted.
    Booleans, None, text, NaN, infinities, complex, masked values, dates,
    times and timedeltas (np.timedelta64 included) are refused with ValueError.
    """
    try:
        return validate.positive(name, value)
    except TypeError as exc:
        raise ValueError(f"{name} must be a real number: {exc}") from exc


def required_sif(
    tolerable_frequency_per_year: float, frequency_without_sif_per_year: float
) -> SIFRequirement:
    """PFD_req = f_tol / f_without (IEC 61511-3:2016 Annex F LOPA method)."""
    f_tol = _finite_positive("tolerable_frequency_per_year", tolerable_frequency_per_year)
    f_without = _finite_positive(
        "frequency_without_sif_per_year", frequency_without_sif_per_year
    )
    # Divide the shortest decimal forms of the two rates as exact rationals,
    # then round once to float. Binary division can put 1e-6 / 1e-4 just below
    # the inclusive SIL 1 edge. Decimal division would round to the caller's
    # active decimal context (precision and traps), so it is not used.
    pfd = float(_Rational(Decimal(repr(f_tol))) / _Rational(Decimal(repr(f_without))))
    if pfd >= 1.0:
        return SIFRequirement(
            tolerable_frequency_per_year,
            frequency_without_sif_per_year,
            pfd,
            False,
            None,
            "no SIF needed",
        )
    sil = classify_sil(pfd).sil
    if sil is SIL.NONE:
        message = (
            f"risk reduction {1.0 / pfd:.3g} needed, below the SIL 1 band "
            "(RRF 10 to 100); SIF PFDavg must be <= "
            f"{pfd}"
        )
    elif pfd < 1e-5:
        message = (
            f"required PFD {pfd} is beyond SIL 4 (PFD 1e-5 lower edge); "
            "one SIF cannot supply it, further layers are needed"
        )
    else:
        message = f"SIL {int(sil)} band; SIF PFDavg must be <= {pfd}"
    return SIFRequirement(
        tolerable_frequency_per_year,
        frequency_without_sif_per_year,
        pfd,
        True,
        sil,
        message,
    )


def _credit_path(
    barriers: list[Barrier],
    initiating_elements: tuple[str, ...],
    criteria: LopaCriteria,
    preventive_elements: Mapping[str, str] | None = None,
) -> dict[str, BarrierCredit]:
    bpcs_min = criteria.bpcs_min_pfd
    cap_label = criteria.require("bpcs_max_rrf").citation.label()
    out: dict[str, BarrierCredit] = {}
    candidates = []
    for index, barrier in enumerate(barriers):
        claimed = barrier.pfd_value
        shared = tuple(e for e in barrier.elements if e in initiating_elements)
        if shared:
            out[barrier.barrier_id] = BarrierCredit(
                barrier.barrier_id,
                barrier.name,
                barrier.side,
                barrier.path,
                claimed,
                None,
                False,
                shared,
                None,
                f"not credited: shares {', '.join(shared)} with the initiating cause",
            )
            continue
        capped = barrier.bpcs and claimed < bpcs_min
        effective = max(claimed, bpcs_min) if barrier.bpcs else claimed
        candidates.append((effective, index, barrier, capped))

    # Each consequence starts with the same upstream failures for this threat.
    used = dict(preventive_elements or {})
    for effective, _, barrier, capped in sorted(candidates, key=lambda c: c[:2]):
        shared = tuple(e for e in barrier.elements if e in used)
        if shared:
            # Attribute each shared element to the barrier that holds it.
            holders: dict[str, list[str]] = {}
            for element in shared:
                holders.setdefault(used[element], []).append(element)
            out[barrier.barrier_id] = BarrierCredit(
                barrier.barrier_id,
                barrier.name,
                barrier.side,
                barrier.path,
                barrier.pfd_value,
                None,
                capped,
                shared,
                ", ".join(holders),
                "not credited: shares "
                + " and ".join(
                    f"{', '.join(elements)} with credited {holder}"
                    for holder, elements in holders.items()
                ),
                conflicting_barrier_ids=tuple(holders),
            )
            continue
        for element in barrier.elements:
            used[element] = barrier.barrier_id
        reason = (
            f"credited at BPCS limit PFD {effective:.3g} ({cap_label})"
            if capped
            else "credited"
        )
        out[barrier.barrier_id] = BarrierCredit(
            barrier.barrier_id,
            barrier.name,
            barrier.side,
            barrier.path,
            barrier.pfd_value,
            effective,
            capped,
            (),
            None,
            reason,
        )
    return out


def _merge_mitigation_credit(
    records: list[tuple[str, BarrierCredit]],
) -> BarrierCredit:
    """Summarise one barrier without extending partial credit to every threat."""
    first = records[0][1]
    if all(credit == first for _, credit in records):
        return first
    varies = any(c.credited_pfd != first.credited_pfd for _, c in records)
    shared = tuple(dict.fromkeys(e for _, c in records for e in c.shared_elements))
    others = tuple(
        dict.fromkeys(b for _, c in records for b in c.conflicting_barrier_ids)
    )
    return replace(
        first,
        credited_pfd=None if varies else first.credited_pfd,
        credited_pfd_by_threat=(
            tuple((tid, c.credited_pfd) for tid, c in records) if varies else ()
        ),
        capped=any(c.capped for _, c in records),
        shared_elements=shared,
        conflicts_with=", ".join(others) or None,
        conflicting_barrier_ids=others,
        reason="; ".join(f"{tid}: {c.reason}" for tid, c in records),
    )


def analyse_bowtie(
    bowtie: BowTie, criteria: LopaCriteria | None = None
) -> BowTieResult:
    """Run the LOPA over every threat and consequence path of ``bowtie``.

    Accept a BowTie and optional LopaCriteria, or their validated mappings.
    None selects the default criteria. Rates must be finite and positive,
    probabilities in (0, 1], and the BPCS risk reduction limit at least one.

    Apply mitigation to each threat before summing its contribution to the
    consequence. Check the tolerable frequency once against the combined rate.
    """
    # Recheck nested model_copy updates before granting barrier credit.
    bowtie = BowTie.model_validate(bowtie)
    criteria = (
        load_lopa_criteria() if criteria is None else LopaCriteria.model_validate(criteria)
    )
    credits: dict[str, BarrierCredit] = {}
    preventive_elements = {}
    raw = []
    for threat in bowtie.threats:
        on_path = [b for b in bowtie.barriers if b.path == threat.threat_id]
        credits |= _credit_path(on_path, threat.initiating_elements, criteria)
        credited = [b for b in on_path if credits[b.barrier_id].credited]
        preventive_elements[threat.threat_id] = {
            element: b.barrier_id
            for b in credited
            for element in b.elements
        }
        frequency = threat.frequency_per_year * math.prod(
            credits[b.barrier_id].credited_pfd for b in credited
        )
        raw.append((threat, credited, frequency))
    f_top = sum(f for _, _, f in raw)
    threats = tuple(
        ThreatPath(
            threat.threat_id,
            threat.frequency_per_year,
            tuple(c.barrier_id for c in on_path),
            frequency,
            frequency / f_top,
        )
        for threat, on_path, frequency in raw
    )
    governing = max(threats, key=lambda t: t.frequency_per_year).threat_id

    consequences = []
    for consequence in bowtie.consequences:
        on_path = [b for b in bowtie.barriers if b.path == consequence.consequence_id]
        by_threat: dict[str, list[tuple[str, BarrierCredit]]] = {}
        mitigated = []
        unprotected_threats = []
        for threat, _, rate in raw:
            mitigation = _credit_path(
                on_path,
                threat.initiating_elements,
                criteria,
                preventive_elements[threat.threat_id],
            )
            pfds = [c.credited_pfd for c in mitigation.values() if c.credited]
            if not pfds:
                unprotected_threats.append(threat.threat_id)
            mitigated.append(rate * math.prod(pfds))
            for barrier_id, credit in mitigation.items():
                by_threat.setdefault(barrier_id, []).append((threat.threat_id, credit))
        for barrier_id, records in by_threat.items():
            credits[barrier_id] = _merge_mitigation_credit(records)
        modifier_product = math.prod(m.probability for m in consequence.modifiers)
        frequency = math.fsum(mitigated) * modifier_product
        requirement = (
            required_sif(consequence.tolerable_frequency_per_year, frequency)
            if consequence.tolerable_frequency_per_year is not None
            else None
        )
        consequences.append(
            ConsequencePath(
                consequence.consequence_id,
                f_top,
                consequence.modifiers,
                modifier_product,
                tuple(b.barrier_id for b in on_path if credits[b.barrier_id].credited),
                frequency,
                requirement,
                tuple(unprotected_threats),
            )
        )

    return BowTieResult(
        top_event=bowtie.top_event,
        top_event_frequency_per_year=f_top,
        threats=threats,
        consequences=tuple(consequences),
        barrier_credits=tuple(credits[b.barrier_id] for b in bowtie.barriers),
        governing_threat_id=governing,
        criteria_label=criteria.require("bpcs_max_rrf").citation.label(),
    )


def to_major_accident_hazard(
    result: BowTieResult,
    consequence_id: str,
    *,
    hazard_id: str,
    fatalities_per_event: float | None,
    consequence_basis: str,
    responsible_roles: tuple[str, ...],
    description: str | None = None,
) -> MajorAccidentHazard:
    """Write f_c and the credited barrier names into a register record."""
    path = next(
        (c for c in result.consequences if c.consequence_id == consequence_id), None
    )
    if path is None:
        raise ValueError(f"unknown consequence {consequence_id!r}")
    names = []
    for credit in result.barrier_credits:
        if credit.side is BarrierSide.MITIGATIVE and credit.path != consequence_id:
            continue
        if credit.credited:
            names.append(credit.name)
        elif credit.credited_pfd_by_threat:
            ids = [tid for tid, pfd in credit.credited_pfd_by_threat if pfd is not None]
            names.append(f"{credit.name} ({', '.join(ids)} only)")
    modifiers = ", ".join(f"{m.name} {m.probability:g}" for m in path.modifiers)
    basis = (
        f"Bow-tie LOPA of '{result.top_event}': f_top {path.top_event_frequency_per_year:.3g}"
        f"/yr, sum of mitigated threat rates x modifiers ({modifiers or 'none'}) = "
        f"{path.frequency_per_year:.3g}/yr; barrier credit limits per "
        f"{result.criteria_label}"
    )
    return MajorAccidentHazard(
        hazard_id=hazard_id,
        description=description or f"{result.top_event}: {consequence_id}",
        frequency_per_year=path.frequency_per_year,
        fatalities_per_event=fatalities_per_event,
        frequency_basis=basis,
        consequence_basis=consequence_basis,
        barriers=tuple(names),
        responsible_roles=responsible_roles,
    )
