# ABOUTME: W7 adapter — loads the dated worldenergydata intervention access-gap SNAPSHOT.
# ABOUTME: Exposes empirical band demand, fleet supply (GoM-resident binding), dayrate/cost.
"""
digitalmodel.well_access.wed_calibration
========================================

Cross-repo calibration bridge for the W7 well-access model.

``digitalmodel`` cannot import the ``worldenergydata`` package, so the empirical
BSEE intervention access-gap figures are carried in as a **committed, dated
snapshot** (``base_configs/modules/well_access/wed_intervention_snapshot.yml``).
This module loads that snapshot and exposes it as structured calibration so the
well-access model can estimate planning capacity from roster counts and
assumed utilisation. Actual availability is not established.

It is purely **additive** — nothing here changes default ``well_access`` behavior.
Callers opt in by loading a :class:`WedCalibration` and passing its derived inputs.

Load-bearing caveats (carried from worldenergydata#638; preserved on every object)
----------------------------------------------------------------------------------
* **FORWARD-LOOKING ACCESS RISK, not a measured crossover.** A per-band
  ``utilization_ratio > 1`` is an access-risk *indicator*, never an observed
  shortfall. Derived access multipliers inherit ``confidence='forward_looking_risk'``.
* **FLOOR (WAR ~6%).** The empirical interventions/well figure is a lifetime UPPER
  proxy on the ~6% depth-stamped WAR subset (#627/#630), NOT an annual lambda — do
  not feed it directly as an NHPP rate.
* **GEOGRAPHY (#628).** GoM has ~0 RESIDENT dedicated LIGHT-intervention fleet
  (geography + the 6% WAR coverage), NOT evidence that deepwater light intervention
  is avoided. The GoM-resident heavy fleet (~2 units) is the BINDING supply
  constraint; the global roster (471) is a pool a GoM operator merely competes for.
* **PRESSURE CLASS ABSENT.** Bands are water-depth only; HPHT / 20k-psi service
  capability is not resolved (only two rigs worldwide are rated to 20,000 psi).

Confidence labels from the snapshot are preserved verbatim on the returned objects.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Optional

import yaml

from digitalmodel.common.validate import non_negative

# Snapshot lives in the shipped base_configs tree (sibling to well_access.yml).
_DEFAULT_SNAPSHOT = (
    Path(__file__).resolve().parents[1]
    / "base_configs"
    / "modules"
    / "well_access"
    / "wed_intervention_snapshot.yml"
)


def _count(value: Any) -> int:
    number = non_negative("count", value)
    if not number.is_integer():
        raise ValueError("count must be integral")
    return int(number)


def _flag(name: str, value: Any) -> bool:
    if not isinstance(value, bool):
        raise ValueError(f"{name} must be boolean")
    return value


def _central(record: dict, key: str) -> float | None:
    values = record.get(key)
    if values is None:
        return None
    if not isinstance(values, dict):
        raise ValueError(f"{key} must be a mapping")
    value = values.get("central")
    if value is not None and (isinstance(value, bool) or not isinstance(value, (int, float))):
        raise ValueError(f"{key} must be numeric")
    return value


def _triple(d: Optional[dict], *keys: str) -> Optional[float]:
    """Pull the first present key from a low/central/high (or conservative/...) dict."""
    if not d:
        return None
    for k in keys:
        if k in d and d[k] is not None:
            return float(d[k])
    return None


@dataclass(frozen=True)
class BandDemand:
    """Empirical + forward intervention demand for one water-depth band.

    ``interventions_per_well`` is the #630 lifetime UPPER proxy on the ~6%
    depth-stamped WAR subset — a FLOOR cross-check, NOT an annual lambda.
    ``utilization_ratio_gom_resident`` > 1 is a FORWARD access-risk indicator.
    """

    band: str
    label: str
    modu_servicing: bool
    subsea_wells: int
    interventions_per_well_floor: Optional[float]
    interventions_floor: Optional[int]
    distinct_wells_floor: Optional[int]
    total_rig_days_floor: Optional[float]
    heavy_duration_days_median: Optional[float]
    demand_rig_days_per_yr_central: Optional[float]
    interventions_per_yr_central: Optional[float]
    gap_vs_global_rig_days_per_yr_central: Optional[float]
    gap_vs_gom_resident_rig_days_per_yr_central: Optional[float]
    utilization_ratio_global_central: Optional[float]
    utilization_ratio_gom_resident_central: Optional[float]
    exposure_usd_per_yr_central: Optional[float]
    heavy_dead_well_cost_usd_median: Optional[float]
    confidence: str = "forward_looking_risk"


@dataclass(frozen=True)
class FleetSupply:
    """Eligible heavy-deepwater fleet supply; GoM-resident is the BINDING constraint.

    ``gom_resident_light_intervention_count == 0`` is GEOGRAPHY (#628), not avoidance.
    """

    global_eligible_fleet_count: int
    eligible_classes: dict
    rig_days_per_yr_global_central: float
    gom_resident_dedicated_total: int
    gom_resident_eligible_heavy_count: int
    gom_resident_eligible_heavy_units: list
    rig_days_per_yr_gom_resident_central: float
    gom_resident_light_intervention_count: int
    fleet_utilization_central: float
    confidence: str = "soft"


@dataclass(frozen=True)
class WedCalibration:
    """Loaded worldenergydata intervention access-gap snapshot (the calibration bridge)."""

    meta: dict
    parameters: dict
    bands: list[BandDemand]
    fleet: FleetSupply
    dayrates: dict
    caveats: list[str]
    method: str
    source_path: str = ""

    # ---- construction -----------------------------------------------------

    @classmethod
    def load(cls, path: str | Path | None = None) -> "WedCalibration":
        """Load the snapshot YAML (defaults to the shipped base_configs copy)."""
        p = Path(path) if path is not None else _DEFAULT_SNAPSHOT
        with open(p, "r", encoding="utf-8") as fh:
            raw = yaml.safe_load(fh)
        return cls.from_dict(raw, source_path=str(p))

    @classmethod
    def from_dict(cls, raw: dict[str, Any], source_path: str = "") -> "WedCalibration":
        if not isinstance(raw, dict) or not isinstance(raw.get("bands"), dict) or not raw["bands"]:
            raise ValueError("snapshot requires a nonempty bands mapping")
        fs = raw.get("fleet_supply")
        if not isinstance(fs, dict):
            raise ValueError("snapshot requires fleet_supply")
        bands: list[BandDemand] = []
        names = set()
        for key, b in raw["bands"].items():
            if not isinstance(b, dict):
                raise ValueError(f"band {key} must be a mapping")
            name = str(b.get("band", key))
            if name in names:
                raise ValueError(f"duplicate band {name}")
            names.add(name)
            emp = b.get("empirical") or {}
            if not isinstance(emp, dict):
                raise ValueError(f"band {key} empirical data must be a mapping")
            bands.append(
                BandDemand(
                    band=name,
                    label=str(b.get("label", key)),
                    modu_servicing=_flag("modu_servicing", b.get("modu_servicing", False)),
                    subsea_wells=_count(b.get("subsea_wells", 0)),
                    interventions_per_well_floor=(
                        float(emp["interventions_per_well"])
                        if emp.get("interventions_per_well") is not None
                        else None
                    ),
                    interventions_floor=(
                        _count(emp["interventions"])
                        if emp.get("interventions") is not None
                        else None
                    ),
                    distinct_wells_floor=(
                        _count(emp["distinct_wells"])
                        if emp.get("distinct_wells") is not None
                        else None
                    ),
                    total_rig_days_floor=(
                        non_negative("total_rig_days_floor", emp["total_rig_days_floor"])
                        if emp.get("total_rig_days_floor") is not None
                        else None
                    ),
                    heavy_duration_days_median=_triple(
                        b.get("heavy_duration_days"), "median", "central"
                    ),
                    demand_rig_days_per_yr_central=_central(b, "demand_rig_days_per_yr"),
                    interventions_per_yr_central=_triple(
                        b.get("interventions_per_yr"), "central"
                    ),
                    gap_vs_global_rig_days_per_yr_central=_triple(
                        b.get("gap_vs_global_rig_days_per_yr"), "central"
                    ),
                    gap_vs_gom_resident_rig_days_per_yr_central=_triple(
                        b.get("gap_vs_gom_resident_rig_days_per_yr"), "central"
                    ),
                    utilization_ratio_global_central=_central(b, "utilization_ratio_global"),
                    utilization_ratio_gom_resident_central=_central(b, "utilization_ratio_gom_resident"),
                    exposure_usd_per_yr_central=_triple(
                        b.get("exposure_usd_per_yr"), "central"
                    ),
                    heavy_dead_well_cost_usd_median=_triple(
                        b.get("heavy_dead_well_cost_usd"), "median", "central"
                    ),
                    confidence=str(b.get("confidence", "forward_looking_risk")),
                )
            )

        params = raw.get("parameters") or {}
        fleet = FleetSupply(
            global_eligible_fleet_count=_count(fs.get("global_eligible_fleet_count", 0)),
            eligible_classes=dict(fs.get("eligible_classes") or {}),
            rig_days_per_yr_global_central=non_negative(
                "rig_days_per_yr_global", _central(fs, "rig_days_per_yr_global")
            ),
            gom_resident_dedicated_total=_count(fs.get("gom_resident_dedicated_total", 0)),
            gom_resident_eligible_heavy_count=_count(
                fs.get("gom_resident_eligible_heavy_count", 0)
            ),
            gom_resident_eligible_heavy_units=list(
                fs.get("gom_resident_eligible_heavy_units") or []
            ),
            rig_days_per_yr_gom_resident_central=non_negative(
                "rig_days_per_yr_gom_resident", _central(fs, "rig_days_per_yr_gom_resident")
            ),
            gom_resident_light_intervention_count=_count(
                fs.get("gom_resident_light_intervention_count", 0)
            ),
            fleet_utilization_central=float(
                _triple(params.get("fleet_utilization"), "central") or 0.0
            ),
            confidence=str(fs.get("confidence", "soft")),
        )

        return cls(
            meta=dict(raw.get("meta") or {}),
            parameters=dict(params),
            bands=bands,
            fleet=fleet,
            dayrates=dict(raw.get("dayrates") or {}),
            caveats=list(raw.get("caveats") or []),
            method=str(raw.get("method", "")),
            source_path=source_path,
        )

    # ---- accessors --------------------------------------------------------

    def band(self, name: str) -> BandDemand:
        """Return the :class:`BandDemand` for a band key (e.g. ``band_5000_10000``)."""
        for b in self.bands:
            if b.band == name:
                return b
        raise KeyError(f"unknown band {name!r}; have {[b.band for b in self.bands]}")

    @property
    def as_of(self) -> str:
        return str(self.meta.get("as_of", ""))

    @property
    def provenance(self) -> dict:
        """Source repo / issue / commit / dates for downstream attribution."""
        m = self.meta
        return {
            "source_repo": m.get("source_repo"),
            "source_issue": m.get("source_issue"),
            "feeds_issue": m.get("feeds_issue"),
            "source_commit": m.get("source_commit"),
            "as_of": m.get("as_of"),
            "dayrate_snapshot_as_of": m.get("dayrate_snapshot_as_of"),
            "confidence": m.get("confidence", "forward_looking_risk"),
        }

    def empirical_demand_summary(self) -> list[dict]:
        """Per-band empirical demand + forward gap, FLOOR/forward-risk labels carried."""
        out: list[dict] = []
        for b in self.bands:
            out.append(
                {
                    "band": b.band,
                    "label": b.label,
                    "subsea_wells": b.subsea_wells,
                    "interventions_per_well_floor": b.interventions_per_well_floor,
                    "demand_rig_days_per_yr_central": b.demand_rig_days_per_yr_central,
                    "utilization_ratio_gom_resident_central": (
                        b.utilization_ratio_gom_resident_central
                    ),
                    "exposure_usd_per_yr_central": b.exposure_usd_per_yr_central,
                    "confidence": b.confidence,
                    "floor_note": (
                        "interventions_per_well is a lifetime UPPER proxy on the ~6% "
                        "depth-stamped WAR subset (#627/#630), NOT an annual lambda"
                    ),
                }
            )
        return out

    # ---- calibration derivations (opt-in; additive) -----------------------

    def heavy_pool_available_days_per_year(
        self, supply_scope: str = "gom_resident"
    ) -> float:
        """Available rig-days/yr for the heavy-deepwater intervention pool.

        ``supply_scope='gom_resident'`` (default) returns the BINDING GoM-resident
        constraint (~2 units); ``'global'`` returns the worldwide pool a GoM
        operator competes for (not exclusively available). See GEOGRAPHY caveat.
        """
        if supply_scope == "global":
            return self.fleet.rig_days_per_yr_global_central
        if supply_scope == "gom_resident":
            return self.fleet.rig_days_per_yr_gom_resident_central
        raise ValueError(
            f"supply_scope must be 'gom_resident' or 'global', got {supply_scope!r}"
        )

    def calibrated_resource_pools(
        self,
        resource_class: str = "modu",
        supply_scope: str = "gom_resident",
        mobilisation_lead_days: float = 45.0,
        batch_campaign: bool = True,
    ) -> list[dict]:
        """Estimate planning capacity from roster counts and assumed utilisation."""
        mobilisation_lead_days = non_negative("mobilisation_lead_days", mobilisation_lead_days)
        _flag("batch_campaign", batch_campaign)
        return [
            {
                "resource_class": resource_class,
                "available_days_per_year": self.heavy_pool_available_days_per_year(
                    supply_scope
                ),
                "mobilisation_lead_days": mobilisation_lead_days,
                "batch_campaign": batch_campaign,
                "_wed_supply_scope": supply_scope,
            }
        ]

    def access_multiplier_from_supply_ratio(
        self, band: str, supply_scope: str = "gom_resident"
    ) -> dict:
        """Empirically-anchored access multiplier for a band (m_access = min(1, supply/demand)).

        A FORWARD-LOOKING access-risk multiplier: where forward demand exceeds the
        binding supply (``utilization_ratio > 1``), access is capped at
        ``supply / demand`` (= ``1 / utilization_ratio``). This is an access-RISK
        indicator, NOT a measured crossover — the result carries
        ``confidence='forward_looking_risk'``.
        """
        supply = self.heavy_pool_available_days_per_year(supply_scope)
        b = self.band(band)
        ratio = (
            b.utilization_ratio_gom_resident_central
            if supply_scope == "gom_resident"
            else b.utilization_ratio_global_central
        )
        demand = non_negative("demand_rig_days_per_yr", b.demand_rig_days_per_yr_central)
        if ratio is not None and math.isnan(ratio):
            raise ValueError(
                f"utilization_ratio for {band!r} ({supply_scope}) is NaN; "
                "an undefined ratio must be null in the snapshot"
            )
        if ratio is not None:
            ratio = non_negative("utilization_ratio", ratio)
        if demand == 0:
            if ratio not in (None, 0):
                raise ValueError("utilization_ratio conflicts with zero demand")
            m = 1.0
        elif supply == 0:
            if ratio is not None:
                raise ValueError("utilization_ratio must be null at zero supply")
            m = 0.0
        else:
            # The snapshot publishes ratios to three decimal places.
            if not ratio or not math.isclose(ratio, demand / supply, abs_tol=0.0005):
                raise ValueError("utilization_ratio conflicts with demand and supply")
            m = min(1.0, 1.0 / ratio)
        return {
            "band": band,
            "supply_scope": supply_scope,
            "utilization_ratio": ratio,
            "m_access": round(m, 4),
            "confidence": "forward_looking_risk",
            "caveat": (
                "FORWARD-LOOKING access RISK, not a measured crossover; binding "
                "supply is the GoM-resident fleet (GEOGRAPHY #628). Pressure class "
                "(HPHT/20k psi) is NOT resolved by water-depth bands."
            ),
        }


def load_wed_calibration(path: str | Path | None = None) -> WedCalibration:
    """Convenience loader for the shipped (or a custom) worldenergydata snapshot."""
    return WedCalibration.load(path)
