"""Write and audit a single-body AQWA / OrcaWave benchmark from one YAML row.

Aqwa Reference Manual 2025 R1 sections 6.9 (VLID), 10.3 (HRTZ) and
10.4 (DIRN). OrcaWave Help, Data / Inertia, Matrix (for a general body)
and Data / Damping lid. Both use principal axes through the centre of mass.

``write_pair`` also screens free flotation: the mesh's displaced water mass
rho*V against the input mass (Archimedes; V = integral(z n_z dA), WAMIT User
Manual v7.4, section 3.1). A mismatch beyond ``buoyancy_relative_tolerance``
warns and is recorded in ``consistency.json``; it does not stop the writer,
because a moored or ballast-trimmed benchmark may be deliberately unbalanced.
"""

from __future__ import annotations

import argparse
import json
import math
import warnings
from pathlib import Path
from typing import Annotated, Any

import yaml
from pydantic import BaseModel, ConfigDict, Field, model_validator

from .aqwa_backend import AQWABackend
from .input_schemas import (
    DampingLidSpec,
    DiffractionSpec,
    EnvironmentSpec,
    FrequencySpec,
    MetadataSpec,
    VesselGeometry,
    VesselInertia,
    VesselSpec,
    WaveHeadingSpec,
)
from .equilibrium_checks import check_mass_displacement
from .input_consistency import compare_models
from .mesh_orientation import orientation_report
from .mesh_preflight import FLAGS, expand_sector, read_gdf_mesh, validate_symmetry
from .orcawave_backend import OrcaWaveBackend
from .spec_converter import SpecConverter

Scalar = Annotated[float, Field(strict=True, allow_inf_nan=False)]
Positive = Annotated[Scalar, Field(gt=0)]
Gdf = Annotated[str, Field(pattern=r"(?i)\.gdf$")]

#: Stated screening default for the mass/displacement check: 1 % of the
#: displaced water mass. It is not a class or code criterion; set
#: ``buoyancy_relative_tolerance`` from the mass budget and mesh resolution.
DEFAULT_BUOYANCY_RELATIVE_TOLERANCE = 0.01


class BuoyancyMismatchWarning(UserWarning):
    """Input mass and mesh displacement disagree, or could not be compared."""


class BenchmarkLid(BaseModel):
    """Full free-surface mesh in metres, shared dimensionless setting and AQWA gap."""

    model_config = ConfigDict(extra="forbid")
    mesh_file: Gdf
    damping_factor: Annotated[Positive, Field(le=1)]
    aqwa_gap_m: Positive


class BenchmarkInput(BaseModel):
    """Full wetted GDF in metres at z=0, SI mass, CG and principal radii.

    Headings are propagation angles in degrees from +x. The full-body DIRN
    grid includes the backend's reflected headings, zero and both endpoints.
    """

    model_config = ConfigDict(extra="forbid")
    name: str = Field(default="benchmark", pattern=r"^[a-zA-Z0-9][a-zA-Z0-9_-]{0,49}$")
    mesh_file: Gdf
    mass_kg: Positive
    centre_of_gravity_m: tuple[Scalar, Scalar, Scalar]
    radii_of_gyration_m: tuple[Positive, Positive, Positive]
    headings_deg: list[Scalar] = Field(min_length=1)
    periods_s: list[Positive] = Field(min_length=1, max_length=100)
    water_depth_m: Positive
    water_density_kg_m3: Positive = 1025.0
    damping_lid: BenchmarkLid | None = None
    buoyancy_relative_tolerance: Annotated[Scalar, Field(ge=0, lt=1)] = (
        DEFAULT_BUOYANCY_RELATIVE_TOLERANCE
    )

    @model_validator(mode="after")
    def validate_grid(self) -> BenchmarkInput:
        """Apply AQWA frequency and direction limits (sections 10.3 and 10.4)."""
        # Principal moments are m*k². Each is bounded by the sum of the other two.
        a, b, c = sorted(k * k for k in self.radii_of_gyration_m)
        if c > a + b and not math.isclose(c, a + b, rel_tol=1e-12):
            raise ValueError("Principal inertias violate the triangle inequality")
        if len(set(self.periods_s)) != len(self.periods_s):
            raise ValueError("periods_s must be unique")
        if len(self._directions()) > 41:
            raise ValueError("AQWA section 10.4 permits at most 41 expanded directions")
        return self

    def _directions(self) -> list[float]:
        signed = [math.remainder(h, 360) for h in self.headings_deg]
        return AQWABackend._expand_headings_for_aqwa(signed)

    def to_spec(self) -> DiffractionSpec:
        """Use Iii = m ki² about the same CG in both native writers."""
        lid = self.damping_lid
        return DiffractionSpec(
            metadata=MetadataSpec(project=self.name),
            vessel=VesselSpec(
                name=self.name,
                geometry=VesselGeometry(mesh_file=self.mesh_file, mesh_format="gdf"),
                inertia=VesselInertia(
                    mass=self.mass_kg,
                    centre_of_gravity=list(self.centre_of_gravity_m),
                    radii_of_gyration=list(self.radii_of_gyration_m),
                    inertia_tensor_origin="centre_of_mass",
                ),
            ),
            environment=EnvironmentSpec(
                water_depth=self.water_depth_m,
                water_density=self.water_density_kg_m3,
            ),
            frequencies=FrequencySpec(input_type="period", values=self.periods_s),
            # AQWA restores -180. OrcaWave needs the physical heading only once.
            wave_headings=WaveHeadingSpec(values=self._directions()[1:]),
            damping_lid=DampingLidSpec(**lid.model_dump()) if lid else None,
        )


def buoyancy_check(row: BenchmarkInput, mesh_path: Path) -> dict[str, Any]:
    """Compare ``mass_kg`` with rho*V of the wetted mesh, in SI units.

    The criterion is ``equilibrium_checks.check_mass_displacement``:
    abs(m - rho*V) <= tolerance * rho*V, inclusive, so a wrong input mass
    cannot relax its own limit. Status is PASS or WARN, or NOT_EVALUATED when
    the mesh is not a closed, outward, single-body wetted surface (the volume
    integral is then not the displacement). Declared GDF symmetry sectors
    are expanded to the full body first.
    """
    tolerance = row.buoyancy_relative_tolerance
    result: dict[str, Any] = {
        "check": "mass_displacement",
        "mass_kg": row.mass_kg,
        "water_density_kg_m3": row.water_density_kg_m3,
        "relative_tolerance": tolerance,
    }
    mesh = read_gdf_mesh(mesh_path)
    declared = next(
        name for name, flags in FLAGS.items() if flags == mesh.symmetry_flags
    )
    validate_symmetry(mesh.symmetry_flags, declared, mesh.vertices, mesh.panels)
    orientation = orientation_report(expand_sector(mesh))
    if not orientation.ok:
        result.update(
            status="NOT_EVALUATED",
            reason="mesh is not a closed, outward wetted surface: "
            + orientation.describe(),
        )
        return result
    volume = orientation.volume
    displaced = row.water_density_kg_m3 * volume
    issues = check_mass_displacement(
        row.mass_kg, volume, row.water_density_kg_m3, tolerance
    )
    result.update(
        status="WARN" if issues else "PASS",
        volume_m3=volume,
        displaced_mass_kg=displaced,
        residual_kg=row.mass_kg - displaced,
        relative_residual=(row.mass_kg - displaced) / displaced,
    )
    if issues:
        result["reason"] = issues[0]
    return result


def write_pair(source: Path, output_dir: Path) -> dict[str, Path]:
    """Generate both packages beside a JSON comparison of their on-disk settings.

    Warns with ``BuoyancyMismatchWarning`` when the mass/displacement screen
    does not pass; the result is in the report under ``buoyancy``.
    """
    source, output_dir = Path(source), Path(output_dir)
    row = BenchmarkInput.model_validate(
        yaml.safe_load(source.read_text(encoding="utf-8"))
    )
    converter = SpecConverter(source, spec=row.to_spec())
    converter.backends["aqwa"] = AQWABackend(high_precision=True)
    converter.backends["orcawave"] = OrcaWaveBackend(high_precision=True)
    paths = converter.convert_all(output_dir=output_dir)
    report = compare_models(paths["aqwa"], paths["orcawave"])
    report["requested_periods_s"] = row.periods_s
    report["requested_headings_deg"] = row.headings_deg
    report["mesh_warnings"] = converter.quality_warnings
    mesh_path = Path(row.mesh_file)
    if not mesh_path.is_absolute():
        mesh_path = source.parent / mesh_path
    report["buoyancy"] = buoyancy_check(row, mesh_path)
    if report["buoyancy"]["status"] != "PASS":
        warnings.warn(
            f"{row.name}: mass/displacement {report['buoyancy']['status']}: "
            f"{report['buoyancy']['reason']}",
            BuoyancyMismatchWarning,
            stacklevel=2,
        )
    paths["report"] = output_dir / "consistency.json"
    paths["report"].write_text(
        json.dumps(report, indent=2, allow_nan=False) + "\n", encoding="utf-8"
    )
    return paths


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("output_dir", type=Path)
    args = parser.parse_args()
    result = write_pair(args.source, args.output_dir)
    print(result["report"])
    buoyancy = json.loads(result["report"].read_text(encoding="utf-8"))["buoyancy"]
    print(f"mass/displacement: {buoyancy['status']}")
    if not json.loads(result["report"].read_text(encoding="utf-8"))["consistent"]:
        raise SystemExit(1)
