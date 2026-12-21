"""Write and audit a single-body AQWA / OrcaWave benchmark from one YAML row.

Aqwa Reference Manual 2025 R1 sections 6.9 (VLID), 10.3 (HRTZ) and
10.4 (DIRN). OrcaWave Help, Data / Inertia, Matrix (for a general body)
and Data / Damping lid. Both use principal axes through the centre of mass.
"""

from __future__ import annotations

import argparse
import json
import math
from pathlib import Path
from typing import Annotated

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
from .input_consistency import compare_models
from .orcawave_backend import OrcaWaveBackend
from .spec_converter import SpecConverter

Scalar = Annotated[float, Field(strict=True, allow_inf_nan=False)]
Positive = Annotated[Scalar, Field(gt=0)]
Gdf = Annotated[str, Field(pattern=r"(?i)\.gdf$")]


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

    @model_validator(mode="after")
    def validate_grid(self) -> BenchmarkInput:
        """Apply AQWA frequency and direction limits (sections 10.3 and 10.4)."""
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


def write_pair(source: Path, output_dir: Path) -> dict[str, Path]:
    """Generate both packages beside a JSON comparison of their on-disk settings."""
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
    if not json.loads(result["report"].read_text(encoding="utf-8"))["consistent"]:
        raise SystemExit(1)
