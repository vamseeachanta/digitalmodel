"""Headless FPSO spread-mooring workflow for the durable workflow registry."""
from __future__ import annotations

import math
from dataclasses import asdict, replace
from io import StringIO
from typing import Any
import numpy as np
from scipy.optimize import least_squares

from digitalmodel.common.validate import positive
from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra
from digitalmodel.marine_ops.marine_engineering.environmental_loading import (
    EnvironmentalConditions,
    EnvironmentalForces,
    OCIMFDatabase,
    VesselGeometry,
    create_sample_database,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis import (
    CatenaryInput,
    CatenarySolver,
)
from .component_database import (
    ChainGrade,
    ChainProperties,
    ComponentDatabase,
    LinkType,
)
from .fpso_full_catenary import baseline_bounds
from .fpso_full_output import (
    configured_result_folder,
    json_safe,
    print_self_check,
    result_folder,
    write_outputs,
)


class FPSOMooringFullWorkflow:
    """Run the demo FPSO mooring analysis from durable workflow YAML."""

    def router(self, cfg: dict) -> dict:
        vessel = cfg["vessel"]
        environment = cfg["environment"]
        mooring = cfg["mooring"]

        spectrum = self._wave_spectrum(environment)
        forces = self._environmental_forces(cfg, vessel, environment, spectrum)
        chain = self._chain_properties(mooring)
        line_model = self._line_model(vessel, mooring, chain)
        equilibrium, line_tensions = self._static_equilibrium(forces, line_model)

        result = self._result(
            cfg, forces, spectrum, chain, equilibrium, line_tensions
        )
        cfg["fpso_mooring_full"] = result
        write_outputs(cfg, result, result_folder(cfg))
        print_self_check(cfg, result)
        return cfg

    def _wave_spectrum(self, environment: dict) -> dict:
        generator = WaveSpectra()
        frequencies, density = generator.jonswap(
            hs=float(environment["Hs"]),
            tp=float(environment["Tp"]),
            gamma=float(environment.get("gamma", 3.3)),
            # #2613: the Tp-based default grid (15 x omega_p, 200 points) keeps
            # the m2 tail; a fixed 2.0 rad/s cutoff overstated Tz by 13 % at Tp 6 s.
        )
        m0 = generator.spectral_moment(frequencies, density, n=0)
        m2 = generator.spectral_moment(frequencies, density, n=2)
        return {
            "frequencies": frequencies,
            "density": density,
            "m0": m0,
            "Hs_check": 4.0 * math.sqrt(m0),
            "Tz": 2.0 * math.pi * math.sqrt(m0 / m2),
            "peak_frequency": generator.peak_frequency_from_spectrum(
                frequencies, density
            ),
        }

    def _environmental_forces(
        self,
        cfg: dict,
        vessel: dict,
        environment: dict,
        spectrum: dict,
    ) -> dict:
        database = self._ocimf_database(cfg)
        calculator = EnvironmentalForces(database)
        conditions = EnvironmentalConditions(
            wind_speed=float(environment["wind_speed"]),
            wind_direction=float(environment["wind_heading"]),
            current_speed=float(environment["current_speed"]),
            current_direction=float(environment["current_heading"]),
        )
        geometry = self._vessel_geometry(vessel)
        steady = calculator.calculate_total_forces(
            conditions,
            geometry,
            self._vessel_dimensions(vessel)["displacement"],
        )
        wave = self._wave_drift_force(environment, spectrum)
        total_fx = steady.total_fx + wave["force_N"] * wave["unit_x"]
        total_fy = steady.total_fy + wave["force_N"] * wave["unit_y"]
        return self._force_output(steady, wave, total_fx, total_fy)

    def _ocimf_database(self, cfg: dict) -> OCIMFDatabase:
        """Use synthetic demo coefficients; persist only to configured output.

        The existing generator and CSV parser are retained for numerical parity.
        These samples are not qualified engineering coefficient data.
        """
        folder = configured_result_folder(cfg)
        if folder is None:
            with StringIO() as stream:
                create_sample_database(stream, verbose=False)
                stream.seek(0)
                return OCIMFDatabase(stream)
        path = folder / "ocimf_coefficients_sample.csv"
        if not path.exists():
            path.parent.mkdir(parents=True, exist_ok=True)
            create_sample_database(str(path))
        return OCIMFDatabase(path)

    @staticmethod
    def _vessel_dimensions(vessel: dict) -> dict:
        """Return vessel loa, beam, draft, freeboard (m) and displacement (t).

        Each must be a finite real number greater than zero; freeboard defaults
        to 10 m. Booleans, None, text, NaN, inf, complex and masked values are
        refused before conversion (#8571: ``draft: true`` used to become 1 m).
        """
        raw = {**vessel, "freeboard": vessel.get("freeboard", 10.0)}
        return {
            key: positive(f"vessel.{key}", raw[key])
            for key in ("loa", "beam", "draft", "freeboard", "displacement")
        }

    def _vessel_geometry(self, vessel: dict) -> VesselGeometry:
        dims = self._vessel_dimensions(vessel)
        loa, beam, draft = dims["loa"], dims["beam"], dims["draft"]
        freeboard = dims["freeboard"]
        return VesselGeometry(
            loa=loa,
            beam=beam,
            draft=draft,
            frontal_area_wind=beam * freeboard,
            lateral_area_wind=loa * freeboard,
            frontal_area_current=loa * draft,  # OCIMF surge area L x T
            lateral_area_current=loa * draft,
        )

    def _wave_drift_force(self, environment: dict, spectrum: dict) -> dict:
        direction = float(environment.get("wave_heading", environment["wind_heading"]))
        coefficient = float(environment.get("wave_drift_coefficient_N_per_m2", 5e5))
        force = coefficient * float(spectrum["m0"])
        radians = math.radians(direction)
        return {
            "force_N": force,
            "heading_deg": direction,
            "coefficient_N_per_m2": coefficient,
            "unit_x": math.cos(radians),
            "unit_y": math.sin(radians),
        }

    def _force_output(
        self, steady, wave: dict, total_fx: float, total_fy: float
    ) -> dict:
        total_force = math.hypot(total_fx, total_fy)
        return {
            "wind_fx_N": steady.wind_fx,
            "wind_fy_N": steady.wind_fy,
            "current_fx_N": steady.current_fx,
            "current_fy_N": steady.current_fy,
            "wave_drift_force_N": wave["force_N"],
            "wave_heading_deg": wave["heading_deg"],
            "total_fx_N": total_fx,
            "total_fy_N": total_fy,
            "total_force_N": total_force,
            "total_heading_deg": math.degrees(math.atan2(total_fy, total_fx)),
            "coefficients": asdict(steady.coefficients),
        }

    EMPIRICAL_SCREENING = "empirical screening, certification not specified"
    PLACEHOLDER_PROPERTY = "placeholder, not a certified property"
    PLACEHOLDER_VERDICT = (
        "screening placeholder: chain MBL, EA and weight come from the empirical "
        "formula and are not certified properties, so min_safety_factor is not "
        "a pass or fail result"
    )

    def _chain_properties(self, mooring: dict) -> ChainProperties:
        diameter = float(mooring["chain_diameter"])
        if not math.isfinite(diameter) or diameter <= 0:
            raise ValueError("chain_diameter must be finite and positive")
        grade = str(mooring.get("chain_grade", "R4"))
        link_type = str(mooring.get("chain_link_type", "Studless"))
        source = mooring.get("chain_source")
        if source is None:
            return ComponentDatabase().get_chain(diameter, grade, link_type)
        if source != "empirical_screening":
            raise ValueError(
                f"Unknown chain_source {source!r}; omit it for a database record "
                "or set 'empirical_screening'"
            )
        # #4278 item 21: the formula chain only when the input names this basis.
        if link_type.lower() == "studless":
            link = LinkType.STUDLESS
        elif link_type.lower() in ("stud", "stud link", "studlink", "stud_link"):
            link = LinkType.STUD_LINK
        else:
            raise ValueError(f"Unknown chain_link_type {link_type!r}")
        try:
            chain_grade = ChainGrade[grade.upper()]
        except KeyError as exc:
            raise ValueError(f"Unknown chain_grade {grade!r}") from exc
        chain = ChainProperties.from_excel_formula(diameter, chain_grade, link)
        return replace(chain, certification="not specified", notes=self.EMPIRICAL_SCREENING)

    def _line_model(self, vessel: dict, mooring: dict, chain: ChainProperties) -> dict:
        water_depth = float(mooring["water_depth"])
        line_length = float(mooring["line_length"])
        pretension = float(mooring["pretension"])
        fairlead_radius = float(
            mooring.get("fairlead_radius", positive("vessel.loa", vessel["loa"]) / 2.0)
        )
        return {
            "n_lines": int(mooring["n_lines"]),
            "line_length": line_length,
            "water_depth": water_depth,
            "pretension": pretension,
            "fairlead_radius": fairlead_radius,
            "baseline_span": self._baseline_span(
                chain, water_depth, line_length, pretension
            ),
            # One gravity conversion for this component: the property's own.
            "weight_per_length": chain.weight_force_water,
            "ea_stiffness": float(chain.stiffness) * 1000.0,
            "mbl_N": float(chain.mbl) * 1000.0,
        }

    def _baseline_span(
        self,
        chain: ChainProperties,
        water_depth: float,
        line_length: float,
        pretension: float,
    ) -> float:
        solver = CatenarySolver()
        weight = chain.weight_force_water
        max_span = math.sqrt(max(line_length**2 - water_depth**2, 1.0)) * 0.98
        low, high = baseline_bounds(
            solver,
            self._solve_line,
            chain,
            water_depth,
            line_length,
            pretension,
            max_span,
        )
        for _ in range(50):
            mid = 0.5 * (low + high)
            tension = self._solve_line(
                solver, line_length, mid, water_depth, weight, chain
            )
            if tension["horizontal_tension_N"] < pretension:
                low = mid
            else:
                high = mid
        span = 0.5 * (low + high)
        achieved = self._solve_line(
            solver, line_length, span, water_depth, weight, chain
        )["horizontal_tension_N"]
        if not math.isclose(achieved, pretension, rel_tol=1e-8, abs_tol=0.01):
            raise ValueError(f"pretension target {pretension} N unmet at {achieved} N")
        return span

    def _static_equilibrium(
        self, forces: dict, line_model: dict
    ) -> tuple[dict, list[dict]]:
        force_mag = float(forces["total_force_N"])
        heading = float(forces["total_heading_deg"])
        if not math.isfinite(force_mag) or force_mag < 0 or not math.isfinite(heading):
            raise ValueError("Unresolved static equilibrium: invalid applied load")
        direction = math.radians(heading)
        # Scale by the applied load, without hiding imbalance behind pretension.
        force_scale = max(force_mag, 1.0)
        force_tolerance = max(0.01, force_mag * 1e-8)
        applied = force_mag * np.array([math.cos(direction), math.sin(direction)])

        def force_residual(offset: np.ndarray) -> np.ndarray:
            try:
                lines = self._line_tensions(offset, line_model)
            except (ValueError, RuntimeError):
                # The trust-region solver rejects a nonfinite trial and reduces its step.
                return np.full(2, np.nan)
            return (applied + self._restoring_force(offset, line_model, lines)) / force_scale

        try:
            solution = least_squares(
                force_residual, np.zeros(2), method="trf",
                ftol=1e-12, xtol=1e-12, gtol=1e-12,
            )
            offset = solution.x
            lines = self._line_tensions(offset, line_model)
            restoring = self._restoring_force(offset, line_model, lines)
        except (ValueError, RuntimeError) as exc:
            raise ValueError(f"Unresolved static equilibrium: {exc}") from exc

        residual = applied + restoring
        if not np.all(np.abs(residual) <= force_tolerance):
            raise ValueError(f"Unresolved static equilibrium: force residual {residual} N")
        equilibrium = {
            "offset_m": float(np.linalg.norm(offset)),
            "offset_x_m": float(offset[0]),
            "offset_y_m": float(offset[1]),
            "restoring_fx_N": float(restoring[0]),
            "restoring_fy_N": float(restoring[1]),
            "residual_fx_N": float(residual[0]),
            "residual_fy_N": float(residual[1]),
        }
        return equilibrium, lines

    def _line_tensions(self, offset: np.ndarray, line_model: dict) -> list[dict]:
        solver = CatenarySolver()
        tensions = []
        for index in range(line_model["n_lines"]):
            angle_deg = index * 360.0 / line_model["n_lines"]
            state = self._line_state(solver, index + 1, angle_deg, offset, line_model)
            tensions.append(state)
        return tensions

    def _line_state(
        self,
        solver: CatenarySolver,
        line_number: int,
        angle_deg: float,
        offset: np.ndarray,
        line_model: dict,
    ) -> dict:
        angle = math.radians(angle_deg)
        radial = np.array([math.cos(angle), math.sin(angle)])
        fairlead = offset + line_model["fairlead_radius"] * radial
        anchor_radius = line_model["fairlead_radius"] + line_model["baseline_span"]
        anchor = anchor_radius * radial
        span = float(np.linalg.norm(anchor - fairlead))
        result = self._solve_line(
            solver,
            line_model["line_length"],
            span,
            line_model["water_depth"],
            line_model["weight_per_length"],
            line_model,
        )
        return {
            "line_id": f"Line_{line_number}",
            "heading_deg": angle_deg,
            "horizontal_span_m": span,
            "top_tension_N": result["top_tension_N"],
            "horizontal_tension_N": result["horizontal_tension_N"],
            "anchor_tension_N": result["anchor_tension_N"],
            "safety_factor": line_model["mbl_N"] / result["top_tension_N"],
        }

    def _solve_line(
        self,
        solver: CatenarySolver,
        line_length: float,
        span: float,
        water_depth: float,
        weight: float,
        source: Any,
    ) -> dict:
        stiffness = source["ea_stiffness"] if isinstance(source, dict) else (
            source.stiffness * 1000.0
        )
        solved = solver.solve(
            CatenaryInput(
                length=line_length,
                horizontal_span=span,
                vertical_span=water_depth,
                weight_per_length=weight,
                ea_stiffness=float(stiffness),
                water_depth=water_depth,
            )
        )
        return {
            "top_tension_N": solved.total_tension_fairlead,
            "horizontal_tension_N": solved.horizontal_tension,
            "anchor_tension_N": solved.total_tension_anchor,
        }

    def _restoring_force(
        self,
        offset: np.ndarray,
        line_model: dict,
        lines: list[dict],
    ) -> np.ndarray:
        restoring = np.array([0.0, 0.0])
        for line in lines:
            angle = math.radians(line["heading_deg"])
            radial = np.array([math.cos(angle), math.sin(angle)])
            fairlead = offset + line_model["fairlead_radius"] * radial
            anchor_radius = line_model["fairlead_radius"] + line_model["baseline_span"]
            direction = anchor_radius * radial - fairlead
            restoring += (
                line["horizontal_tension_N"] * direction / np.linalg.norm(direction)
            )
        return restoring

    def _result(
        self,
        cfg: dict,
        forces: dict,
        spectrum: dict,
        chain: ChainProperties,
        equilibrium: dict,
        line_tensions: list[dict],
    ) -> dict:
        max_tension = max(line["top_tension_N"] for line in line_tensions)
        max_line = max(line_tensions, key=lambda item: item["top_tension_N"])
        result = {
            "inputs": {key: dict(cfg[key]) for key in (
                "vessel", "environment", "mooring"
            )},
            "wave_spectrum": {key: spectrum[key] for key in (
                "m0", "Hs_check", "Tz", "peak_frequency"
            )},
            "environmental_forces": forces,
            "static_equilibrium": equilibrium,
            "line_tensions": line_tensions,
            "chain": asdict(chain),
            "chain_source": (
                self.EMPIRICAL_SCREENING
                if cfg["mooring"].get("chain_source") == "empirical_screening"
                else "component database"
            ),
            "summary": {
                "n_lines": len(line_tensions),
                "pretension_N": float(cfg["mooring"]["pretension"]),
                "max_line_tension_N": max_tension,
                "max_line_tension_MN": max_tension / 1.0e6,
                "max_tension_line": max_line["line_id"],
                "min_safety_factor": min(
                    line["safety_factor"] for line in line_tensions),
            },
        }
        if cfg["mooring"].get("chain_source") == "empirical_screening":
            # The formula chain's MBL, EA and weight are not certified values
            # (#4354 review: about 321 kN MBL for R4 120 mm), so the safety
            # factor is reported as a screening placeholder.
            result["chain_property_status"] = {
                key: self.PLACEHOLDER_PROPERTY for key in ("mbl", "ea", "weight")
            }
            result["summary"]["verdict"] = self.PLACEHOLDER_VERDICT
        return json_safe(result)
