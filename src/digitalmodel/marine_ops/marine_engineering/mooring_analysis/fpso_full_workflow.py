"""Headless FPSO spread-mooring workflow for the durable workflow registry."""
from __future__ import annotations

import math
from dataclasses import asdict, replace
from io import StringIO
from typing import Any
import numpy as np
from scipy.optimize import least_squares

from digitalmodel.common.validate import finite, non_negative, positive, real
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
            hs=non_negative("Hs", environment["Hs"]),
            tp=positive("Tp", environment["Tp"]),
            gamma=positive("gamma", environment.get("gamma", 3.3)),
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
            "Tz": None if m0 == 0 else 2.0 * math.pi * math.sqrt(m0 / m2),
            "peak_frequency": None if m0 == 0 else generator.peak_frequency_from_spectrum(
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
        geometry = self._vessel_geometry(vessel)
        displacement = positive("vessel.displacement", vessel.get("displacement"))
        database = self._ocimf_database(cfg)
        calculator = EnvironmentalForces(database)
        conditions = EnvironmentalConditions(
            wind_speed=non_negative("wind_speed", environment["wind_speed"]),
            wind_direction=finite("wind_heading", environment["wind_heading"]),
            current_speed=non_negative("current_speed", environment["current_speed"]),
            current_direction=finite("current_heading", environment["current_heading"]),
        )
        steady = calculator.calculate_total_forces(conditions, geometry, displacement)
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

    def _vessel_geometry(self, vessel: dict) -> VesselGeometry:
        """Validate raw lengths in metres before conversion (#8571)."""
        loa = positive("vessel.loa", vessel.get("loa"))
        beam = positive("vessel.beam", vessel.get("beam"))
        draft = positive("vessel.draft", vessel.get("draft"))
        freeboard = positive("vessel.freeboard", vessel.get("freeboard", 10.0))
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
        direction = finite("wave_heading", environment.get("wave_heading", environment["wind_heading"]))
        coefficient = finite("wave_drift_coefficient_N_per_m2", environment.get("wave_drift_coefficient_N_per_m2", 5e5))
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
        total_fx = finite("force.total_fx_N", total_fx)
        total_fy = finite("force.total_fy_N", total_fy)
        total_force = finite("total_force_N", math.hypot(total_fx, total_fy))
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
            "coefficients": {
                **asdict(steady.coefficients),
                **{key: getattr(steady.current_coefficients, key) for key in ("CXc", "CYc", "CMc")},
            },
            "current_coefficients": asdict(steady.current_coefficients),
        }

    EMPIRICAL_SCREENING = "empirical screening, certification not specified"
    # Published source of each formula property (#4363); the chain itself has
    # no certificate, so the safety factor is a screening result.
    PROPERTY_SOURCES = {
        "mbl": "DNV-OS-E302 (Oct 2008) Ch.2 Sec.2 Table C1 break load, c d^2 (44 - 0.08 d) kN",
        "ea": 'Orcina OrcaFlex help "Chain": 101.0 d^2 kN stud link, 85.4 d^2 kN studless',
        "weight": 'Orcina OrcaFlex help "Chain" (Ramnas data), mass in air with d in mm: '
                  "0.0219 d^2 kg/m stud link, 0.0199 d^2 kg/m studless. "
                  "Submerged mass uses the model density factor (1 - 1025/7850).",
    }
    SCREENING_VERDICT = (
        "screening result: chain MBL, EA and weight come from published generic "
        "formulas (chain_property_status) for a chain of unspecified "
        "certification, so min_safety_factor is not a pass or fail result"
    )

    def _chain_properties(self, mooring: dict) -> ChainProperties:
        diameter = real("chain_diameter", mooring["chain_diameter"])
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
        water_depth = positive("water_depth", mooring["water_depth"])
        line_length = positive("line_length", mooring["line_length"])
        pretension = positive("pretension", mooring["pretension"])
        n_lines = positive("n_lines", mooring["n_lines"])
        if not n_lines.is_integer():
            raise ValueError("n_lines must be an integer")
        loa = positive("vessel.loa", vessel.get("loa"))
        if "fairlead_radius" in mooring:
            fairlead_radius = non_negative("mooring.fairlead_radius", mooring["fairlead_radius"])
        else:
            fairlead_radius = positive("vessel.loa / 2", loa / 2.0)
        return {
            "n_lines": int(n_lines),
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
        max_span = math.sqrt(max(line_length**2 - water_depth**2, 0.0))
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
        # A later NaN can be silently ignored by both min and max.
        for line in line_tensions:
            positive("top_tension_N", line["top_tension_N"])
            positive("safety_factor", line["safety_factor"])
        max_line = max(line_tensions, key=lambda item: item["top_tension_N"])
        max_tension = max_line["top_tension_N"]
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
            # The formula chain's MBL, EA and weight are generic published
            # formulas, not certified values for a named chain (#4363).
            result["chain_property_status"] = dict(self.PROPERTY_SOURCES)
            result["summary"]["verdict"] = self.SCREENING_VERDICT
        return json_safe(result)
