import json
import math
from pathlib import Path

from digitalmodel.common.validate import finite, non_negative, positive
from digitalmodel.units import Q_


class CTHydraulics:
    """Steady-state coiled tubing hydraulics calculations."""

    def __init__(self) -> None:
        """Initialize the CTHydraulics calculator."""
        pass

    def router(self, cfg: dict) -> dict:
        """Route configuration through the CT hydraulics calculator.

        Args:
            cfg: Top-level configuration dictionary containing a
                ``ct_hydraulics`` key with well, CT, annulus, fluid,
                flow, BHA, and options sub-dictionaries.

        Returns:
            The configuration dictionary with computed ``results``
            added under ``cfg["ct_hydraulics"]["results"]``. A
            deterministic JSON summary is also written under
            ``results/ct_hydraulics/`` next to the input file.
        """
        ct_cfg = cfg.get("ct_hydraulics", {})
        results = self.calculate(ct_cfg)
        ct_cfg["results"] = results
        summary_path = self._write_summary(cfg, ct_cfg, results)
        if summary_path is not None:
            ct_cfg["summary_json"] = summary_path
        cfg["ct_hydraulics"] = ct_cfg
        return cfg

    def _write_summary(self, cfg: dict, ct_cfg: dict, results: dict):
        """Write a deterministic JSON summary of the hydraulics results.

        Mirrors the naval_arch workflow output convention: the file is
        written to ``<output_dir>/<stem>_summary.json`` resolved relative
        to the input file's directory. Returns the repo-relative path, or
        ``None`` when no config directory is known.
        """
        config_dir = cfg.get("_config_dir_path")
        if not config_dir:
            return None
        output_dir = Path(ct_cfg.get("output_dir", "results")) / "ct_hydraulics"
        if not output_dir.is_absolute():
            output_dir = Path(config_dir) / output_dir
        output_dir.mkdir(parents=True, exist_ok=True)
        summary_path = output_dir / "ct_hydraulics_summary.json"
        with summary_path.open("w", encoding="utf-8") as stream:
            json.dump(results, stream, indent=2, sort_keys=True)
            stream.write("\n")
        return str(summary_path)

    def calculate(self, ct_cfg: dict) -> dict:
        """Perform steady-state coiled tubing hydraulics calculations.

        Computes pressure losses through the coiled tubing string and
        annulus, pump pressure, downhole pressure, and equivalent
        circulating density (ECD).

        Measurements are finite real scalars. Density, tubing ID, bore
        and transition Reynolds number must be positive. Flow requires
        positive viscosities and tubing ID < return OD < bore. A supplied
        annulus inner OD takes precedence over the tubing OD. Null optional
        overrides inherit the base value. Rate, depths, lengths, roughness
        and pressure drops are nonnegative. Return length defaults to
        measured depth, or tubing length if depth is zero or absent.
        Flow requires a positive return length at least as long as TVD.
        Wellhead gauge pressure may be signed. The pump friction switch
        is a Boolean.

        Args:
            ct_cfg: CT hydraulics configuration dictionary with keys
                ``well``, ``ct``, ``annulus``, ``fluid``, ``flow``,
                ``bha``, and ``options``.

        Returns:
            Dictionary with ``summary``, ``coiled_tubing``, and
            ``annulus`` sections containing computed hydraulic results.
        """
        well = ct_cfg.get("well", {})
        ct = ct_cfg.get("ct", {})
        annulus = ct_cfg.get("annulus", {})
        fluid = ct_cfg.get("fluid", {})
        flow = ct_cfg.get("flow", {})
        bha = ct_cfg.get("bha", {})
        options = ct_cfg.get("options", {})

        rate_gpm = non_negative("rate_gpm", flow.get("rate_gpm", 0.0))
        density_ppg = positive("density_ppg", fluid.get("density_ppg", 0.0))
        viscosity = positive if rate_gpm else non_negative
        generic = fluid.get("viscosity_cp")
        if generic is not None:
            generic = viscosity("viscosity_cp", generic)
        ct_visc_cp = viscosity(
            "ct_viscosity_cp", self._coalesce(fluid.get("ct_viscosity_cp"), generic, 0.0)
        )
        ann_visc_cp = viscosity(
            "annulus_viscosity_cp",
            self._coalesce(fluid.get("annulus_viscosity_cp"), generic, ct_visc_cp),
        )

        ct_od_in = non_negative("ct.od_in", ct.get("od_in", 0.0))
        ct_id_in = self._resolve_ct_id(ct)
        ct_length_m = non_negative("ct.length_m", ct.get("length_m", 0.0))
        ct_rough_in = non_negative("ct.roughness_in", ct.get("roughness_in", 0.0))
        reel_pressure_drop_psi = non_negative(
            "reel_pressure_drop_psi", ct.get("reel_pressure_drop_psi", 0.0)
        )

        # The base configuration uses null annulus overrides and zero for
        # an unspecified tubing OD. Neither supplies a return diameter.
        well_bore = non_negative("well.hole_id_in", well.get("hole_id_in", 0.0))
        hole_id_in = positive("hole_id_in", self._coalesce(annulus.get("hole_id_in"), well_bore))
        ann_inner_od_in = non_negative(
            "inner_od_in", self._coalesce(annulus.get("inner_od_in"), ct_od_in)
        )
        if rate_gpm and (ann_inner_od_in <= ct_id_in or 0 < ct_od_in <= ct_id_in):
            raise ValueError("ct.od_in or annulus.inner_od_in must exceed ct.id_in for flow")

        measured_depth = non_negative("measured_depth_m", well.get("measured_depth_m", 0.0))
        ann_length_m = non_negative(
            "annulus.length_m", self._coalesce(annulus.get("length_m"), measured_depth or ct_length_m)
        )
        tvd_m = non_negative("tvd_m", well.get("tvd_m", measured_depth or ann_length_m))
        if rate_gpm and (ann_length_m == 0 or ann_length_m < tvd_m):
            raise ValueError("annulus.length_m must be positive and reach tvd_m for flow")
        ann_rough_in = non_negative(
            "annulus.roughness_in", self._coalesce(annulus.get("roughness_in"), ct_rough_in)
        )
        ann_dh_override_in = annulus.get("hydraulic_diameter_override_in")
        if ann_dh_override_in is not None:
            ann_dh_override_in = positive("hydraulic_diameter_override_in", ann_dh_override_in)
        transition = positive(
            "flow_regime_transition_re", options.get("flow_regime_transition_re", 2100.0)
        )

        ct_section = self._compute_pipe_section(
            name="ct",
            length_m=ct_length_m,
            diameter_in=ct_id_in,
            roughness_in=ct_rough_in,
            rate_gpm=rate_gpm,
            density_ppg=density_ppg,
            viscosity_cp=ct_visc_cp,
            re_transition=transition,
        )

        annulus_section = self._compute_annulus_section(
            length_m=ann_length_m,
            hole_id_in=hole_id_in,
            inner_od_in=ann_inner_od_in,
            roughness_in=ann_rough_in,
            rate_gpm=rate_gpm,
            density_ppg=density_ppg,
            viscosity_cp=ann_visc_cp,
            hydraulic_diameter_override_in=ann_dh_override_in,
            re_transition=transition,
        )

        tvd_ft = Q_(tvd_m, 'm').to('ft').magnitude
        hydrostatic_psi = 0.052 * density_ppg * tvd_ft if tvd_ft else 0.0

        wellhead_pressure_psi = finite("wellhead_pressure_psi", well.get("wellhead_pressure_psi", 0.0))
        bha_pressure_drop_psi = non_negative("pressure_drop_psi", bha.get("pressure_drop_psi", 0.0))

        include_annulus = options.get("include_annulus_friction_in_pump_pressure", True)
        if not isinstance(include_annulus, bool):
            raise TypeError("include_annulus_friction_in_pump_pressure must be boolean")

        pump_pressure_psi = (
            wellhead_pressure_psi
            + ct_section["pressure_loss_psi"]
            + bha_pressure_drop_psi
            + reel_pressure_drop_psi
            + (annulus_section["pressure_loss_psi"] if include_annulus else 0.0)
        )

        downhole_pressure_psi = (
            wellhead_pressure_psi
            + hydrostatic_psi
            + annulus_section["pressure_loss_psi"]
        )

        ecd_ppg = (
            density_ppg
            + annulus_section["pressure_loss_psi"] / (0.052 * tvd_ft)
            if tvd_ft
            else 0.0
        )

        annulus_section["pressure_loss_psi"] = self._r(annulus_section["pressure_loss_psi"], 1)
        return {
            "summary": {
                "pump_pressure_psi": self._r(pump_pressure_psi, 1),
                "downhole_pressure_psi": self._r(downhole_pressure_psi, 1),
                "hydrostatic_pressure_psi": self._r(hydrostatic_psi, 1),
                "wellhead_pressure_psi": self._r(wellhead_pressure_psi, 1),
                "bha_pressure_drop_psi": self._r(bha_pressure_drop_psi, 1),
                "reel_pressure_drop_psi": self._r(reel_pressure_drop_psi, 1),
                "equivalent_circulating_density_ppg": self._r(ecd_ppg, 3),
            },
            "coiled_tubing": ct_section,
            "annulus": annulus_section,
        }

    def _resolve_ct_id(self, ct_cfg: dict) -> float:
        """Resolve a positive ID from finite positive dimensions or volume and length."""
        id_in = ct_cfg.get("id_in")
        wall = ct_cfg.get("wall_thickness_in")
        volume = ct_cfg.get("volume_gal")
        if wall is not None:
            wall = positive("ct.wall_thickness_in", wall)
        if volume is not None:
            volume = positive("ct.volume_gal", volume)
        if id_in is not None:
            return positive("ct.id_in", id_in)
        if wall is not None:
            od_in = positive("ct.od_in", ct_cfg.get("od_in", 0.0))
            return positive("ct.id_in", od_in - 2.0 * wall)
        if volume is not None:
            length_m = positive("ct.length_m", ct_cfg.get("length_m", 0.0))
            length_in = Q_(length_m, 'm').to('inch').magnitude
            area_in2 = volume * 231.0 / length_in
            return positive("ct.id_in", math.sqrt(4.0 * area_in2 / math.pi))
        raise ValueError("ct.id_in, ct.wall_thickness_in, or ct.volume_gal required")

    def _compute_pipe_section(
        self,
        name: str,
        length_m: float,
        diameter_in: float,
        roughness_in: float,
        rate_gpm: float,
        density_ppg: float,
        viscosity_cp: float,
        re_transition: float,
    ) -> dict:
        diameter_m = Q_(diameter_in, 'inch').to('m').magnitude
        area_m2 = math.pi / 4.0 * diameter_m**2
        area_in2 = math.pi / 4.0 * diameter_in**2
        velocity_m_s = self._gpm_to_m3s(rate_gpm) / area_m2 if area_m2 else 0.0
        density = self._ppg_to_kgm3(density_ppg)
        viscosity = viscosity_cp / 1000.0
        reynolds = (
            density * velocity_m_s * diameter_m / viscosity if viscosity else 0.0
        )
        rel_rough = Q_(roughness_in, 'inch').to('m').magnitude / diameter_m if diameter_m else 0.0
        friction_factor = self._friction_factor(reynolds, rel_rough, re_transition)
        pressure_loss_psi = self._darcy_weisbach(
            friction_factor, length_m, diameter_m, density, velocity_m_s
        )
        length_in = Q_(length_m, 'm').to('inch').magnitude
        volume_gal = area_in2 * length_in / 231.0 if length_in else 0.0
        travel_time_min = volume_gal / rate_gpm if rate_gpm else 0.0

        return {
            "id_in": self._r(diameter_in, 4),
            "area_in2": self._r(area_in2, 3),
            "volume_gal": self._r(volume_gal, 1),
            "velocity_m_s": self._r(velocity_m_s, 3),
            "reynolds_number": self._r(reynolds, 1),
            "friction_factor": self._r(friction_factor, 5),
            "pressure_loss_psi": self._r(pressure_loss_psi, 1),
            "travel_time_min": self._r(travel_time_min, 1),
        }

    def _compute_annulus_section(
        self,
        length_m: float,
        hole_id_in: float,
        inner_od_in: float,
        roughness_in: float,
        rate_gpm: float,
        density_ppg: float,
        viscosity_cp: float,
        hydraulic_diameter_override_in,
        re_transition: float,
    ) -> dict:
        if not hole_id_in > inner_od_in >= 0:
            raise ValueError("hole_id_in must exceed the nonnegative inner_od_in")
        if hydraulic_diameter_override_in:
            hydraulic_diameter_in = float(hydraulic_diameter_override_in)
        else:
            hydraulic_diameter_in = float(hole_id_in - inner_od_in)
        area_in2 = math.pi / 4.0 * (hole_id_in**2 - inner_od_in**2)
        area_m2 = Q_(area_in2, 'inch**2').to('m**2').magnitude
        hydraulic_diameter_m = Q_(hydraulic_diameter_in, 'inch').to('m').magnitude
        velocity_m_s = self._gpm_to_m3s(rate_gpm) / area_m2 if area_m2 else 0.0
        density = self._ppg_to_kgm3(density_ppg)
        viscosity = viscosity_cp / 1000.0
        reynolds = (
            density * velocity_m_s * hydraulic_diameter_m / viscosity
            if viscosity
            else 0.0
        )
        rel_rough = (
            Q_(roughness_in, 'inch').to('m').magnitude / hydraulic_diameter_m
            if hydraulic_diameter_m
            else 0.0
        )
        friction_factor = self._friction_factor(reynolds, rel_rough, re_transition)
        if 0 < reynolds < re_transition and inner_od_in:
            # Concentric Poiseuille flow, expressed as a Darcy factor.
            # Δp/L = 8 μ v / [R² + r² - (R² - r²)/ln(R/r)].
            outer = hole_id_in / 2
            inner = inner_od_in / 2
            conductance = outer**2 + inner**2 - (outer**2 - inner**2) / math.log(outer / inner)
            friction_factor = 16 * hydraulic_diameter_in**2 / (reynolds * conductance)
        pressure_loss_psi = self._darcy_weisbach(
            friction_factor, length_m, hydraulic_diameter_m, density, velocity_m_s
        )
        length_in = Q_(length_m, 'm').to('inch').magnitude
        volume_gal = area_in2 * length_in / 231.0 if length_in else 0.0
        bottoms_up_time_min = volume_gal / rate_gpm if rate_gpm else 0.0

        return {
            "hydraulic_diameter_in": self._r(hydraulic_diameter_in, 4),
            "area_in2": self._r(area_in2, 3),
            "volume_gal": self._r(volume_gal, 1),
            "velocity_m_s": self._r(velocity_m_s, 3),
            "reynolds_number": self._r(reynolds, 1),
            "friction_factor": self._r(friction_factor, 5),
            "pressure_loss_psi": pressure_loss_psi,
            "bottoms_up_time_min": self._r(bottoms_up_time_min, 1),
        }

    def _friction_factor(self, reynolds: float, rel_rough: float, re_transition: float) -> float:
        if reynolds <= 0.0:
            return 0.0
        if reynolds < re_transition:
            return 64.0 / reynolds
        return (-1.8 * math.log10((rel_rough / 3.7) ** 1.11 + 6.9 / reynolds)) ** -2

    def _darcy_weisbach(
        self,
        friction_factor: float,
        length_m: float,
        diameter_m: float,
        density: float,
        velocity_m_s: float,
    ) -> float:
        if diameter_m <= 0.0:
            return 0.0
        delta_p_pa = friction_factor * (length_m / diameter_m) * 0.5 * density * velocity_m_s**2
        return Q_(delta_p_pa, 'Pa').to('psi').magnitude

    @staticmethod
    def _coalesce(*values):
        """Return the first non-``None`` value (last value is the default)."""
        for value in values:
            if value is not None:
                return value
        return values[-1] if values else None

    @staticmethod
    def _ppg_to_kgm3(ppg: float) -> float:
        return ppg * 119.826427

    @staticmethod
    def _gpm_to_m3s(gpm: float) -> float:
        return gpm * 0.003785411784 / 60.0

    @staticmethod
    def _r(value: float, digits: int = 3) -> float:
        return round(float(value), digits)
