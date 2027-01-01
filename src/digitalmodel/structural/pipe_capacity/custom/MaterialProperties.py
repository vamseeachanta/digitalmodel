"""Custom material property definitions for pipe calculations."""

import logging

from assetutilities.common.update_deep import update_deep_dictionary


ROUTED_FAMILIES = (
    "ASME B31",
    "API STD 2RD-2013",
    "API RP 1111-2009",
    "API RP 16Q",
    "API TR 5C3",
    "30 CFR Part 250",
)


class MaterialProperties:
    def __init__(self, cfg):
        self.cfg = cfg

    def check_temperature_routes(self):
        """Require a routed Code string for each active pipe in every design row."""
        design = self.cfg.get("Design") if isinstance(self.cfg, dict) else None
        if not isinstance(design, (list, tuple)) or not design:
            raise ValueError("Design must contain load conditions with Code entries")
        # Both keys are required before any writes. An inactive pipe is explicitly None.
        pipes = [key for key in ("Outer_Pipe", "Inner_Pipe") if self.cfg[key] is not None]
        for condition in design:
            rows = condition.get("Code") if isinstance(condition, dict) else None
            if not isinstance(rows, (list, tuple)) or not rows:
                raise ValueError("Each design condition requires Code entries")
            for codes in rows:
                for pipe_flag in pipes:
                    if not isinstance(codes, dict) or pipe_flag not in codes:
                        raise ValueError(f"Missing Code for {pipe_flag}")
                    self.temperatureDerating({"Code": codes[pipe_flag]})

    def evaluate_material_properties(self):
        """Evaluate the configured pipes only after all design codes pass routing."""
        self.check_temperature_routes()
        if self.cfg["Outer_Pipe"] is not None:
            self.get_material_properties(pipe_flag="Outer_Pipe")
            self.set_up_temperature_derating(pipe_flag="Outer_Pipe")
            self.evaluate_mass_and_weight_properties(pipe_flag="Outer_Pipe")
        if self.cfg["Inner_Pipe"] is not None:
            self.get_material_properties(pipe_flag="Inner_Pipe")
            self.set_up_temperature_derating(pipe_flag="Inner_Pipe")
            self.evaluate_mass_and_weight_properties(pipe_flag="Inner_Pipe")

    def set_up_temperature_derating(self, pipe_flag):
        # Resolve all codes for this pipe before changing any load condition.
        pending = []
        for condition in self.cfg["Design"]:
            for codes in condition["Code"]:
                code = codes[pipe_flag]
                result = self.temperatureDerating({"Code": code})
                pending.append((condition, code, result["temperature_derating"]))

        for condition, code, factor in pending:
            update_deep_dictionary(
                condition, {"Material": {"temperature_derating": {pipe_flag: {code: factor}}}}
            )
            logging.info(
                "Material: Temperature derate check performed for %s, per code %s",
                pipe_flag, code,
            )

    def temperatureDerating(self, data):
        """Set a unit factor for a dict with a supported, non-DNV Code string.

        The router has no DNV temperature correction. Even a mixed selector
        can activate the downstream DNV wall checks, so refuse it here.
        """
        code = data.get("Code") if isinstance(data, dict) else None
        if not isinstance(code, str):
            raise ValueError(f"Code {code!r} must be a string")
        if code == "Other":
            # No replacement curve is established for this selector (#4349).
            raise NotImplementedError(
                "temperature de-rating for Code 'Other' is not implemented because the "
                "former curve has no documented source; see DNV-OS-F101 (October 2013), "
                "Figure 2 for C-Mn de-rating. No replacement calculation is provided."
            )
        if "DNV" in code.upper() or not any(family in code for family in ROUTED_FAMILIES):
            raise ValueError(f"no temperature de-rating route for Code {code!r}")
        data["temperature_derating"] = 1
        return data

    def get_material_properties(self, pipe_flag):
        pass
        # material = self.cfg[pipe_flag]['Material']['Material']
        # material_grade = self.cfg[pipe_flag]['Material_Grade']
        # self.cfg[pipe_flag]['Material'].update(self.cfg['Material'][material]['Grades'][material_grade])
        # self.cfg[pipe_flag]['Material'].update(self.cfg['Material'][material])

    def evaluate_mass_and_weight_properties(self, pipe_flag):
        material = self.cfg[pipe_flag]["Material"]["Material"]
        material_density = self.cfg["Material"][material]["Rho"]
        for load_condition_index in range(0, len(self.cfg["Design"])):
            mass = {}
            mass["pipe"] = (
                self.cfg[pipe_flag]["section_properties"]["pipe"]["A"]
                * material_density
                * 12
            )
            mass["Coupling"] = (
                mass["pipe"]
                * self.cfg[pipe_flag]["Manufacturing"]["Coupling Mass Ratio"]
            )
            mass["internal_fluid"] = (
                self.cfg[pipe_flag]["section_properties"]["pipe"]["Ai"]
                * self.cfg["Design"][load_condition_index]["InternalFluid"][pipe_flag]
            ) * 12
            mass["dry"] = mass["pipe"] + mass["Coupling"] + mass["internal_fluid"]
            mass["buoyancy"] = (
                self.cfg[pipe_flag]["section_properties"]["pipe"]["Ao"]
                * self.cfg["Design"][load_condition_index]["ExternalFluid"][pipe_flag]
            ) * 12
            mass["wet"] = mass["dry"] - mass["buoyancy"]

            update_deep_dictionary(
                self.cfg["Design"][load_condition_index], {"mass": mass}
            )
