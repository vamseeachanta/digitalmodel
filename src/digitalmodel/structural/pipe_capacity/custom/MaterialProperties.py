"""Custom material property definitions for pipe calculations."""

import logging

from digitalmodel.infrastructure.utils.update_deep import update_deep_dictionary
from digitalmodel.structural.pipe_capacity.api_std_2rd import is_finite_real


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

    def evaluate_material_properties(self):
        # Check both pipes before setup or mass evaluation can write to cfg.
        for pipe_flag in ("Outer_Pipe", "Inner_Pipe"):
            if self.cfg[pipe_flag] is None:
                continue
            for condition in self.cfg["Design"]:
                for codes in condition["Code"]:
                    self.temperatureDerating({"Code": codes[pipe_flag]})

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
                if not isinstance(code, str):
                    raise ValueError(f"Code {code!r} must be a string")
                inputs = {"Code": code}
                factors = condition.get("Material", {}).get("temperature_derating", {}).get(pipe_flag, {})
                if code in factors:
                    inputs["temperature_derating"] = factors[code]
                if "B31.8" in code and condition.get("Temperature") is not None:
                    temperatures = condition["Temperature"]
                    if isinstance(temperatures, dict):
                        values = [row[pipe_flag] for row in temperatures.values()
                                  if isinstance(row, dict) and pipe_flag in row]
                        if not values or not all(is_finite_real(t) for t in values):
                            raise ValueError("Temperature requires finite pipe temperatures in degF")
                        temperatures = max(values)
                    inputs["temperature"] = temperatures
                result = self.temperatureDerating(inputs)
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
        code = data["Code"]
        if not isinstance(code, str):
            raise ValueError(f"Code {code!r} must be a string")
        if code == "Other":
            # No replacement curve is established for this selector (#4349).
            raise NotImplementedError(
                "temperature de-rating for Code 'Other' is not implemented because the "
                "former curve has no documented source; see DNV-OS-F101 (October 2013), "
                "Figure 2 for C-Mn de-rating. No replacement calculation is provided."
            )
        if not any(family in code for family in ROUTED_FAMILIES):
            raise ValueError(f"no temperature de-rating route for Code {code!r}")
        factor = data.get("temperature_derating", 1)
        if not is_finite_real(factor) or not 0 < factor <= 1:
            raise ValueError("temperature_derating must be in (0, 1]")
        if "B31.8" in code and "temperature" in data:
            # US gas pipe, 49 CFR 192.115 (2025), linear interpolation in degF.
            temp = data["temperature"]
            if not is_finite_real(temp) or not -459.67 <= temp <= 450:
                raise ValueError("temperature outside the implemented range in degF")
            points = [(250, 1), (300, .967), (350, .933), (400, .900), (450, .867)]
            for (t0, f0), (t1, f1) in zip(points, points[1:]):
                if temp <= t1:
                    factor = min(factor, f0 + (f1 - f0) * max(temp - t0, 0) / (t1 - t0))
                    break
        data["temperature_derating"] = factor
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

            case = self.cfg["Design"][load_condition_index]
            by_pipe = case.setdefault("mass_by_pipe", {})
            by_pipe[pipe_flag] = mass
            case["mass"] = {
                key: sum(values[key] for flag, values in by_pipe.items() if self.cfg.get(flag) is not None)
                for key in mass
            }
