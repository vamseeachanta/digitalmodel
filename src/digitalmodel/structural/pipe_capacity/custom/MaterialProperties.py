"""Custom material property definitions for pipe calculations."""

import logging

from digitalmodel.infrastructure.utils.update_deep import update_deep_dictionary
from digitalmodel.common import validate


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
        pipes = [key for key in ("Outer_Pipe", "Inner_Pipe") if self.cfg.get(key) is not None]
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
                if not isinstance(code, str):
                    raise ValueError(f"Code {code!r} must be a string")
                inputs = {"Code": code}
                supplied = self._supplied_derating(condition, pipe_flag, code)
                if supplied is not None:
                    inputs["temperature_derating"] = supplied
                if "B31.8" in code and "Temperature" in condition:
                    inputs["temperature"] = self._governing_temperature(
                        condition["Temperature"], pipe_flag)
                result = self.temperatureDerating(inputs)
                pending.append((condition, code, result["temperature_derating"], supplied))

        for condition, code, factor, supplied in pending:
            update_deep_dictionary(
                condition, {"Material": {
                    "temperature_derating": {pipe_flag: {code: factor}},
                    "temperature_derating_calculated": {pipe_flag: {code: factor}},
                    "temperature_derating_supplied": {pipe_flag: {code: supplied}},
                }}
            )
            logging.info(
                "Material: Temperature derate check performed for %s, per code %s",
                pipe_flag, code,
            )

    @staticmethod
    def _governing_temperature(temperatures, pipe_flag):
        """Highest supplied pipe temperature in degF; every supplied row is required.

        Omitting ``Temperature`` from the design case is allowed: no derating
        by temperature applies. A ``Temperature`` that is given must be either
        one number or a mapping of rows (for example Operating, Maximum), each
        a mapping with a value for this pipe. Accepted domain for every value:
        real and finite (no Booleans, NaN, None, text, complex, date or time
        values); temperatureDerating then requires -459.67 to 450 degF. A null
        ``Temperature``, an empty mapping, or a row that is null, empty or has
        no value for this pipe is refused, so a missing maximum can never be
        replaced by a lower operating temperature.
        """
        if not isinstance(temperatures, dict):
            return validate.finite("Temperature", temperatures)
        if not temperatures:
            raise ValueError("Temperature is empty: give pipe temperatures in degF")
        values = []
        for name, row in temperatures.items():
            if not isinstance(row, dict) or pipe_flag not in row:
                raise ValueError(
                    f"Temperature.{name} has no {pipe_flag} value in degF")
            values.append(validate.finite(f"Temperature.{name}.{pipe_flag}", row[pipe_flag]))
        return max(values)

    @staticmethod
    def _supplied_derating(condition, pipe_flag, code):
        """The factor the user supplied, never a factor this class wrote before.

        ``temperature_derating`` holds the result after a run. A value equal to
        the one recorded in ``temperature_derating_calculated`` is that result,
        so the supplied factor kept in ``temperature_derating_supplied`` (None
        when none was given) is used; any other value is a new supplied factor.
        Each explicit factor must be a finite real in (0, 1]. Only the stored
        record of an omitted factor may be None.
        """
        material = condition.get("Material", {})
        current = material.get("temperature_derating", {}).get(pipe_flag, {})
        calculated = material.get("temperature_derating_calculated", {}).get(pipe_flag, {})
        if code in current:
            # Validate before equality. A Boolean or complex value can equal
            # the previous numeric result, and explicit null is never omission.
            factor = validate.in_range("temperature_derating", current[code],
                                       0, 1, low_inclusive=False)
            if code not in calculated or factor != calculated[code]:
                return factor
        return material.get("temperature_derating_supplied", {}).get(pipe_flag, {}).get(code)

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
        factor = validate.in_range(
            "temperature_derating", data.get("temperature_derating", 1), 0, 1, low_inclusive=False
        )
        if "B31.8" in code and "temperature" in data:
            # US gas pipe, 49 CFR 192.115 (2025), linear interpolation in degF.
            temp = validate.in_range("temperature", data["temperature"], -459.67, 450)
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
        """Mass per foot of this pipe, and of the system from nonoverlapping volumes.

        Areas in in², densities in lb/in³, results in lb/ft. Accepted domain:
        real, finite, nonnegative areas and densities (no Booleans, NaN, None,
        text, complex or time values). ``mass_by_pipe`` holds each pipe alone in
        its own fluids. ``mass`` is the system: with an inner pipe, the outer
        pipe's InternalFluid fills the annulus (outer Ai less inner Ao), the
        inner pipe's InternalFluid fills its bore and only the outer pipe's
        outside area displaces the ExternalFluid.
        """
        material = self.cfg[pipe_flag]["Material"]["Material"]
        material_density = validate.non_negative("Rho", self.cfg["Material"][material]["Rho"])
        section = self.cfg[pipe_flag]["section_properties"]["pipe"]
        areas = {key: validate.non_negative(key, section[key]) for key in ("A", "Ai", "Ao")}
        ratio = validate.non_negative(
            "Coupling Mass Ratio", self.cfg[pipe_flag]["Manufacturing"]["Coupling Mass Ratio"]
        )
        for case in self.cfg["Design"]:
            internal = validate.non_negative("InternalFluid", case["InternalFluid"][pipe_flag])
            external = validate.non_negative("ExternalFluid", case["ExternalFluid"][pipe_flag])
            mass = {"pipe": areas["A"] * material_density * 12}
            mass["Coupling"] = mass["pipe"] * ratio
            mass["internal_fluid"] = areas["Ai"] * internal * 12
            mass["dry"] = mass["pipe"] + mass["Coupling"] + mass["internal_fluid"]
            mass["buoyancy"] = areas["Ao"] * external * 12
            mass["wet"] = mass["dry"] - mass["buoyancy"]
            by_pipe = case.setdefault("mass_by_pipe", {})
            by_pipe[pipe_flag] = mass
            case["mass"] = self._system_mass(case)

    def _system_mass(self, case):
        present = [flag for flag in ("Outer_Pipe", "Inner_Pipe") if self.cfg.get(flag) is not None]
        by_pipe = case["mass_by_pipe"]
        if not all(flag in by_pipe for flag in present):
            return dict(by_pipe[next(flag for flag in present if flag in by_pipe)])
        if present != ["Outer_Pipe", "Inner_Pipe"]:
            return dict(by_pipe[present[0]])
        outer, inner = (self.cfg[flag]["section_properties"]["pipe"] for flag in present)
        annulus_area = outer["Ai"] - inner["Ao"]
        if annulus_area < 0:
            raise ValueError("Inner_Pipe outside area exceeds the Outer_Pipe bore")
        annulus_fluid = case["InternalFluid"]["Outer_Pipe"]
        if case["ExternalFluid"]["Inner_Pipe"] != annulus_fluid:
            raise ValueError(
                "Inner_Pipe ExternalFluid must equal Outer_Pipe InternalFluid: both are the annulus fluid"
            )
        mass = {key: sum(by_pipe[flag][key] for flag in present) for key in ("pipe", "Coupling")}
        mass["internal_fluid"] = (
            by_pipe["Inner_Pipe"]["internal_fluid"] + annulus_area * annulus_fluid * 12
        )
        mass["dry"] = mass["pipe"] + mass["Coupling"] + mass["internal_fluid"]
        mass["buoyancy"] = by_pipe["Outer_Pipe"]["buoyancy"]
        mass["wet"] = mass["dry"] - mass["buoyancy"]
        return mass
