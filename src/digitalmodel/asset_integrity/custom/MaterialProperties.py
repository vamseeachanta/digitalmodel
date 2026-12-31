"""Custom material property definitions for asset integrity."""

import logging
import math
import re
from numbers import Real

from digitalmodel.common import validate
from ..common.update_deep import update_deep_dictionary


ROUTED_FAMILIES = (
    "ASME B31",
    "API STD 2RD-2013",
    "API RP 1111-2009",
    "API RP 16Q",
    "API TR 5C3",
    "30 CFR Part 250",
)

# ASME B31.8 Table 841.1.8-1: T = 1.000 at 250 degF (121 degC) or less.
NO_DERATING_LIMIT_DEGF = 250


class MaterialProperties():

    def __init__(self, cfg):
        self.cfg = cfg

    def evaluate_material_properties(self):
        # Check both pipes before setup or mass evaluation can write to cfg:
        # every code first, then every design temperature (#3279 A79).
        active = [flag for flag in ("Outer_Pipe", "Inner_Pipe")
                  if self.cfg[flag] is not None]
        for pipe_flag in active:
            for condition in self.cfg["Design"]:
                for codes in condition["Code"]:
                    self._check_code(codes[pipe_flag])
        for pipe_flag in active:
            self._resolve_derating(pipe_flag)

        if self.cfg['Outer_Pipe'] is not None:
            self.get_material_properties(pipe_flag='Outer_Pipe')
            self.set_up_temperature_derating(pipe_flag='Outer_Pipe')
            self.evaluate_mass_and_weight_properties(pipe_flag='Outer_Pipe')
        if self.cfg['Inner_Pipe'] is not None:
            self.get_material_properties(pipe_flag='Inner_Pipe')
            self.set_up_temperature_derating(pipe_flag='Inner_Pipe')
            self.evaluate_mass_and_weight_properties(pipe_flag='Inner_Pipe')

    def check_design_codes(self):
        """Resolve every active pipe's design codes; raise before any output."""
        for pipe_flag in ("Outer_Pipe", "Inner_Pipe"):
            if self.cfg.get(pipe_flag) is None:
                continue
            for condition in self.cfg["Design"]:
                for codes in condition["Code"]:
                    self._check_code(codes[pipe_flag])

    def _resolve_derating(self, pipe_flag):
        """Return (condition, code, factor) for every code; write nothing."""
        for condition in self.cfg["Design"]:
            for codes in condition["Code"]:
                self._check_code(codes[pipe_flag])
        pending = []
        for index, condition in enumerate(self.cfg["Design"]):
            temperature = self._design_temperature(condition, pipe_flag, index)
            for codes in condition["Code"]:
                code = codes[pipe_flag]
                result = self.temperatureDerating(
                    {"Code": code, "temperature": temperature})
                pending.append((condition, code, result["temperature_derating"]))
        return pending

    @staticmethod
    def _design_temperature(condition, pipe_flag, index):
        """Governing (highest) Ambient/Operating/Maximum temperature, degF.

        Operating or Maximum must be given; an ambient value alone does not
        bound the service temperature. A level that is present for this pipe
        but ``None`` is refused rather than skipped (#3279 A79).
        """
        block = condition.get("Temperature")
        values = {}
        if isinstance(block, dict):
            for level, entry in block.items():
                if entry is None:
                    continue  # Optional levels default to null.
                if not isinstance(entry, dict) or not entry:
                    raise ValueError(f"design temperature {level} must map pipe names to degF")
                unknown = entry.keys() - {"Outer_Pipe", "Inner_Pipe"}
                if unknown:
                    raise ValueError(f"design temperature {level} has unknown pipe keys {unknown}")
                if pipe_flag in entry:
                    if entry[pipe_flag] is None:
                        raise ValueError(
                            f"design temperature {level} for {pipe_flag} in load "
                            f"condition {index} is given as None; temperature "
                            "de-rating is not established without it"
                        )
                    values[level] = entry[pipe_flag]
        if not values.keys() & {"Operating", "Maximum"}:
            raise ValueError(
                f"Operating or Maximum design temperature for {pipe_flag} is not "
                f"given in load condition {index}; temperature de-rating is not "
                "established without it"
            )
        values = list(values.values())
        for value in values:
            MaterialProperties._check_temperature(value)
        return max(values)

    @staticmethod
    def _check_temperature(temperature):
        if not isinstance(temperature, Real):
            raise ValueError("design temperature must be a finite number (degF)")
        try:
            validate.finite("design temperature (degF)", temperature)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

        if temperature < -459.67:
            raise ValueError("design temperature is below absolute zero (-459.67 degF)")

    @staticmethod
    def _check_code(code):
        if not isinstance(code, str):
            raise ValueError(f"Code {code!r} must be a string")
        if code == "Other":
            # No replacement curve is established for this selector (#4349).
            raise NotImplementedError(
                "temperature de-rating for Code 'Other' is not implemented because the "
                "former curve has no documented source; see DNV-OS-F101 (October 2013), "
                "Figure 2 for C-Mn de-rating. No replacement calculation is provided."
            )
        if not any(re.search(rf"\b{re.escape(family)}\b", code) for family in ROUTED_FAMILIES):
            raise ValueError(f"no temperature de-rating route for Code {code!r}")

    def set_up_temperature_derating(self, pipe_flag):
        # Resolve all codes and temperatures for this pipe before changing any
        # load condition.
        pending = self._resolve_derating(pipe_flag)

        for condition, code, factor in pending:
            update_deep_dictionary(
                condition, {"Material": {"temperature_derating": {pipe_flag: {code: factor}}}}
            )
            logging.info(
                "Material: Temperature derate check performed for %s, per code %s",
                pipe_flag, code,
            )

    def temperatureDerating(self, data):
        """Unit factor only inside the no-de-rating domain (#3279 A79).

        ASME B31.8 Table 841.1.8-1 gives T = 1.000 at 250 degF or less; API RP
        1111 takes its factor from ASME B31.8. The same 250 degF limit bounds the
        unit factor for every routed family. A qualified factor above it is not
        implemented, so a higher or missing design temperature is refused.
        """
        self._check_code(data["Code"])
        if "temperature" not in data:
            raise ValueError(
                f"design temperature is required for Code {data['Code']!r}; "
                "temperature de-rating is not established without it"
            )
        temperature = data["temperature"]
        self._check_temperature(temperature)
        if temperature > NO_DERATING_LIMIT_DEGF:
            raise ValueError(
                f"design temperature {temperature} degF is above the {NO_DERATING_LIMIT_DEGF} "
                f"degF no-de-rating limit for Code {data['Code']!r}; a qualified "
                "de-rating factor is not implemented"
            )
        data["temperature_derating"] = 1
        return data

    def get_material_properties(self, pipe_flag):
        pass
        # material = self.cfg[pipe_flag]['Material']['Material']
        # material_grade = self.cfg[pipe_flag]['Material_Grade']
        # self.cfg[pipe_flag]['Material'].update(self.cfg['Material'][material]['Grades'][material_grade])
        # self.cfg[pipe_flag]['Material'].update(self.cfg['Material'][material])

    def evaluate_mass_and_weight_properties(self, pipe_flag):
        pipe = self.cfg[pipe_flag]
        material = pipe['Material']['Material']
        density = validate.positive('Rho', self.cfg['Material'][material]['Rho'])
        ratio = validate.non_negative(
            'Coupling Mass Ratio', pipe['Manufacturing']['Coupling Mass Ratio'])
        section = pipe['section_properties']['pipe']
        area = validate.positive('A', section['A'])
        bore = validate.positive('Ai', section['Ai'])
        outside = validate.positive('Ao', section['Ao'])
        if not math.isclose(area, outside - bore):
            raise ValueError("pipe wall area A must equal Ao - Ai")
        for design in self.cfg['Design']:
            internal = validate.non_negative('InternalFluid', design['InternalFluid'][pipe_flag])
            external = validate.non_negative('ExternalFluid', design['ExternalFluid'][pipe_flag])
            # Areas in in² and densities in lb/in³ give lb/ft after multiplying by 12.
            mass = {'pipe': area * density * 12, 'internal_fluid': bore * internal * 12,
                    'buoyancy': outside * external * 12}
            mass['Coupling'] = mass['pipe'] * ratio
            mass['dry'] = mass['pipe'] + mass['Coupling'] + mass['internal_fluid']
            mass['wet'] = mass['dry'] - mass['buoyancy']
            update_deep_dictionary(design, {'mass': mass})
