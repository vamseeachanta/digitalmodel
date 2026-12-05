"""Custom material property definitions for asset integrity."""

import logging

from ..common.update_deep import update_deep_dictionary


ROUTED_FAMILIES = (
    "ASME",
    "API STD 2RD-2013",
    "API RP 1111-2009",
    "API RP 16Q",
    "API TR 5C3",
    "30 CFR Part 250",
)


class MaterialProperties():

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
                    self.temperatureDerating({"Code": codes[pipe_flag]})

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
        code = data["Code"]
        if not isinstance(code, str):
            raise ValueError(
                f"Temperature de-rating code must be a string. Received {code!r} "
                f"({type(code).__name__})."
            )
        if code == "Other":
            # No replacement curve is established for this selector (#4349).
            raise NotImplementedError(
                "temperature de-rating for Code 'Other' is not implemented because the "
                "former curve has no documented source; see DNV-OS-F101 (October 2013), "
                "Figure 2 for C-Mn de-rating. No replacement calculation is provided."
            )
        if not any(family in code for family in ROUTED_FAMILIES):
            raise ValueError(
                f"Unrouted temperature de-rating code {code!r}. "
                f"Routed families: {', '.join(ROUTED_FAMILIES)}"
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
        material = self.cfg[pipe_flag]['Material']['Material']
        material_density = self.cfg['Material'][material]['Rho']
        for load_condition_index in range(0, len(self.cfg['Design'])):
            mass = {}
            mass['pipe'] = self.cfg[pipe_flag]['section_properties']['pipe'][
                'A'] * material_density * 12
            mass['Coupling'] = mass['pipe'] * self.cfg[pipe_flag][
                'Manufacturing']['Coupling Mass Ratio']
            mass['internal_fluid']= (self.cfg[pipe_flag]['section_properties']['pipe']['Ai'] \
                          * self.cfg['Design'][load_condition_index]['InternalFluid'][pipe_flag])*12
            mass['dry'] = mass['pipe'] + mass['Coupling'] + mass[
                'internal_fluid']
            mass['buoyancy'] = (self.cfg[pipe_flag]['section_properties']['pipe']['Ao'] \
            * self.cfg['Design'][load_condition_index]['ExternalFluid'][pipe_flag])*12
            mass['wet'] = mass['dry'] - mass['buoyancy']

            update_deep_dictionary(self.cfg['Design'][load_condition_index],
                                   {'mass': mass})
