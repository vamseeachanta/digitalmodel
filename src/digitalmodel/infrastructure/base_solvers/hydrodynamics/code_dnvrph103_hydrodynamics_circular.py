import math

from digitalmodel.infrastructure.base_solvers.hydrodynamics.buoy_base import (
    DNVRPH103BuoyBase,
)


class DNVRPH103_hydrodynamics_circular(DNVRPH103BuoyBase):
    def update_6d_buoy(self, buoy_6d_template, properties, zone):
        buoy_6d = buoy_6d_template.copy()

        if "BaseFile" in self.cfg.inputs:
            buoy_6d["BaseFile"] = self.cfg.inputs["BaseFile"]
        else:
            buoy_6d.pop("BaseFile")

        return self._populate_buoy(buoy_6d, properties, zone)

    def get_translational_x_ca(self):
        return self.get_translational_ca(*self._x_inputs(), direction="x")

    def get_translational_y_ca(self):
        return self.get_translational_ca(*self._y_inputs(), direction="y")

    def get_translational_z_ca(self):
        return self.get_translational_ca(*self._z_inputs(), direction="z")

    def get_translational_ca(self, dimensions, perforation_ratio, direction):
        b_over_a = dimensions["b"] / dimensions["a"]

        body = "cylinder" if direction in ["x", "y"] else "plate"
        table = self.cfg["look_up"][body]["added_mass"]
        c = float(self._interpolate(table, b_over_a))

        if direction in ["x", "y"]:
            mass_added = (
                c
                * math.pi
                * self.cfg["rho_water"]
                * self.cfg["inputs"]["h"]
                * self.cfg["inputs"]["r"] ** 2
                / 4
            )

        else:
            lambda_0 = math.sqrt(dimensions["a"] * dimensions["b"]) / (
                dimensions["c"] + math.sqrt(dimensions["a"] * dimensions["b"])
            )
            term_1 = (
                self.cfg["rho_water"]
                * 2
                / math.pi
                * 4
                / 3
                * math.pi
                * (dimensions["a"] / 2) ** 3
            )
            term_2 = 1 + math.sqrt((1 - lambda_0**2) / (2 * (1 + lambda_0**2)))
            mass_added = term_1 * term_2

        return self._added_mass_and_ca(mass_added, perforation_ratio, dimensions)

    def get_translational_x_cd(self):
        return self.get_translational_cd(*self._x_inputs(), direction="x")

    def get_translational_y_cd(self):
        return self.get_translational_cd(*self._y_inputs(), direction="y")

    def get_translational_z_cd(self):
        return self.get_translational_cd(*self._z_inputs(), direction="z")

    def get_translational_cd(self, dimensions, perforation_ratio, direction):
        if direction in ["x", "y"]:
            drag_area = dimensions["a"] * dimensions["b"] * (1 - perforation_ratio)
            ratio = dimensions["b"] / dimensions["a"]
            table = self.cfg["look_up"]["cylinder"]["drag"]["normal"]
        else:
            drag_area = math.pi * dimensions["a"] ** 2 / 4 * (1 - perforation_ratio)
            ratio = dimensions["c"] / dimensions["a"]
            table = self.cfg["look_up"]["cylinder"]["drag"]["axial"]

        return drag_area, self._drag_coefficients(table, ratio)

    def get_x_dimensions(self):
        return self._axis_dimensions("r", "h", "r")

    def get_y_dimensions(self):
        return self._axis_dimensions("r", "h", "r")

    def get_z_dimensions(self):
        return self._axis_dimensions("r", "r", "h")

    def get_shape_coordinates(self):
        x_half = self.cfg["inputs"]["r"] / 2
        y_half = self.cfg["inputs"]["r"] / 2
        z_half = self.cfg["inputs"]["h"] / 2

        return self._vertices(x_half, y_half, z_half)

    def get_mass_moment_of_inertia(self):
        """Estimate uniform-cylinder inertia through CoM in kg.m^2.

        Preserve the existing radius convention R = r/2. Integrating squared
        distance from each centred axis gives m*(R^2/4+h^2/12) transversely
        and m*R^2/2 axially. CoG locates CoM relative to the buoy origin;
        the exported intrinsic moments require no parallel-axis shift.
        """
        inputs = self.cfg["inputs"]
        m_air = inputs["m_air"]
        r = inputs["r"]
        h = inputs["h"]

        Ix = 1 / 12 * m_air * (3 * (r / 2) ** 2 + h**2)

        Iy = 1 / 12 * m_air * (h**2 + 3 * (r / 2) ** 2)

        Iz = 1 / 2 * m_air * (r / 2) ** 2

        I = {"Ix": Ix, "Iy": Iy, "Iz": Iz}

        return I

    def get_hydrodynamic_intertia(self):
        inputs = self.cfg["inputs"]
        r = inputs["r"]
        h = inputs["h"]

        rho_water = self.cfg["rho_water"]
        volume = (inputs["m_air"] - inputs["m_water"]) / rho_water

        I_x = volume * rho_water / 1000 * (3 * r**2 + h**2) / 12
        I_y = volume * rho_water / 1000 * (h**2 + 3 * r**2) / 12
        I_z = volume * rho_water / 1000 / 2 * (r / 2) ** 2

        I = {"x": I_x, "y": I_y, "z": I_z}

        return I

    def get_area_moment_of_inertia_by_type(self, translational_properties, type):

        inputs = self.cfg["inputs"]
        r = inputs["r"]
        h = inputs["h"]

        am_x = am_y = (
            translational_properties["cd"][type]["y"] * r * h**4 / 32
            + translational_properties["cd"][type]["z"] * r**5 / 60
        )

        am_z = translational_properties["cd"][type]["x"] * h * r**4 / 16

        am = {"x": am_x, "y": am_y, "z": am_z}

        return am

    def get_added_inertia_coefficient(self):
        inputs = self.cfg["inputs"]
        return self._added_inertia_coefficients(inputs["r"], inputs["r"], inputs["h"])
