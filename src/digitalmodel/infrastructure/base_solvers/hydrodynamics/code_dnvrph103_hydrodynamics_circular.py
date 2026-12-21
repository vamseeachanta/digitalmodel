import math
from scipy import interpolate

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

        structure = self.cfg["inputs"]["name"]
        buoy_6d["6DBuoys"]["New"][0] = structure
        buoy_6d["6DBuoys"][structure] = buoy_6d["6DBuoys"].pop("structure")

        buoy_data = buoy_6d["6DBuoys"][structure]

        self.update_6d_buoy_translational(properties, zone, buoy_data)

        self.update_6d_buoy_inertia(properties, buoy_data)

        self.update_6d_buoy_rotational(properties, zone, buoy_data)

        shape_coordinates = properties["shape_coordinates"]
        buoy_data.update({"VertexX, VertexY, VertexZ": shape_coordinates})

        return buoy_6d

    def get_translational_x_ca(self):
        dimensions = self.get_x_dimensions()

        perforation_ratio = self.cfg["inputs"]["perforation_ratio"]["x"]
        added_mass, ca = self.get_translational_ca(
            dimensions, perforation_ratio, direction="x"
        )

        return added_mass, ca

    def get_translational_y_ca(self):
        dimensions = self.get_y_dimensions()

        perforation_ratio = self.cfg["inputs"]["perforation_ratio"]["y"]
        added_mass, ca = self.get_translational_ca(
            dimensions, perforation_ratio, direction="y"
        )

        return added_mass, ca

    def get_translational_z_ca(self):
        dimensions = self.get_z_dimensions()

        perforation_ratio = self.cfg["inputs"]["perforation_ratio"]["z"]
        added_mass, ca = self.get_translational_ca(
            dimensions, perforation_ratio, direction="z"
        )

        return added_mass, ca

    def get_translational_ca(self, dimensions, perforation_ratio, direction):
        b_over_a = dimensions["b"] / dimensions["a"]

        if direction in ["x", "y"]:
            ratio = self.cfg["look_up"]["cylinder"]["added_mass"]["ratio"]
            value = self.cfg["look_up"]["cylinder"]["added_mass"]["value"]
        else:
            ratio = self.cfg["look_up"]["plate"]["added_mass"]["ratio"]
            value = self.cfg["look_up"]["plate"]["added_mass"]["value"]

        f = interpolate.interp1d(ratio, value)
        c = float(f(b_over_a))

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

        mass_added_with_perforation = self.get_mass_added_with_perforation(
            mass_added, perforation_ratio
        )
        ca = mass_added_with_perforation / dimensions["volume"] / self.cfg["rho_water"]

        return mass_added_with_perforation, ca

    def get_translational_x_cd(self):

        dimensions = self.get_x_dimensions()
        perforation_ratio = self.cfg["inputs"]["perforation_ratio"]["x"]

        return self.get_translational_cd(dimensions, perforation_ratio, direction="x")

    def get_translational_y_cd(self):

        dimensions = self.get_y_dimensions()
        perforation_ratio = self.cfg["inputs"]["perforation_ratio"]["y"]

        return self.get_translational_cd(dimensions, perforation_ratio, direction="y")

    def get_translational_z_cd(self):

        dimensions = self.get_z_dimensions()
        perforation_ratio = self.cfg["inputs"]["perforation_ratio"]["z"]

        return self.get_translational_cd(dimensions, perforation_ratio, direction="z")

    def get_translational_cd(self, dimensions, perforation_ratio, direction):

        if direction in ["x", "y"]:
            drag_area = dimensions["a"] * dimensions["b"] * (1 - perforation_ratio)

            b_over_a = dimensions["b"] / dimensions["a"]

            ratio = self.cfg["look_up"]["cylinder"]["drag"]["normal"]["ratio"]
            value = self.cfg["look_up"]["cylinder"]["drag"]["normal"]["value"]

            f = interpolate.interp1d(ratio, value)
            deep = f(b_over_a)

        else:

            drag_area = math.pi * dimensions["a"] ** 2 / 4 * (1 - perforation_ratio)

            c_over_a = dimensions["c"] / dimensions["a"]

            ratio = self.cfg["look_up"]["cylinder"]["drag"]["axial"]["ratio"]
            value = self.cfg["look_up"]["cylinder"]["drag"]["axial"]["value"]

            f = interpolate.interp1d(ratio, value)
            deep = f(c_over_a)

        deep = deep.tolist()
        splash = self.get_splash_from_deep_drag(deep)

        cd = {"deep": deep, "splash": splash}

        return drag_area, cd

    def get_x_dimensions(self):
        a = min(self.cfg["inputs"]["r"], self.cfg["inputs"]["h"])
        b = max(self.cfg["inputs"]["r"], self.cfg["inputs"]["h"])
        c = self.cfg["inputs"]["r"]
        volume = (
            self.cfg["inputs"]["m_air"] - self.cfg["inputs"]["m_water"]
        ) / self.cfg["rho_water"]

        dimensions = {"a": a, "b": b, "c": c, "volume": volume}

        return dimensions

    def get_y_dimensions(self):
        a = min(self.cfg["inputs"]["r"], self.cfg["inputs"]["h"])
        b = max(self.cfg["inputs"]["r"], self.cfg["inputs"]["h"])
        c = self.cfg["inputs"]["r"]
        volume = (
            self.cfg["inputs"]["m_air"] - self.cfg["inputs"]["m_water"]
        ) / self.cfg["rho_water"]

        dimensions = {"a": a, "b": b, "c": c, "volume": volume}

        return dimensions

    def get_z_dimensions(self):
        a = b = self.cfg["inputs"]["r"]
        c = self.cfg["inputs"]["h"]
        volume = (
            self.cfg["inputs"]["m_air"] - self.cfg["inputs"]["m_water"]
        ) / self.cfg["rho_water"]

        dimensions = {"a": a, "b": b, "c": c, "volume": volume}

        return dimensions

    def get_shape_coordinates(self):
        x_half = self.cfg["inputs"]["r"] / 2
        y_half = self.cfg["inputs"]["r"] / 2
        z_half = self.cfg["inputs"]["h"] / 2

        shape_coordinates = []
        shape_coordinates.append([x_half, y_half, z_half])
        shape_coordinates.append([-x_half, y_half, z_half])
        shape_coordinates.append([-x_half, -y_half, z_half])
        shape_coordinates.append([x_half, -y_half, z_half])
        shape_coordinates.append([x_half, y_half, -z_half])
        shape_coordinates.append([-x_half, y_half, -z_half])
        shape_coordinates.append([-x_half, -y_half, -z_half])
        shape_coordinates.append([x_half, -y_half, -z_half])

        return shape_coordinates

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
        r = inputs["r"]
        h = inputs["h"]

        ca_x = self.get_ca_intertial_x(r, r, h)
        ca_y = self.get_ca_intertial_y(r, r, h)
        ca_z = self.get_ca_intertial_z(r, r, h)

        ca = {"x": ca_x, "y": ca_y, "z": ca_z}

        return ca
