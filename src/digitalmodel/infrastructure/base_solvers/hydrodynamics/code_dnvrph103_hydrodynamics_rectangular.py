import math
import logging
from collections.abc import Mapping
from numbers import Real
from scipy import interpolate
from digitalmodel.infrastructure.base_solvers.hydrodynamics.buoy_base import (
    DNVRPH103BuoyBase,
)


class DNVRPH103_hydrodynamics_rectangular(DNVRPH103BuoyBase):
    def update_6d_buoy(self, buoy_6d_template, properties, zone):
        buoy_6d = buoy_6d_template.copy()
        if "BaseFile" in self.cfg.inputs:
            buoy_6d.update({"BaseFile": self.cfg.inputs["BaseFile"]})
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
        added_mass, ca = self.get_translational_ca(dimensions, perforation_ratio)

        return added_mass, ca

    def get_translational_y_ca(self):
        dimensions = self.get_y_dimensions()

        perforation_ratio = self.cfg["inputs"]["perforation_ratio"]["y"]
        added_mass, ca = self.get_translational_ca(dimensions, perforation_ratio)

        return added_mass, ca

    def get_translational_z_ca(self):
        dimensions = self.get_z_dimensions()

        perforation_ratio = self.cfg["inputs"]["perforation_ratio"]["z"]
        added_mass, ca = self.get_translational_ca(dimensions, perforation_ratio)

        return added_mass, ca

    def get_translational_ca(self, dimensions, perforation_ratio):
        b_over_a = dimensions["b"] / dimensions["a"]
        ratio = self.cfg["look_up"]["plate"]["added_mass"]["ratio"]
        value = self.cfg["look_up"]["plate"]["added_mass"]["value"]

        f = interpolate.interp1d(ratio, value)
        c = float(f(b_over_a))
        lambda_0 = math.sqrt(dimensions["a"] * dimensions["b"]) / (
            dimensions["c"] + math.sqrt(dimensions["a"] * dimensions["b"])
        )

        mass_added_term_1 = (
            c
            * math.pi
            / 4
            * self.cfg["rho_water"]
            * dimensions["a"] ** 2
            * dimensions["b"]
        )
        mass_added_term_2 = 1 + math.sqrt(
            (1 - lambda_0**2) / (2 * (1 + lambda_0**2))
        )
        mass_added = mass_added_term_1 * mass_added_term_2

        mass_added_with_perforation = self.get_mass_added_with_perforation(
            mass_added, perforation_ratio
        )
        ca = mass_added_with_perforation / dimensions["volume"] / self.cfg["rho_water"]

        return mass_added_with_perforation, ca

    def get_translational_x_cd(self):

        dimensions = self.get_x_dimensions()
        perforation_ratio = self.cfg["inputs"]["perforation_ratio"]["x"]

        return self.get_translational_cd(dimensions, perforation_ratio)

    def get_translational_y_cd(self):

        dimensions = self.get_y_dimensions()
        perforation_ratio = self.cfg["inputs"]["perforation_ratio"]["y"]

        return self.get_translational_cd(dimensions, perforation_ratio)

    def get_translational_z_cd(self):

        dimensions = self.get_z_dimensions()
        perforation_ratio = self.cfg["inputs"]["perforation_ratio"]["z"]

        return self.get_translational_cd(dimensions, perforation_ratio)

    def get_translational_cd(self, dimensions, perforation_ratio):
        drag_area = dimensions["a"] * dimensions["b"] * (1 - perforation_ratio)
        aspect_ratio = dimensions["c"] / math.sqrt((dimensions["a"] * dimensions["b"]))

        if aspect_ratio < 1:
            b_over_a = dimensions["b"] / dimensions["a"]
            ratio = self.cfg["look_up"]["plate"]["drag"]["ratio"]
            value = self.cfg["look_up"]["plate"]["drag"]["value"]

            f = interpolate.interp1d(ratio, value)
            deep = f(b_over_a)
        else:
            ratio = self.cfg["look_up"]["prism"]["drag"]["ratio"]
            value = self.cfg["look_up"]["prism"]["drag"]["value"]

            f = interpolate.interp1d(ratio, value)
            deep = f(aspect_ratio)

        deep = deep.tolist()
        splash = self.get_splash_from_deep_drag(deep)

        cd = {"deep": deep, "splash": splash}

        return drag_area, cd

    def get_x_dimensions(self):
        a = min(self.cfg["inputs"]["h"], self.cfg["inputs"]["w"])
        b = max(self.cfg["inputs"]["h"], self.cfg["inputs"]["w"])
        c = self.cfg["inputs"]["l"]
        volume = (
            self.cfg["inputs"]["m_air"] - self.cfg["inputs"]["m_water"]
        ) / self.cfg["rho_water"]

        dimensions = {"a": a, "b": b, "c": c, "volume": volume}

        return dimensions

    def get_y_dimensions(self):
        a = min(self.cfg["inputs"]["h"], self.cfg["inputs"]["l"])
        b = max(self.cfg["inputs"]["h"], self.cfg["inputs"]["l"])
        c = self.cfg["inputs"]["w"]
        volume = (
            self.cfg["inputs"]["m_air"] - self.cfg["inputs"]["m_water"]
        ) / self.cfg["rho_water"]

        dimensions = {"a": a, "b": b, "c": c, "volume": volume}

        return dimensions

    def get_z_dimensions(self):
        a = min(self.cfg["inputs"]["w"], self.cfg["inputs"]["l"])
        b = max(self.cfg["inputs"]["w"], self.cfg["inputs"]["l"])
        c = self.cfg["inputs"]["h"]
        volume = (
            self.cfg["inputs"]["m_air"] - self.cfg["inputs"]["m_water"]
        ) / self.cfg["rho_water"]

        dimensions = {"a": a, "b": b, "c": c, "volume": volume}

        return dimensions

    def get_shape_coordinates(self):
        x_half = self.cfg["inputs"]["l"] / 2
        y_half = self.cfg["inputs"]["w"] / 2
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
        """Estimate homogeneous-box inertia about the centre of mass (kg.m^2).

        Length/width/height follow the local principal x/y/z directions.
        This is a box estimate, not a reconstruction of component masses.
        Alternatively, inputs.moments_of_inertia_at_cog shall contain Ix/Iy/Iz
        in kg.m^2, about principal axes parallel to local x/y/z through CoM.
        Those supplied values override the box estimate; full tensors and
        inertia about any other reference point are not supported. Alignment
        and the underlying mass distribution remain the caller's responsibility.
        The supplied CoG locates the mass centre relative to the buoy origin;
        it does not change intrinsic inertia or establish mass distribution.

        Source: OpenStax, University Physics Volume 1 (2016), section 10.5,
        Eq. 10.19: integrate (y^2 + z^2) dm over a uniform centred box.
        https://openstax.org/books/university-physics-volume-1/pages/10-5-calculating-moments-of-inertia
        Orcina, OrcaFlex online help, "6D buoys: Common data", sections
        "Mass moments of inertia" and "Centre of mass" (accessed 2026-10-19):
        https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoys,Commondata.htm
        The export requires inertia through CoM, so no parallel-axis shift
        (OpenStax Eq. 10.20) to the buoy origin is applied.
        """
        inputs = self.cfg["inputs"]
        if "moments_of_inertia_at_cog" in inputs:
            return self._get_supplied_mass_inertia(inputs["moments_of_inertia_at_cog"])
        if any(inputs.get("cog", {}).get(axis, 0) != 0 for axis in ("x", "y", "z")):
            logging.getLogger(__name__).warning(
                "Using homogeneous-box estimate with displaced CoG; dimensions "
                "and CoG do not define the mass distribution. Supply "
                "moments_of_inertia_at_cog for known principal moments."
            )
        m_air = inputs["m_air"]
        length = inputs["l"]
        width = inputs["w"]
        height = inputs["h"]

        # OpenStax (2016), section 10.5, Eq. 10.19: the centred integral
        # of u^2 over an edge of length a, divided by a, is a^2 / 12.
        return {
            "Ix": 1 / 12 * m_air * (width**2 + height**2),
            "Iy": 1 / 12 * m_air * (height**2 + length**2),
            "Iz": 1 / 12 * m_air * (length**2 + width**2),
        }

    def _get_supplied_mass_inertia(self, supplied):
        """Validate positive finite principal moments for a 3D mass distribution."""
        error = (
            "moments_of_inertia_at_cog requires exactly Ix, Iy, Iz in kg.m^2; "
            "values must be positive finite numbers satisfying triangle inequalities"
        )
        if not isinstance(supplied, Mapping) or set(supplied) != {"Ix", "Iy", "Iz"}:
            raise ValueError(error)
        inertia = {}
        for axis in ("Ix", "Iy", "Iz"):
            value = supplied[axis]
            if isinstance(value, bool) or not isinstance(value, Real):
                raise ValueError(error)
            try:
                value = float(value)
            except (OverflowError, ValueError) as exc:
                raise ValueError(error) from exc
            if not math.isfinite(value) or value <= 0:
                raise ValueError(error)
            inertia[axis] = value
        # OpenStax (2016), section 10.5, Eq. 10.19:
        # Iy + Iz - Ix = 2 * integral x^2 dm >= 0, with cyclic permutations.
        # Allow relative binary rounding at the planar boundary (e.g. 0.8
        # versus 0.7 + 0.1), without an absolute tolerance that would admit
        # impossible moments at small scales. If the sum overflows, any finite
        # largest value is necessarily less than that sum.
        smallest, middle, largest = sorted(inertia.values())
        total = middle + smallest
        if largest > total and not math.isclose(largest, total, rel_tol=1e-15):
            raise ValueError(error)
        return inertia

    def get_hydrodynamic_intertia(self):
        inputs = self.cfg["inputs"]
        l = inputs["l"]
        w = inputs["w"]
        h = inputs["h"]
        rho_water = self.cfg["rho_water"]
        volume = (inputs["m_air"] - inputs["m_water"]) / rho_water

        I_x = volume * rho_water / 1000 * (w**2 + h**2) / 12
        I_y = volume * rho_water / 1000 * (h**2 + l**2) / 12
        I_z = volume * rho_water / 1000 * (l**2 + w**2) / 12

        I = {"x": I_x, "y": I_y, "z": I_z}

        return I

    def get_area_moment_of_inertia_by_type(self, translational_properties, type):

        inputs = self.cfg["inputs"]
        l = inputs["l"]
        w = inputs["w"]
        h = inputs["h"]
        am_x = (
            translational_properties["cd"][type]["y"] * l * h**4
            + translational_properties["cd"][type]["z"] * l * w**4
        ) / 32

        am_y = (
            translational_properties["cd"][type]["x"] * w * h**4
            + translational_properties["cd"][type]["z"] * w * l**4
        ) / 32

        am_z = (
            translational_properties["cd"][type]["x"] * h * w**4
            + translational_properties["cd"][type]["y"] * h * l**4
        ) / 32

        am = {"x": am_x, "y": am_y, "z": am_z}

        return am

    def get_added_inertia_coefficient(self):
        inputs = self.cfg["inputs"]
        l = inputs["l"]
        w = inputs["w"]
        h = inputs["h"]

        ca_x = self.get_ca_intertial_x(l, w, h)
        ca_y = self.get_ca_intertial_y(l, w, h)
        ca_z = self.get_ca_intertial_z(l, w, h)

        ca = {"x": ca_x, "y": ca_y, "z": ca_z}

        return ca
