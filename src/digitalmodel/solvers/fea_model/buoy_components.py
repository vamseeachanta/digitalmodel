from digitalmodel.common.validate import finite_values, non_negative, positive


class Buoy:
    def __init__(self, cfg):
        self.cfg = cfg

    def get_orcaflex_properties(self):
        buoy = {}

        general = self.get_general()
        buoy.update(general)

        inertia = self.get_inertia()
        buoy.update(inertia)

        stacked_cylinder_data = self.get_stacked_cylinder()

        buoy.update(stacked_cylinder_data)

        GlobalAppliedLoads = [
            {"Origin": [0, 0, 0]},
            {"Force": [0, 0, 0]},
            {"Moment": [0, 0, 0]},
        ]
        buoy.update({"GlobalAppliedLoads": GlobalAppliedLoads})

        LocalAppliedLoads = [
            {"Origin": [0, 0, 0]},
            {"Force": [0, 0, 0]},
            {"Moment": [0, 0, 0]},
        ]
        buoy.update({"LocalAppliedLoads": LocalAppliedLoads})

        contact = {"SeabedFrictionCoefficient": 0, "TotalContactArea": "~"}
        buoy.update(contact)

        drawing = self.get_drawing()
        buoy.update(drawing)

        shaded_drawing = {"ShadedDrawingCullingMode": "Anticlockwise"}
        buoy.update(shaded_drawing)

        return buoy

    def get_general(self):
        general = {
            "Name": "SALM",
            "BuoyType": "Spar Buoy",
            "Connection": "Free",
            "DegreesOfFreedomInStatics": "All",
            "DampingRelativeTo": "Earth",
            "DisturbanceVessel": "(none)",
            "WaveCalculationMethod": "Specified by Environment",
            "InitialPosition": [0, 0, 0.7],
            "InitialAttitude": [0, 0, 0],
        }

        update_cfg = self.cfg.copy()
        calculate_function_prefix = "get_general_"
        property_group = general
        self.update_property_group(
            calculate_function_prefix, property_group, update_cfg
        )

        return general

    def get_inertia(self):
        inertia = {
            "Mass": 284,
            "MomentsOfInertia": [3346.5, 3346.5, 5112],
            "CentreOfMass": [0, 0, -1.68],
        }

        update_cfg = self.cfg.copy()
        calculate_function_prefix = "get_inertia_"
        property_group = inertia
        self.update_property_group(
            calculate_function_prefix, property_group, update_cfg
        )

        return inertia

    def get_stacked_cylinder(self):
        stacked_cylinder = {
            "StackBaseCentre": [0, 0, -14.115],
            "BulkModulus": "Infinity",
            "MunkMomentCoefficient": 0,
            "NormalDragAreaCalculatedFromGeometry": "Yes",
            "StackedBuoyAddedMassAndDampingMethod": "Values for each cylinder",
            "Cylinders": "None",
        }

        update_cfg = self.cfg["StackedBuoy"].copy()
        calculate_function_prefix = "get_StackedBuoy_"
        property_group = stacked_cylinder
        self.update_property_group(
            calculate_function_prefix, property_group, update_cfg
        )

        cylinder_data = []
        for cylinder_cfg in update_cfg["Cylinders"]:
            cylinder_data.append(self.get_cylinder(cylinder_cfg))
        stacked_cylinder.update({"Cylinders": cylinder_data})

        return stacked_cylinder

    def get_cylinder(self, cylinder_cfg):
        cylinder = {
            "CylinderOuterDiameter": 4.6,
            "CylinderInnerDiameter": 0,
            "CylinderLength": 16.5,
            "CylinderAxialDragArea": 0,
            "DragForceCoefficient": [1.14, 0.85],
            "DragAreaMoment": [15, 0],
            "DragMomentCoefficient": [0.7, 0],
            "CylinderSlamForceDataEntry": 0,
            "CylinderSlamForceDataExit": 0,
            "AddedMassForceCoefficient": [1.06, 0.9],
            "InertiaForceCoefficient": ["~", "~"],
            "AddedMomentOfInertia": [220.8091774, 0],
            "UnitDampingForce": [160, 0],
            "UnitDampingMoment": [2500, 0],
        }

        # Domain: CylinderOuterDiameter finite real > 0 (m) and
        # MarineGrowthThickness finite real >= 0 (m, default 0). Booleans,
        # NaN, None, text, time and complex values are refused.
        cylinder_cfg = cylinder_cfg.copy()
        MarineGrowthThickness = non_negative(
            "MarineGrowthThickness", cylinder_cfg.get("MarineGrowthThickness", 0))
        # Full precision: these values feed the solver input.
        cylinder_cfg["CylinderOuterDiameter"] = positive(
            "CylinderOuterDiameter", cylinder_cfg["CylinderOuterDiameter"]
        ) + 2 * MarineGrowthThickness
        update_cfg = cylinder_cfg
        calculate_function_prefix = "get_cylinder_"
        property_group = cylinder
        self.update_property_group(
            calculate_function_prefix, property_group, update_cfg
        )

        return cylinder

    def get_cylinder_DragAreaMoment(self, cfg):
        # Domain: length and diameter finite real > 0 (m); result in m^5.
        l = positive("CylinderLength", cfg["CylinderLength"])
        b = positive("CylinderOuterDiameter", cfg["CylinderOuterDiameter"])
        # Normal drag moment integrates b * |z|^3 over the cylinder.
        # Unrounded: a 0.4 m by 0.3 m cylinder gives 1.0125e-4 m^5.
        Ixx = b * l**4 / 32
        Iyy = 0.0  # Assume symmetric
        return [Ixx, Iyy]

    def get_inertia_MomentsOfInertia(self, cfg):
        """Uniform solid cylinders, axes parallel to z, about the stack centroid."""
        # Domain: at least one cylinder; Mass (t), CylinderMassDiameter and
        # CylinderLength (m) finite real > 0; CentreOfMass three finite reals
        # (m). Booleans, NaN, None, text, masked, time and complex are refused.
        cylinders = []
        for c in cfg["StackedBuoy"]["Cylinders"]:
            centre_of_mass = finite_values("CentreOfMass", c["CentreOfMass"])
            if centre_of_mass.shape != (3,):
                raise ValueError("CentreOfMass must hold three coordinates")
            cylinders.append((
                positive("Mass", c["Mass"]),
                positive("CylinderMassDiameter", c["CylinderMassDiameter"]) / 2,
                positive("CylinderLength", c["CylinderLength"]),
                centre_of_mass,
            ))
        if not cylinders:
            raise ValueError("StackedBuoy needs at least one cylinder")
        total = sum(m for m, _, _, _ in cylinders)
        centre = sum(m * p for m, _, _, p in cylinders) / total
        ix = iy = iz = 0.0
        for m, r, length, point in cylinders:
            x, y, z = point - centre
            transverse = m * (3 * r**2 + length**2) / 12
            ix += transverse + m * (y**2 + z**2)
            iy += transverse + m * (x**2 + z**2)
            iz += m * (r**2 / 2 + x**2 + y**2)
        # Unrounded: a 0.02 t, 0.4 m by 0.3 m cylinder gives
        # [0.00035, 0.00035, 0.0004] t.m^2, which 3-decimal rounding zeroed.
        return [float(value) for value in (ix, iy, iz)]

    def get_inertia_Mass(self, cfg):
        Mass = [
            cylinder_item["Mass"] for cylinder_item in cfg["StackedBuoy"]["Cylinders"]
        ]
        return sum(Mass).__round__(3)

    def get_inertia_CentreOfMass(self, cfg):
        import numpy as np

        Mass = [
            cylinder_item["Mass"] for cylinder_item in cfg["StackedBuoy"]["Cylinders"]
        ]
        CentreOfMass = [
            cylinder_item["CentreOfMass"]
            for cylinder_item in cfg["StackedBuoy"]["Cylinders"]
        ]

        if len(CentreOfMass) > 1:
            CentreOfMassEquivalent_Array = [
                ([centreOfMass_item * mass for centreOfMass_item in centreOfMass])
                for mass, centreOfMass in zip(Mass, CentreOfMass)
            ]
            CentreOfMassEquivalent = CentreOfMassEquivalent_Array[0]
            for item in range(1, len(CentreOfMassEquivalent_Array)):
                CentreOfMassEquivalent = np.add(
                    CentreOfMassEquivalent, CentreOfMassEquivalent_Array[item]
                )
            CentreOfMassEquivalent = [
                item / sum(Mass) for item in CentreOfMassEquivalent
            ]
        else:
            CentreOfMassEquivalent = CentreOfMass[0]

        CentreOfMassEquivalent = [
            float(item).__round__(3) for item in CentreOfMassEquivalent
        ]
        return CentreOfMassEquivalent

    def get_drawing(self):
        drawing = {"Pen": [1, "Solid", "$FF80C0"]}

        update_cfg = self.cfg.copy()
        calculate_function_prefix = "get_drawing_"
        property_group = drawing
        self.update_property_group(
            calculate_function_prefix, property_group, update_cfg
        )

        return drawing

    def update_property_group(self, calculate_function_prefix, property_group, cfg):
        for key_item in property_group.keys():
            if key_item in cfg and cfg[key_item] is not None:
                if cfg[key_item] != "Calculated":
                    property_group[key_item] = cfg[key_item]
                else:
                    calculate_function = getattr(
                        self, calculate_function_prefix + key_item
                    )
                    property_group[key_item] = calculate_function(cfg)
