"""Builder for lumped 6D buoys on riser models (#3974).

Buoy-supported risers, hybrid riser towers and arch (lazy-S) configurations
hang riser lines from a subsurface buoy. The buoy is emitted as an OrcaFlex
``6DBuoys`` entry of type ``Lumped buoy``; data names follow the public
example "A02 Lazy S simple" (``includes/08_buoys.yml``). It is written after
the vessel (a buoy may be connected to it) and before the riser lines and
links that connect to the buoy.
"""

from typing import Any

from .base import BaseBuilder
from .registry import BuilderRegistry


@BuilderRegistry.register("06_riser_buoys.yml", order=43)
class RiserBuoysBuilder(BaseBuilder):
    """Builds the 6DBuoys section for riser models with typed buoys."""

    # Object sections emitted by build(); read by
    # writers.basefile.object_section_order() to derive a section
    # dependency order from this builder's registered order.
    _sections = (
        "6DBuoys",
    )

    def should_generate(self) -> bool:
        """Only generate for riser models that define buoys."""
        return self.spec.is_riser() and len(self.spec.riser.buoys) > 0

    def build(self) -> dict[str, Any]:
        buoys = [self._build_buoy(buoy) for buoy in self.spec.riser.buoys]
        names = [buoy.name for buoy in self.spec.riser.buoys]
        self._register_entity("buoy_names_6d", names)
        return {"6DBuoys": buoys}

    @staticmethod
    def _build_buoy(buoy) -> dict[str, Any]:
        """One lumped buoy; optional moment, damping, slam and seabed data only when given.

        The optional ``DampingRelativeTo`` is written after ``Connection``. A
        ``None`` component of ``HydrodynamicMass`` or
        ``FluidAccelerationForceCoefficient``, and a ``"~"`` contact area, are
        written as ``~``, the OrcaFlex default value.

        Keys follow the native lumped-buoy order (A02 ``08_buoys.yml``).
        """
        optional = {
            "DampingRelativeTo": buoy.damping_relative_to,
            "UnitDampingForce": buoy.unit_damping_force,
            "UnitDampingMoment": buoy.unit_damping_moment,
            "DragAreaMoment": buoy.drag_area_moment,
            "DragMomentCoefficient": buoy.drag_moment_coefficient,
            "HydrodynamicInertia": buoy.hydrodynamic_inertia,
            "AddedInertiaCoefficient": buoy.added_inertia_coefficient,
            "LumpedBuoySlamArea": buoy.slam_area,
            "LumpedBuoySlamForceDataEntry": buoy.slam_force_data_entry,
            "LumpedBuoySlamForceDataExit": buoy.slam_force_data_exit,
            "SeabedFrictionCoefficient": buoy.seabed_friction_coefficient,
            "HydrodynamicMass": buoy.hydrodynamic_mass,
            "FluidAccelerationForceCoefficient": buoy.fluid_acceleration_force_coefficient,
            "TotalContactArea": buoy.total_contact_area,
            "GlobalAppliedLoads": _loads(buoy.global_applied_loads),
            "LocalAppliedLoads": _loads(buoy.local_applied_loads),
        }
        row = {
            "Name": buoy.name,
            "BuoyType": "Lumped buoy",
            "Connection": buoy.connection,
            "DampingRelativeTo": None,
            "InitialPosition": list(buoy.position),
            "InitialAttitude": list(buoy.attitude),
            "Mass": buoy.mass,
            "MomentsOfInertia": list(buoy.moments_of_inertia),
            "CentreOfMass": list(buoy.centre_of_mass),
            "Volume": buoy.volume,
            "Height": buoy.height,
            "CentreOfVolume": list(buoy.centre_of_volume),
            "UnitDampingForce": None,
            "UnitDampingMoment": None,
            "DragArea": list(buoy.drag_area),
            "DragAreaMoment": None,
            "DragForceCoefficient": list(buoy.drag_coefficient),
            "DragMomentCoefficient": None,
            "HydrodynamicMass": None,
            "HydrodynamicInertia": None,
            "AddedMassCoefficient": list(buoy.added_mass_coefficient),
            "AddedInertiaCoefficient": None,
            "FluidAccelerationForceCoefficient": None,
            "LumpedBuoySlamArea": None,
            "LumpedBuoySlamForceDataEntry": None,
            "LumpedBuoySlamForceDataExit": None,
            "GlobalAppliedLoads": None,
            "LocalAppliedLoads": None,
            "SeabedFrictionCoefficient": None,
            "TotalContactArea": None,
        }
        for key, value in optional.items():
            if value is None:
                del row[key]
            elif value == "~":
                row[key] = None  # serialised as ~, the OrcaFlex default value
            else:
                row[key] = list(value) if isinstance(value, list) else value
        return row


def _loads(loads) -> list[dict[str, list[float]]] | None:
    """Applied-load rows in the native ``{Origin, Force, Moment}`` form."""
    if loads is None:
        return None
    return [{"Origin": list(load.origin), "Force": list(load.force),
             "Moment": list(load.moment)} for load in loads]
