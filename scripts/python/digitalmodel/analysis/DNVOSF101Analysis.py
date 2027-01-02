'''
Author : Vamsee Achanta
Date: 2018-07-12
Objective: To define pipe attributes (data) for offshore structural analysis
'''

from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101.RigidPipe import (
    CONFIGURED_TEMPERATURE, DNVOSF101Pipe,
)


def main(fluid_temperature=CONFIGURED_TEMPERATURE):
    """Run installation checks at the configured or supplied finite temperature up to 200 °C."""
    pipe = DNVOSF101Pipe(42, 0.625)
    pipe.updateThicknessFabricationTolerance(0.1)
    pipe.updateCorrosionAllowance(0.2)
    pipe.updateErosionAllowance(0.0)
    pipe.updateOvality()

    pipe.temperatureDeratingValues(fluid_temperature)
    pipe.DNVThickness()
    thickness = pipe.thickness1["installation"]

    pipe.pressureContainment("installation", "high")
    print("Incident pressure burst margin is:", pipe.incidentPressureburstcheckMargin)
    print("Incident pressure burst Check Pass is:", pipe.incidentPressureburstCheckPass)
    print("Test pressure burst margin is:", pipe.testPressureburstCheckMargin)
    print("Test pressure burst Check Pass is:", pipe.testPressureburstCheckPass)

    pipe.collapse(thickness, "UOE")
    print("collapse pressure is:", pipe.collapsePressure)

    pipe.localBucklingUnderExternalPressure(thickness, "UOE")
    print("Local Buckling Under External Pressure margin is:", pipe.localBucklingExternalPressureCheckMargin)
    print("Local Buckling Under External Pressure Check Pass is:", pipe.localBucklingExternalPressureCheckPass)

    pipe.propagationBuckling(thickness, "UOE", "high", "ULS", "Cold")
    print("Propagation Buckling margin is:", pipe.propagationBucklingCheckMargin)
    print("Propagation Buckling Check Pass is:", pipe.propagationBucklingCheckPass)

    pipe.localBucklingCombinedLoadingLoadControlled(
        thickness, "UOE", "installation", "high", "ULS", "Cold", "Other"
    )
    print(
        "Local Buckling due to Combined Loading Load Controlled margin is:",
        pipe.localBucklingCombinedLoadingLoadControlledCheckMargin,
    )
    print(
        "Local Buckling due to Combined Loading Load Controlled Check Pass is:",
        pipe.localBucklingCombinedLoadingLoadControlledCheckPass,
    )

    pipe.localBucklingCombinedLoadingDisplacementControlled(
        thickness, "UOE", "installation", "high", "ULS", "Cold", "Other"
    )
    print(
        "Local Buckling due to Combined Loading Displacement controlled margin is:",
        pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin,
    )
    print(
        "Local Buckling due to Combined Loading Displacement controlled Check Pass is:",
        pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass,
    )
    return pipe


if __name__ == "__main__":
    main()
