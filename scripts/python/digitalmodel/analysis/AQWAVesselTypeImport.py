import argparse
from pathlib import Path
import OrcFxAPI

parser = argparse.ArgumentParser()
parser.add_argument("filePath", help="AQWA results file to import.")
args = parser.parse_args()

importFilePath = args.filePath
importFileType = OrcFxAPI.iftAQWA
model = OrcFxAPI.Model(threadCount=1)
vt = model.CreateObject(OrcFxAPI.otVesselType)
bodyMaps = (OrcFxAPI.VesselTypeDataDiffractionImportBodyMap(vt.Name, "Draught1"),)
multibodyGroupName = ""
requestedData = (
    OrcFxAPI.vdtStructure,
    OrcFxAPI.vdtLoadRAOs,
    OrcFxAPI.vdtStiffnessAddedMassDamping,
    # OrcFxAPI.vdtOtherDamping,
    OrcFxAPI.vdtDisplacementRAOs,
    # OrcFxAPI.vdtSymmetry,
    # OrcFxAPI.vdtDrawing
)
calculationMethods = ("lmHaskind",)

success, messages = model.ImportVesselTypeData(
    importFilePath,
    importFileType,
    bodyMaps,
    calculationMethods,
    vt.Name,
    multibodyGroupName,
    requestedData,
    clearExistingData=True,
)

print(messages)

if success:
    # Suffix-aware (#2315): a ".LIS" input used to be overwritten in place.
    outputFilePath = Path(args.filePath).with_suffix(".dat")
    if outputFilePath.resolve() == Path(args.filePath).resolve():
        raise SystemExit(f"output would overwrite the input: {args.filePath}")
    model.SaveData(str(outputFilePath))
