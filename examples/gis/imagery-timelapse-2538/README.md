# Historical imagery timelapse example

The JSON and YAML manifests describe the same fictitious address. The example
uses illustrative coordinates in UTM zone 15N. The two batch status files show
the output format with sample paths. They do not certify imagery availability
for the sample point.

## Pipeline modules

| Example script in `scripts/` | Generalized module in `digitalmodel` |
|---|---|
| `prepare_aoi.py` | `digitalmodel.gis.imagery.aoi` |
| `probe_imagery_access.py` | `digitalmodel.gis.imagery.stac_client` |
| `render_naip_preview_artifacts.py` | `digitalmodel.gis.imagery.renderer` |
| (hard-coded `addresses.json`/`addresses.yaml`) | `digitalmodel.gis.imagery.manifest.ImageryManifest` |
| — | CLI: `imagery-timelapse` (`digitalmodel.gis.imagery.cli`) |

## Running the example

Copy a manifest to a working directory and run these commands there. Cache,
log and output paths resolve relative to the manifest. The probe and render
stages use external imagery services.

```bash
# from a digitalmodel environment (extras: pip install 'digitalmodel[gis-imagery]' for Earth Engine)
imagery-timelapse run --manifest addresses.yaml
# or stage by stage:
imagery-timelapse prepare-aoi --manifest addresses.yaml
imagery-timelapse probe       --manifest addresses.yaml
imagery-timelapse render      --manifest addresses.yaml
```
