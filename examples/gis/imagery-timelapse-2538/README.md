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

## Check that each frame contains the site

The renderer searches for NAIP (aerial survey) images that intersect the
neighbourhood box and keeps the first image of each year. An image can cross the
box and still miss the site, so a frame may show the wrong ground.

Before using a frame:

1. Compare the site longitude and latitude with the image's `bbox`. Reject the
   frame if the point is outside.
2. To search by point instead, send the STAC request with
   `"intersects": {"type": "Point", "coordinates": [lon, lat]}` in place of
   `bbox`.
3. Preview images are for neighbourhood scale. For single buildings use map
   tiles at about zoom level 18.

The code does not yet make this check: see `stac_naip_items` and
`choose_representative_by_year` in `digitalmodel.gis.imagery.renderer`.
