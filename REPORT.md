# AQWA input blocks and reference tables (#4674)

The generic 80 m by 20 m barge regression compares Decks 3–5 and six Deck 10 coefficient blocks character for character using the formulas from an independent in-house calculation. It includes the empty fields on early termination cards, four significant digits, both end headings and the final newline. No solver run is required.

```python
from digitalmodel.hydrodynamics.diffraction.aqwa_deck_basis import AqwaBasis
from digitalmodel.hydrodynamics.diffraction.aqwa_deck_writer import (
    write_decks_3_4_5, write_ocimf_blocks,
)

mass = 80 * 20 * 5 * 1025
basis = AqwaBasis(
    mass=mass, cog_node=91001,
    inertia=(mass * 7**2, 0, 0, mass * 20**2, 0, mass * 21**2),
    water_depth=40, water_density=1025, gravity=9.8065,
)
decks = write_decks_3_4_5(basis)
drag = write_ocimf_blocks(basis, length_m=80, beam_m=20, depth_m=8, draft_m=5)
```

Use a single principal-axis mass in SI units. Insert `drag` inside Deck 10 after the matching direction records. Direction identifiers start at 1 in the order of `basis.headings_deg`, which defaults here to −180° through 180° at 15° intervals. Positive angles rotate anticlockwise from stern-to-bow flow. Each force or moment coefficient already includes half the fluid density and its reference area or volume. AQWA applies the speed squared.

## Data and assumptions

The [packaged CSVs](src/digitalmodel/data/marine_engineering/aqwa) have a [source index](src/digitalmodel/data/marine_engineering/aqwa/sources.csv). These are screening estimates. Use certified values for equipment selection.

- `meg_current` and `meg_wind` preserve the raw [MEG3/MEG4 explorer](docs/domains/charts/phase2/ocimf/ocimf_coefficient_explorer.html) digitizations for tanker current and gas carrier wind. Figure, variant, depth ratio and heading identify a curve point. A12 includes envelope statistics. The [MEG4 method](https://www.ocimf.org/publications/books/mooring-equipment-guidelines-meg4) is in Appendix A.
- `tanker_wind` consolidates seven [archived wind traces](docs/domains/aqwa/scripts/scripts/OCIMF%20Raw) without clipping digitization noise. Their edition and the cylindrical bow loading state are unconfirmed.
- `ocimf_aqwa` contains the dimensionless generator estimates associated with OCIMF (1994), *Prediction of Wind and Current Loads on VLCCs*, §§A3 and B3. The writer uses these signed curves for repeatability. The suffix is the water-depth/draft band. The lowest band extends to smaller ratios. Heading interpolation is linear. The assumed deckhouse covers 20% of length and 80% of beam, with height equal to 80% of moulded depth. The barge demonstrates the formatting and arithmetic only.
- For rope, wire and chain, equivalent area is linear mass divided by density. Axial stiffness is that area times the effective modulus. Moduli are estimates, including the lower constituent modulus for blends. Steel density is 7,800 kg/m³. Chain mass follows [Orcina's chain model](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Chain%2CMechanicalproperties.htm). The wire modulus estimate uses Certex extension data. FC and IWRC denote fibre and independent wire rope cores.
- Anchor factors multiply anchor weight and refer to the [Vryhof 2010 comparison](https://upload.plaisance-pratique.com/IMG/pdf/Vryhofanchor_manual.pdf#page=14) at 10 tonnes. Soil and installation conditions affect actual capacity.

## Remaining verification

The available MEG digitizations combine editions. Separate edition-specific curves require independently identified sources. The generator estimates retain three asymmetric surge pairs at depth ratios 1.5, 3 and 4.4. Check these against primary curves before engineering use.

Eight line records carry `review` because strength or linear mass reverses the local size trend. Check those entries and the historical product ratings against dated manufacturer data before promoting any of these estimates into the validated component catalog.
