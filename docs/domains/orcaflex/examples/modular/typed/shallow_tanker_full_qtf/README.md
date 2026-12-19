# Moored tanker with full-QTF wave drift

A generic tanker on four chain legs in 25 m of water. It shows how to choose full QTFs, the cutoff period, the included effects and the dividing period in a typed spec. Read [the slow-drift method](../../../../slow-drift-method.md) for how to choose them.

**The drift QTFs are invented.** They show the table layout, not a ship. Replace them with results from a diffraction run before using the response.

## Licensed checks to run

No licensed run has been made. In a desktop session:

1. Load the model and confirm that it opens, and that the vessel type shows "full QTFs" with ten rows and a 20 s cutoff.
2. Replace the invented table with QTFs from a diffraction run of the generic tanker, and add the first-order load RAOs.
3. Run Newman's approximation and full QTFs on the same one-hour sea. Compare the surge offset, leg tensions and run time.
4. Run a surge decay. The hand estimate is 90 s; confirm that the dividing period stays well below it.
