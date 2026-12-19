# Two pontoons joined by a hinge

Two rigid pontoons joined by one double-sided constraint with a 6x6 stiffness matrix. Use it as the pattern for hinged barges, side-by-side vessels, sea fastening loads and floating solar. It needs OrcaFlex 11.6 or later.

`spec.yml` holds the input and the hand checks. A test generates the model, runs both YAML validators and checks that the hinge frames meet and the pontoons float at the stated draught.

## Why a matrix and not fixed directions

Two floating bodies have six free directions each. Fixing five directions between them over-determines the system. With a matrix, every direction stays free and the "fixed" ones are just stiff. The connection load is then the joint's own spring load, so it has a clear meaning.

## Licensed checks to run

No licensed run has been made. In a desktop session:

1. Load the model in 11.6 or 12.0 and confirm that it opens without errors.
2. Solve statics with the Jacobian perturbation factor at zero, as generated. It should converge with both decks level at about 1.07 m above the water.
3. Halve and double `stiffness_matrix`. The connection loads should barely change.
4. Repeat step 2 with five directions fixed and no matrix, to compare convergence.
