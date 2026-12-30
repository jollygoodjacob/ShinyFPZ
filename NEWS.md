# ShinyFPZ 2.0.0

A full redesign of the app, matched to OpenRES 1.5.0.

## OpenRES 1.5.0

- `VFW` (valley floor width) is now `VBW` (valley bottom width) throughout.
  Older OpenRES files still load, and are renamed with a note.
- The optional channel belt variables `CBW`, `LCS`, `RCS` and `CBS` are
  recognised. `CBW` and `CBS` are selected by default when present.
- The Russian River example was regenerated with OpenRES 1.5.0.

## Choosing and checking FPZs

- Silhouette and dissimilarity-explained curves; click a point to set k.
- Stability check: how much the FPZs change in random 90% subsamples of the
  network, for each k and for each FPZ.
- Mean silhouette described as strong, reasonable, weak or no substantial
  clusters; segments closer to another FPZ are marked as borderline.
- ANOSIM R, and the variables that separate the FPZs most.
- Adjustable weight for geology. The default (1) is the standard coefficient.
- A note when a few extreme values leave a variable with little weight.

## Exploring and naming

- Linked map and biplot, FPZ profiles, distributions and longitudinal profiles.
- *Network structure* tab: length, patches and diversity of each FPZ, and which
  FPZs meet.
- FPZs can be named and coloured. Suggested names combine upland or lowland
  with valley form (floodplain, open valley or constrained).
- River ID and name fields are optional and chosen after upload.

## Method and export

- Distances use Gower's coefficient with geology as categories.
- Clustering is Ward's method (`ward.D2`, the default) or flexible UPGMA
  (beta = -0.1), the two linkages used in FPZ studies.
- One zip holds the classified network, tables, figures and a settings file
  that records how to reproduce the run.
- `tests/run_tests.R` checks the calculations.

Results can differ from version 1.0.0, so keep the version with your results.
