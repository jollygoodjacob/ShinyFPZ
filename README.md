<div align="center">
  <img src="https://github.com/jollygoodjacob/ShinyFPZ/blob/main/www/ShinyFPZ_hex_horizontal.png" width="30%" alt="ShinyFPZ logo">
</div>

[![Open Source Love
svg1](https://badges.frapsoft.com/os/v1/open-source.svg?v=103)](https://github.com/ellerbrock/open-source-badges/)
[![made-with-R](https://img.shields.io/badge/Made%20with-R-ffd040.svg)](https://www.r-project.org/)
[![License:
MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://mit-license.org/)
[![GitHub
release](https://img.shields.io/github/v/release/jollygoodjacob/ShinyFPZ)](https://github.com/jollygoodjacob/ShinyFPZ/releases)
[![Maintenance](https://img.shields.io/badge/Maintained%3F-yes-green.svg)](https://GitHub.com/jollygoodjacob/ShinyFPZ/graphs/commit-activity)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.19241969.svg)](https://doi.org/10.5281/zenodo.19241969) 

**ShinyFPZ** is an interactive R Shiny application for classifying river
networks into Functional Process Zones (FPZs) using the hydrogeomorphic
variables produced by the [OpenRES QGIS
plugin](https://github.com/jollygoodjacob/OpenRES).

------------------------------------------------------------------------

## Overview

Functional Process Zones are hydrogeomorphic patches of a river network
defined by variables such as elevation, valley width, valley slope,
sinuosity and geology. ShinyFPZ lets you:

-   Load an OpenRES output (zipped shapefile, GeoPackage or GeoJSON), or try
    the bundled Russian River example
-   Choose the variables to classify on, with geology treated as categories
-   Classify segments by hierarchical clustering on Gower distance, with
    Ward's method or flexible UPGMA
-   Choose the number of FPZs from silhouette, dissimilarity-explained and
    stability curves, or by cutting the tree
-   Name and recolour FPZs; names carry through to every plot and export
-   See what defines each FPZ (profile heatmap, geology mix, distributions)
-   Measure how FPZs are arranged: length, patches, diversity, and which FPZs
    meet
-   Follow the FPZ sequence down a named river (longitudinal profile)
-   Explore results on an interactive map linked to the biplot
-   Export everything in one zip, including the settings needed to reproduce
    the run

------------------------------------------------------------------------

## Installation

ShinyFPZ needs R 4.1 or later and bslib 0.6 or later. Install the required packages once:

``` r
install.packages(c(
  "shiny", "bslib", "sf", "cluster", "fastcluster", "FactoMineR",
  "ggplot2", "ggrepel", "leaflet", "DT", "colourpicker", "zip", "jsonlite"
))
```

`fastcluster` is optional but makes clustering much faster on large
networks.

Download or clone the repository:

```         
git clone https://github.com/jollygoodjacob/ShinyFPZ.git
```

Run the app by pointing `runApp()` at the folder:

``` r
shiny::runApp("path/to/ShinyFPZ")
```

------------------------------------------------------------------------

## Workflow

1.  **Data.** Upload an OpenRES output, or click *Load example data*. The
    app reports anything it fixes or leaves out: features with no
    geometry, missing values, and geology labels shortened by the
    shapefile format (for example `Non-Alluvi`). Optionally, choose
    which fields hold a river ID and a river name (see *Stream network
    fields* below).
2.  **Variables.** OpenRES variables are selected by default. MVS is the
    mean of LVS and RVS, so it is left out to avoid counting valley slope
    twice. The optional channel belt variables CBW and CBS are used when
    present. The weight of geology can be lowered from 1 (the standard
    coefficient). Segments can be left out by any text field, for example NHD
    `fcode_desc = Artificial Path` for lake and reservoir flowlines.
3.  **Classification.** Keep Ward or choose flexible UPGMA, then click *Run classification*. Then set the number
    of FPZs (click a point on a curve under *How many FPZs?* or *Stability*)
    or cut the tree at a chosen height. If you change variables afterwards, the app tells you
    the results are out of date.
4.  **Explore.** Each tab fits the browser window without scrolling
    (designed for 1280 x 600 and larger); the button at the bottom right
    of a card opens it full screen. The map, biplot and FPZ key are on the *Overview* tab;
    the *FPZ profiles* tab shows what distinguishes each FPZ; the *Network
    structure* tab shows lengths, patches and neighbours; the *Diagnostics*
    tab has the dendrogram, per-segment silhouette widths
    and data checks.
5.  **Export.** *Download all results* gives a zip with:
    -   `FPZ_network.gpkg` and a zipped shapefile with `FPZ`, `FPZ_name`,
        `FPZ_color` and `sil_width` added to every segment
    -   `FPZ_segments.csv`, `FPZ_summary.csv` (with variable medians) and
        `FPZ_profiles_zscores.csv`
    -   `FPZ_network_structure.csv` (length, patches, diversity) and
        `FPZ_variable_separation.csv`
    -   `FPZ_figures.pdf` and PNGs of every figure
    -   `run_settings.json` with the variables, method, k, FPZ names,
        colours and package versions

------------------------------------------------------------------------

## Methods

-   **Distance.** Gower's coefficient (`cluster::daisy`) combines numeric
    and categorical variables and rescales each numeric variable by its
    range, so no separate scaling is applied.
-   **Clustering.** Two linkage methods, both used in published FPZ studies:
    -   *Ward* (default): `ward.D2`, using `fastcluster` when installed
        ([Maasri et al. 2021](https://doi.org/10.1002/ece3.7505);
        [Shields et al. 2021](https://doi.org/10.1002/ece3.8300)).
    -   *Flexible UPGMA*
        ([Belbin et al. 1992](https://doi.org/10.1207/s15327906mbr2703_6)),
        as in [Thoms et al. 2018](https://doi.org/10.1111/1752-1688.12649) and
        [Scown & Thoms 2023](https://doi.org/10.1007/s10980-023-01626-w), run
        here with beta = -0.1 (a small negative value, as Belbin et al.
        recommend). It gives the same tree as
        `cluster::agnes(method = "gaverage", par.method = -0.1)` but runs much
        faster on large networks. Available up to 10,000 segments, where
        it needs about 3.5 GB of memory.

    Ward tends to give FPZs of similar size. Flexible UPGMA can give one large
    FPZ and several small, distinct ones, so check the segment counts in the
    FPZ key as well as the *Stability* tab.
-   **Choosing k.** The mean silhouette width is shown for each k in the
    chosen range. A strong categorical variable such as geology can
    dominate the first split, so the highest silhouette is often at k = 2;
    look for an elbow or plateau as well.
-   **Reading the silhouette.** ShinyFPZ describes the mean as strong (above
    0.5), reasonable (above 0.25), weak (above 0.1) or no substantial
    clusters (0.1 or below). These limits are the app's own and are lower than
    the general rule of thumb of Kaufman & Rousseeuw (1990), which uses 0.70,
    0.50 and 0.25, so give the value as well as the word when you report it.
    Segments with a silhouette below 0 are *borderline*: on average they are
    closer to another FPZ than to their own.
-   **Dissimilarity explained.** The share of the total squared Gower
    distance that lies between FPZs (R² in PERMANOVA). FPZ studies commonly
    take the smallest number of groups after which such a curve flattens
    ([Thoms et al. 2018](https://doi.org/10.1111/1752-1688.12649);
    [Scown & Thoms 2023](https://doi.org/10.1007/s10980-023-01626-w)).
-   **Stability.** The whole classification is repeated on 30 random 90%
    subsamples. The curve shows the median adjusted Rand index with the full
    classification for each k; the bars show how well each FPZ is recovered
    (mean Jaccard similarity,
    [Hennig 2007](https://doi.org/10.1016/j.csda.2006.11.025)). As a rule of
    thumb, above 0.75 is stable and below 0.6 should not be relied on.
    Available up to 5,000 segments.
-   **ANOSIM R.** Reported without a p-value, because the FPZs were made from
    the same distances and any test would look significant. Networks above
    2,000 segments use an even sample of the dendrogram.
-   **What separates the FPZs.** The mean Gower difference of each variable
    between and within FPZs, a SIMPER-style split of the dissimilarity.
-   **Patches.** A patch is a set of touching segments of the same FPZ.
    Diversity is Shannon's H' and evenness is H' / ln(n), over patch lengths
    within each FPZ and over FPZ lengths for the network.
-   **Suggested names.** *Upland* or *Lowland* (median elevation of the FPZ
    against the network median), then valley form from the median ratio of
    valley width to valley bottom width (RAT = VW / VBW): *floodplain* (up to
    4.1), *open valley* (up to 6.6) or *constrained*. FPZs that still share a
    name are told apart by valley width if constrained, otherwise by valley
    bottom width. The terms follow
    [Thoms et al. 2018](https://doi.org/10.1111/1752-1688.12649). The cuts lie
    midway between the ratios of the named FPZs of the Kanawha River in
    [Collins et al. 2018](https://doi.org/10.1002/ecs2.2481). That is one
    basin, so check the names against the FPZ profiles and edit them. Only
    variables used in the classification are considered.
-   **Numbering.** FPZs are numbered from the highest to the lowest median
    elevation (ELE), so FPZ 1 sits highest in the network.
-   **Biplot.** Factor Analysis of Mixed Data (FAMD) when a categorical
    variable is used, otherwise PCA. Geology classes are shown as points.
-   **Longitudinal profile.** *Downstream from a segment* follows the
    line geometry from any segment you click to where the network ends,
    joining the next line part-way along at confluences, so it needs no
    attributes. *Along a named river* chains the segments that share a
    river ID or name end to start.

The full distance matrix grows with the square of the number of segments
(about 1.6 GB of memory at 20,000 segments). The app warns above 10,000
segments and stops at 30,000 (10,000 for flexible UPGMA).

------------------------------------------------------------------------

## Input data

| Variable | Description                    |
|----------|--------------------------------|
| ELE      | Elevation                      |
| PRE      | Precipitation                  |
| GEO      | Geology class                  |
| VW       | Valley width                   |
| VBW      | Valley bottom width            |
| RAT      | Valley width ratio (VW / VBW)  |
| LVS, RVS | Left and right valley slope    |
| MVS      | Mean valley slope (LVS, RVS)   |
| DVS      | Down valley slope              |
| SIN      | Channel sinuosity              |
| CBW      | Channel belt width (optional)  |
| LCS, RCS | Left and right channel belt sinuosity (optional) |
| CBS      | Mean channel belt sinuosity (LCS, RCS; optional) |

OpenRES versions before 1.5.0 called valley bottom width `VFW`. Older files
still load: `VFW` is renamed to `VBW`, and *Data checks* says so.

Line segments and points are both supported. The only required fields
are the OpenRES variables; an ID such as `t_ID` is ignored for clustering.

### Stream network fields (optional)

OpenRES keeps whatever attributes the input stream network had, so field
names differ between networks (or are absent). After upload, step 1 lets
you choose:

| Field            | Used for                                   | Examples                         |
|------------------|--------------------------------------------|----------------------------------|
| River ID field   | Grouping segments into rivers for profiles | NHDPlus `GNIS_ID`, HydroRIVERS `MAIN_RIV` |
| River name field | Names in map popups and profile titles     | NHDPlus `GNIS_Name`              |

Common names are pre-selected when found, and either can be set to
*None*. Without them, everything works except profiles along named
rivers; the downstream trace needs only line geometry drawn in the
direction of flow (as in NHDPlus and HydroRIVERS).

The example dataset (`example_data/RR_FPZs_5km_v1.5.0.zip`) is the Russian
River network, California, at 5 km segment spacing (OpenRES v1.5.0).

------------------------------------------------------------------------

## Project structure

```         
app.R            app entry point (UI + server)
R/data.R         reading and checking OpenRES outputs
R/cluster.R      Gower distance, Ward and flexible UPGMA, silhouettes
R/validity.R     dissimilarity explained, ANOSIM, separation, stability
R/structure.R    patches, diversity, contacts, suggested names
R/ordination.R   FAMD / PCA for the biplot
R/profiles.R     FPZ profiles and longitudinal profiles
R/plots.R        figures
R/export.R       downloads
R/ui.R           layout
R/theme.R        colours and themes
www/             logo, stylesheet and layout script
example_data/    Russian River example
tests/           checks of the calculations
```

To check the calculations after changing the code, run this from the app
folder:

```
Rscript tests/run_tests.R
```

------------------------------------------------------------------------

## Citing ShinyFPZ

Use the *Cite this repository* button on GitHub (from `CITATION.cff`), and
cite [OpenRES](https://github.com/jollygoodjacob/OpenRES) for the variables.
