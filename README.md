<div align="center">
  <img src="https://github.com/jollygoodjacob/ShinyFPZ/blob/main/www/ShinyFPZ_hex_horizontal.png" width="30%" alt="Space GIF">
</div>

[![Open Source Love
svg1](https://badges.frapsoft.com/os/v1/open-source.svg?v=103)](https://github.com/ellerbrock/open-source-badges/)
[![made-with-R](https://img.shields.io/badge/Made%20with-R-ffd040.svg)](https://www.r-project.org/)
[![License:
MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://mit-license.org/)
[![GitHub
release](https://img.shields.io/github/v/release/jollygoodjacob/ShinyFPZ)](https://github.com/jollygoodjacob/ShinyFPZ/releases)
[![Maintenance](https://img.shields.io/badge/Maintained%3F-yes-green.svg)](https://GitHub.com/jollygoodjacob/ShinyFPZ/graphs/commit-activity)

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
-   Classify segments with Ward hierarchical clustering on Gower distance
-   Choose the number of FPZs from a silhouette curve or by cutting the tree
-   Name and recolour FPZs; names carry through to every plot and export
-   See what defines each FPZ (profile heatmap, geology mix, distributions)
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
    twice. Segments can be left out by any text field, for example NHD
    `fcode_desc = Artificial Path` for lake and reservoir flowlines.
3.  **Classification.** Click *Run classification*. Then set the number
    of FPZs (click a point on the silhouette curve) or cut the tree at a
    chosen height. If you change variables afterwards, the app tells you
    the results are out of date.
4.  **Explore.** Each tab fits the browser window without scrolling
    (designed for 1280 x 600 and larger); the button at the bottom right
    of a card opens it full screen. The map, biplot and FPZ key are on the *Overview* tab;
    the *FPZ profiles* tab shows what distinguishes each FPZ; the
    *Diagnostics* tab has the dendrogram, per-segment silhouette widths
    and data checks.
5.  **Export.** *Download all results* gives a zip with:
    -   `FPZ_network.gpkg` and a zipped shapefile with `FPZ`, `FPZ_name`,
        `FPZ_color` and `sil_width` added to every segment
    -   `FPZ_segments.csv`, `FPZ_summary.csv` (with variable medians) and
        `FPZ_profiles_zscores.csv`
    -   `FPZ_figures.pdf` and PNGs of every figure
    -   `run_settings.json` with the variables, method, k, FPZ names,
        colours and package versions

------------------------------------------------------------------------

## Methods

-   **Distance.** Gower's coefficient (`cluster::daisy`) combines numeric
    and categorical variables and rescales each numeric variable by its
    range, so no separate scaling is applied.
-   **Clustering.** Ward's method (`ward.D2`), using `fastcluster` when
    installed.
-   **Choosing k.** The mean silhouette width is shown for each k in the
    chosen range. A strong categorical variable such as geology can
    dominate the first split, so the highest silhouette is often at k = 2;
    look for an elbow or plateau as well.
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
segments and stops at 30,000.

------------------------------------------------------------------------

## Input data

| Variable | Description                    |
|----------|--------------------------------|
| ELE      | Elevation                      |
| PRE      | Precipitation                  |
| GEO      | Geology class                  |
| VW       | Valley width                   |
| VBW      | Valley bottom width             |
| RAT      | Valley width ratio (VW / VBW)  |
| LVS, RVS | Left and right valley slope    |
| MVS      | Mean valley slope (LVS, RVS)   |
| DVS      | Down valley slope              |
| SIN      | Channel sinuosity              |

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
R/cluster.R      Gower distance, Ward clustering, silhouettes
R/ordination.R   FAMD / PCA for the biplot
R/profiles.R     FPZ profiles and longitudinal profiles
R/plots.R        figures
R/export.R       downloads
R/ui.R           layout
R/theme.R        colours and themes
www/             logo, stylesheet and layout script
example_data/    Russian River example
```
