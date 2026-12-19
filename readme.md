
### Scripts and workflow

This repository contains all scripts needed to generate all visualisations and analyses in the manuscript.

-   `analysis.Rmd` generates all main/supplemental figures, tables, and analyses in the manuscript.

-   `scripts/utils/` contains scripts for loading the data and generating consistent aesthetics for visualisation.

    -   `load.R` loads libraries and reads in and prepares data for analysis/visualisation.

    -   `viz.R` contains functions to generate the figures.

-   `scripts/wrangle/` contains scripts that prepare the data for visualisation.

    -   `dev.R` and `repro.R` contains functions to summarise the development and reproduction data, respectively.

    -   `summary.R` contains more general summary functions.

### Software versions

R version 4.2.2

Packages:

-   here_1.0.1 (for file navigation)

-   lme4_1.1-31

-   lmerTest_3.1-3

-   patchwork_1.3.2

-   tidyverse_1.3.2
