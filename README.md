[![DOI](https://img.shields.io/badge/DOI-10.1073%2Fpnas.2010588118-lightgrey.svg?style=for-the-badge)][doi]

[doi]: https://doi.org/10.1073/pnas.2010588118

# Zarulli, Kashnitsky & Vaupel (2021), "Death rates at specific life stages mold the sex gap in life expectancy"

![](/out/main-one.png)

This repository contains the replication materials for the PNAS article [_Death rates at specific life stages mold the sex gap in life expectancy_](https://doi.org/10.1073/pnas.2010588118).

The study examines how mortality at different ages has contributed to the female–male gap in life expectancy at birth across countries and over time. It uses the Human Mortality Database to quantify absolute and relative age-specific contributions and compares historical patterns across populations.

![](/out/main-two.png)

***

## Key questions

- How have infant, child, adult, and older-age mortality shaped the sex gap in life expectancy?
- How have the sources of the sex gap changed across periods and countries?
- Are the historical patterns consistent across populations, or are they country-specific?

## Method

The analysis constructs sex-specific life tables from Human Mortality Database 1×1 data. Age-specific mortality differences are decomposed using a stepwise-replacement decomposition to estimate each age's contribution to:

- the sex gap in life expectancy at birth;
- changes in the sex gap over time; and
- differences between females and males in selected populations.

The scripts also produce sensitivity analyses and supplementary figures, including comparison of Germany with and without the 0.7 male-mortality plateau adjustment.

## Repository logic

The analysis is organized as a sequence of numbered R scripts:

```text
src/
  0-prepare-session.R        packages, global settings, fonts, and colors
  1-import-data.R            imports Human Mortality Database data
  2-own-functions.R          life-table, decomposition, and helper functions
  3-produce-de-lt.R          constructs life tables and adjusted German data
  4-append-de-lt.R           appends calculated quantities to life tables
  5-decomp.R                 decomposes the sex gap and its change over time
  6-prepare-colors.R         prepares palettes and plotting variables
  7-prepare-data-for-viz.R   prepares derived data for figures
  8-figures.R                generates main and appendix figures
```

Processed `.rda` datasets are stored in `dat/`, while generated publication figures are stored in `out/`.

## Replication
1. Clone or download this repository.
2. Open the repository as an R project.
3. Obtain a local copy of the Human Mortality Database.
4. Update the `hmdpath` directory in `src/1-import-data.R`.
5. Run the scripts in src/ sequentially from 0-prepare-session.R through 8-figures.R.
The scripts use `devtools::source_gist()` to load a local-path helper and require direct access to the HMD input directories. Some decomposition steps are computationally intensive and may take several minutes to complete.

## Outputs
The repository includes:

* Sex-specific and total life tables
* Absolute and relative age contributions to the sex-gap
* Lexis surfaces of age-specific contributions
* Cross-country comparisons
* Time-series decompositions
* Sensitivity analyses
* Main publication figures and appendix figures

See `out/` for the generated PNG figures, including `main-one.png`, `main-two.png`, and the appendix panels.

## Citation
```bibtex
@article{zarulli2021death,
  author  = {Zarulli, Virginia and Kashnitsky, Ilya and Vaupel, James W.},
  title   = {Death rates at specific life stages mold the sex gap in life expectancy},
  journal = {Proceedings of the National Academy of Sciences},
  year    = {2021},
  volume  = {118},
  number  = {20},
  pages   = {e2010588118},
  doi     = {10.1073/pnas.2010588118}
}
```

## Contact
Questions or suggestions: [ilya.kashnitsky@gmail.com](mailto:ilya.kashnitsky@gmail.com)
