# traits_by_cover

Code and data for: *[From ground cover to trait coverage across the landscape: prioritising which plant species to measure]* ([Coleman, D; Westoby, M; Wenk, E; Williams, L; Schrader, J], [Ecography], [2026]). DOI: TBA

This repository estimates the total vegetation cover of each plant species across eastern and central Australia. It combines the HAVPlot vegetation plot dataset with the NVIS Major Vegetation Group map. It then assesses how much of that cover has trait data in AusTraits.

## Data

The large data files are not stored in this repository. They are archived on figshare: **10.6084/m9.figshare.30889301**. Download them and put each file at the path shown below, relative to the repository root.

| File | Source |
|---|---|
| `cleaned plot data/cleaned_plots.csv` | figshare (made by `Data standardisation/2_clean_plots_add_NVIS.R`) |
| `cleaned plot data/neat_species_cover.csv` | figshare (made by `Data standardisation/2_clean_plots_add_NVIS.R`) |
| `cleaned plot data/individual_species_data.csv` | figshare (made by `scripts/1_Infer coverage of each species.R`) |
| `cleaned plot data/plot_level_data.csv` | figshare (made by `scripts/1_Infer coverage of each species.R`) |
| `Data standardisation/manual standardisation input files/aggregateOrganismObservation_cover_standardised_full.csv` | figshare (made by `Data standardisation/1_standardise_cover_and_taxonomy.R`) |
| `Data standardisation/raw HAVplot data/` (create this folder; `aggregateOrganismObservation.csv`, `plot.csv`, `plotObservation.csv`, `project.csv`) | HAVPlot dataset [(https://doi.org/10.25919/5cex-4s70)] |
| `Data standardisation/manual standardisation input files/APC-taxon-2025-04-14-5256.csv` | Australian Plant Census taxon export, 14 April 2025 [(https://biodiversity.org.au/nsl/services/export/index)] |
| `Veg_data/NVIS_V7_0_AUST_RASTERS_EXT_ALL/` | NVIS Version 7.0, extant MVG raster (Australian Government DCCEEW) [https://www.dcceew.gov.au/environment/environment-information-australia/discover-datasets/national-vegetation-information-system/data-products)] |

If you only want to reproduce the main results, the figshare files are enough to run `scripts/` from step 1. The raw HAVPlot, APC and NVIS files are needed to re-run the data standardisation and script 1 (NVIS), and for `6_Manuscript_numbers.R` (`plot.csv`, APC). AusTraits 7.0.0 should be downloaded from the `austraits` R package
## Running the analysis

Open `traits_by_cover.Rproj`, or set the working directory to the repository root. All paths are relative to the root.

1. **Data standardisation** (optional; outputs are on figshare)
   - `Data standardisation/1_standardise_cover_and_taxonomy.R`: converts cover classes to percent cover (growth-form-specific means from McNellie et al. 2019, via `standardised_values_for_ranges.csv`), aligns names to the APC and assigns growth forms.
   - `Data standardisation/2_clean_plots_add_NVIS.R`: cleans and filters plots, then assigns NVIS vegetation groups.
2. **Main analysis** (`scripts/`, run in order)
   1. `1_Infer coverage of each species.R`: assigns land area to plots and infers species cover.
   2. `2_Calculate percentiles.R`: calculates species and genus cumulative cover, Table 1 and Supplementary Data 2.
   3. `3_Bootstrap_uncertainty.R`: calculates bootstrap confidence intervals.
   4. `4_Abundance_curve.R`: makes Figure 2 and Supplementary Data 1.
   5. `5_Trait_analysis.R`: calculates trait coverage and makes Tables 2 and 3.
   6. `6_Manuscript_numbers.R`: calculates the numbers quoted in the text and Tables S1–S4, written to `figures/manuscript_numbers/`.
   7. `7_Editable_tables.R`: builds editable Word versions of Tables 1–3 (`figures/Main_text_tables.docx`).
3. **Supplementary analyses** (`scripts/supplementary_scripts/`)
   - `voronoi_alternative.R`: runs the Voronoi area-assignment sensitivity analysis. Run it before the next two scripts.
   - `correlation voronoi main results.R`: produces the Figure S3 statistics.
   - `supplementary_figures.R`: makes Figures S1–S5.
   - `extrapolation_sensitivity.R`: tests sensitivity to the distance from plots.
   - `apc species per state matrix.R` is an earlier exploratory script, kept for the record. It built `occurrence_counts_AVH.csv` (Australasian Virtual Herbarium occurrence counts), which is provided. It uses older file paths and is not needed to reproduce the results.

Outputs are written to `figures/` and `cleaned plot data/`. Figure 1 (`figures/Figure 1.pptx`) was assembled by hand.

## R packages

Analysis was run in R 4.5.2. The scripts use these packages: tidyverse, terra, sf, raster, sp, tidyterra, data.table, deldir, FNN, austraits, APCalign, galah, ozmaps, ggrepel, ggExtra, cowplot, RColorBrewer, gt, kableExtra, webshot2, magick, openxlsx, flextable, officer.


