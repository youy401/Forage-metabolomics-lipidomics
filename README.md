# Forage-metabolomics-lipidomics

R scripts used to generate the figures in:

Choi, Y. et al. Metabolomic and lipidomic datasets of forage plants grown in Canadian prairie grazing lands. *Scientific Data* (under revision).

## Scripts

| Script | Figure |
|---|---|
| `Figure3AB_UpSet.R` | Figure 3A and 3B: UpSet plots of shared and unique Tier 1 and Tier 2 metabolites (also exports the species-specific unique metabolites) |
| `Figure3D_labeling_channel.R` | Figure 3D: proportion of Tier 1 and Tier 2 peak pairs in each labeling channel (amine/phenol, carboxyl, hydroxyl and carbonyl) in each forage sample |
| `Figure4C_lipid_tier_counts.R` | Figure 4C: number of lipid features detected in each forage sample by tier |
| `Figure4D_lipid_class.R` | Figure 4D: number of Tier 1 and Tier 2 lipids in each lipid class, with the eight forage samples pooled |
| `Figure5_PCA.R` | Figure 5: PCA score plots of the metabolomic and lipidomic datasets with QC samples (from MetaboAnalyst 6.0 output) |

## Input files

Place the input files in a `data/` folder; figures are written to `output/`.

- `data/Forage_metabolites_CIL_LC-MS_tiered_annotation.xlsx`: all peak pairs detected by CIL LC–MS with tiered annotations, one sheet per forage sample (AF, SL, BG, SB, SW, SD, SK, SN). Used by `Figure3AB_UpSet.R` and `Figure3D_labeling_channel.R`.
- `data/Forage_lipids_LC-MSMS_tiered_annotation.xlsx`: all lipid features detected by LC–MS/MS with tiered annotations, lipid classes and categories, one sheet per forage sample. Used by `Figure4D_lipid_class.R`.
- `data/lipids_by_sample_missing_values.xlsx`: lipid features of each forage sample with non-detected values as NA (one sheet per sample). Used by `Figure4C_lipid_tier_counts.R`.
- `data/pca_score3d_metabolomics.json` and `data/pca_score3d_lipidomics.json`: PCA score files exported from MetaboAnalyst 6.0. Used by `Figure5_PCA.R`.

The two `Forage_*.xlsx` files are the processed data tables deposited at figshare (https://doi.org/10.6084/m9.figshare.34918560).

## Counting rule (Figure 3A and 3B)

A metabolite is defined by its NovaMT Library No. together with its compound name. Compound names written with different letter case for the same library entry are counted once, and a compound detected in two labeling channels is counted as two metabolites, as it matches two entries of the CIL Library.

## Requirements

R (≥ 4.3) with tidyverse, readxl, writexl, UpSetR, magick, jsonlite, ggrepel and patchwork.

## Data availability

- Raw data and metabolite assignment files: MetaboLights MTBLS13328 (metabolomics, https://identifiers.org/metabolights:MTBLS13328) and MTBLS13430 (lipidomics, https://identifiers.org/metabolights:MTBLS13430)
- Processed data tables: figshare, https://doi.org/10.6084/m9.figshare.34918560
