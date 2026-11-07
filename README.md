# Forage-metabolomics-lipidomics

R scripts used to generate figures in:

Choi, Y. et al. Metabolomic and lipidomic datasets of forage plants grown in Canadian prairie grazing lands. *Scientific Data* (under revision).

## Scripts

| Script | Figure |
|---|---|
| `Figure3AB_UpSet.R` | Figure 3A and 3B: UpSet plots of shared and unique Tier 1 and Tier 2 metabolites (also exports the species-specific unique metabolites, Table S4) |
| `Figure3D_chemical_class.R` | Figure 3D: relative abundance of chemical classes of Tier 1 and Tier 2 metabolites |
| `Figure4C_lipid_tier_counts.R` | Figure 4C: number of lipid features detected in each forage sample by tier |
| `Figure4D_lipid_subclass.R` | Figure 4D: distribution of lipid subclasses of Tier 1 and Tier 2 lipids |
| `Figure5_PCA.R` | Figure 5: PCA score plots of the metabolomic and lipidomic datasets with QC samples (from MetaboAnalyst 6.0 output) |

## Input files

Place the input files in a `data/` folder; figures are written to `output/`.

- `data/metabolites_by_sample.xlsx`: Tier 1 and Tier 2 metabolites of each forage sample (one sheet per sample: AF, SL, BG, SB, SW, SD, SK, SN), derived from Table S1.
- `data/lipids_by_sample_missing_values.xlsx`: lipid features of each forage sample with non-detected values as NA (one sheet per sample), derived from Table S3.
- `data/lipids_by_sample_annotated.xlsx`: Tier 1 and Tier 2 lipids of each forage sample with lipid class, and a `Lipid_metadata` sheet mapping each class to its subclass.
- `data/pca_score3d_metabolomics.json` and `data/pca_score3d_lipidomics.json`: PCA score files exported from MetaboAnalyst 6.0.

## Requirements

R (≥ 4.3) with tidyverse, readxl, writexl, UpSetR, magick, jsonlite, ggplot2, dplyr, ggrepel, and patchwork.

## Data availability

- Raw and processed data: MetaboLights MTBLS13328 (metabolomics) and MTBLS13430 (lipidomics)
- Supplementary tables (Tables S1–S4): figshare https://doi.org/10.6084/m9.figshare.34918560
