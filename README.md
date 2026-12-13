# MetabOsteo

## Overview

Code and resources associated with the study:

**Inferring metabolic and therapeutic connections across musculoskeletal disorders using global burden analysis and Mendelian randomization**

MetabOsteo is a publicly available interactive web platform for exploring genetic and therapeutic connections between metabolic traits and musculoskeletal disorders. The platform provides searchable associations, interactive visualizations, and downloadable outputs from Mendelian randomization (MR), linkage disequilibrium score regression (LDSC), drug-target MR, and colocalization analyses.

**Web platform:** https://metabosteo.ffz-bio.cn/

<img width="800" height="600" alt="MetabOsteo platform" src="https://github.com/user-attachments/assets/940f3a8c-86c3-4717-97a3-12c5f8abb15a" />

## Repository Contents

This repository provides R scripts for the statistical analyses and visualization procedures described in the manuscript.

| Scripts | Description |
| --- | --- |
| `1.IVs.R` | Genetic instrument selection and preparation |
| `2.MR.R`, `2.MR_add.R` | Mendelian randomization analyses of metabolic traits |
| `3.LDSC*.R` | Genetic correlation analyses using LD score regression, including complementary and replication analyses |
| `4.Drug_MR*.R` | Drug-target Mendelian randomization analyses and complementary analyses |
| `LD_adjust_IVW.R` | Implementation of LD-adjusted inverse-variance weighted Mendelian randomization |
| `6.coloc.R` | Bayesian colocalization analyses |
| `get_gbd_table_row.R`, `plot_gbd*.R` | Global Burden of Disease data processing and visualization |
| `figure*.R` | Data processing and visualization for the main figures |
| `packages.R` | R package dependencies and visualization settings |

## Data Availability

The analyses were based on publicly available or authorized-access genome-wide association study (GWAS) summary statistics and Global Burden of Disease (GBD) data.

Detailed information on data sources, accession identifiers, study populations, and phenotype definitions is provided in the manuscript and supplementary materials. Original datasets should be obtained from the respective data providers in accordance with their data access and usage policies.

Processed association results are available through the MetabOsteo web platform.

## Software and Dependencies

All statistical analyses and figure generation were performed using R, with additional external tools, including PLINK and LDSC, where applicable.

The required R packages are listed in `packages.R`. Appropriate ancestry-specific LD reference panels are required for LD-dependent analyses.

## Reproducibility

The scripts are organized by analytical module and cover the major analytical procedures described in the manuscript, including:

- Global burden analysis of musculoskeletal disorders
- Genetic instrument selection and preparation
- Mendelian randomization of metabolic traits
- Genetic correlation analysis
- Drug-target Mendelian randomization
- LD-adjusted inverse-variance weighted analysis
- Multiple-testing correction
- Bayesian colocalization analysis
- Cross-ancestry and complementary analyses
- Data visualization and figure generation

Before running the scripts, users should configure local file paths, install the required software and R packages, and prepare the corresponding GWAS datasets and LD reference panels.

Some scripts rely on intermediate datasets generated during preceding analytical steps.

## Interactive Web Platform

MetabOsteo enables researchers to explore metabolic and therapeutic associations across musculoskeletal disorders through searchable results, interactive visualizations, and downloadable datasets.

Access the platform at:

https://metabosteo.ffz-bio.cn/
