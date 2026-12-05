# The Data Center Workforce in Brazil: Occupational Composition, Wages, and Worker Retention, 2015–2024

R scripts developed for an empirical study of formal employment associated with data center operations in Brazil between 2015 and 2024.

## Publication

Stivali, M., Campos, A. G., & Kubota, L. C. (2026). A força de trabalho dos data centers no Brasil: composição ocupacional, salários e retenção de trabalhadores, de 2015 a 2024. In *Data centers no Brasil: análises para o fortalecimento da infraestrutura digital* (Chapter 2, pp. 163–193). Comitê Gestor da Internet no Brasil (CGI.br).

- [Published chapter (PDF, in Portuguese)](docs/Stivali%20et%20al%20%282026%29%20-%20Data%20Centers.pdf)

## Background and Data Sources

The study was developed within the framework of a technical cooperation agreement between the Institute for Applied Economic Research (Ipea) and the Brazilian Network Information Center (NIC.br).

The starting point was a list of establishments identified as data centers by Cetic.br|NIC.br. The methodology underlying this list is described in:

Brandão, R., & Lins, L. M. (2025). Data centers no Brasil: mapeamento da infraestrutura digital no Brasil, notas para um estudo sobre data centers. *Panorama Setorial da Internet, 17*(4), 1–20.

[Original publication](https://www.cetic.br/pt/publicacao/ano-xvii-n-4-data-centersno-brasil/)

The initial list was linked to identified microdata from the Brazilian Annual Social Information Report (Relação Anual de Informações Sociais — RAIS), covering the period from 2015 to 2024.

André Gambier Campos prepared the establishment-level longitudinal dataset, which served as the basis for the subsequent empirical analysis.

This repository contains the R scripts developed by Matheus Stivali for importing, restructuring, and analyzing this dataset. The original scripts used to construct the longitudinal dataset from RAIS microdata are not included.

## Repository Structure

```text
.
├── README.md
├── .gitignore
├── docs/
│   └── Stivali et al (2026) - Data Centers.pdf
└── scripts/
    ├── 01_import_data.R
    └── 02_empirical_analysis.R
```

## Available Scripts

| Script | Description |
| --- | --- |
| `01_import_data.R` | Imports the original establishment-level Excel dataset, explicitly defines column types, and saves the dataset in RDS format. |
| `02_empirical_analysis.R` | Restructures the dataset into long format, classifies establishments, constructs indicators, and generates the tables, maps, and charts used in the published chapter. |

The empirical analysis covers:

- Employment levels and establishment size.
- Geographical distribution of establishments.
- Employment in information technology and building maintenance occupations.
- Occupational composition and average wages.
- Educational attainment.
- Job tenure and worker retention.

## Requirements

The scripts require R and the following packages:

```r
install.packages(c(
  "readxl",
  "tidyverse",
  "geobr",
  "sf",
  "stringi",
  "openxlsx",
  "tidytext",
  "svglite"
))
```

The original dataset must be available locally, and the input and output paths must be adjusted before execution.

## Methodological Note

The mean job tenure reported in Tables 4 and 5 is calculated as a weighted mean of establishment-level average tenure, using the number of employment relationships in the corresponding occupational group as weights.

The remaining descriptive statistics (minimum, quartiles, median, and maximum) are calculated from the unweighted distribution of establishment-level average tenure.

These statistics therefore describe different aspects of the underlying distribution.

## Data Availability and Reproducibility

The original list of establishments, identified RAIS microdata, and intermediate datasets are not distributed in this repository.

Consequently, the repository does not provide a standalone replication package. Its purpose is to document the analytical procedures used in the study, support methodological transparency, and facilitate the reuse of relevant code.

The scripts retain the original Portuguese comments and chart labels.

## Code Author

Matheus Stivali

July 2026

## Licensing

The published chapter included in the `docs/` directory is licensed under the [Creative Commons Attribution-NonCommercial 4.0 International License (CC BY-NC 4.0)](https://creativecommons.org/licenses/by-nc/4.0/), in accordance with the original publication.

The R scripts are provided for research transparency and methodological documentation. No additional software license is granted.