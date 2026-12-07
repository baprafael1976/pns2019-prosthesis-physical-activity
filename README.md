# Dental prostheses and leisure-time physical activity in Brazilian adults with tooth loss (PNS 2019)

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24719982.svg)](https://doi.org/10.5281/zenodo.24719982)

Analysis code for a cross-sectional study using the 2019 Brazilian National Health Survey (Pesquisa Nacional de Saúde, PNS 2019, IBGE). Among adults aged 18 years or older with at least one missing tooth, we estimate the association between dental prosthesis use and sufficient leisure-time physical activity (≥150 min/week of moderate-equivalent activity), accounting for the complex survey design. Measured body mass index (anthropometry subsample) is a secondary outcome.

## Data
The microdata are public and are **not** redistributed here. Download from the IBGE FTP server and keep this folder layout:

```
<project>/
  dados_brutos/PNS_2019.txt                 # from ftp.ibge.gov.br/PNS/2019/Microdados/Dados/PNS_2019_20220525.zip
  documentacao/dic/input_PNS_2019.txt       # from ftp.ibge.gov.br/PNS/2019/Microdados/Documentacao/Dicionario_e_input_20220530.zip
  codigo_R/                                 # this repository's scripts
```

## How to run
From the project folder: `Rscript codigo_R/rodar_tudo.R` (about 2 minutes).

| Script | What it does |
|---|---|
| `01_preparar_base.R` | Reads the fixed-width microdata with IBGE positions, derives tooth loss, prosthesis use, leisure-time physical activity, covariates and measured BMI; writes `analise/base_analitica.csv` |
| `00_comum.R` | Loads the analytic file, sets reference levels, survey design (PSU, strata, calibrated weights) and adjustment blocks |
| `02_teste_vai_nao_vai.R` | Unadjusted weighted prevalence of activity by tooth loss and prosthesis (pre-specified go/no-go check) |
| `03_modelos_principais.R` | Table 1, prevalence ratios (Poisson, design-based variance) across adjustment blocks, interactions |
| `04_sensibilidade.R` | Alternative outcomes, chewing difficulty as mediator, restrictions, E-values |
| `05_imc.R` | Secondary outcome: measured BMI, obesity and underweight |
| `06_tabelas_figura.R` | Final tables (English, CSV) and Figure 1 (forest plot; PDF, PNG and TIFF) |
| `07_graphical_abstract.R` | Graphical abstract (PNG and TIFF) |

Outputs are written to `resultados/`; the versions obtained by the author are included.

## Descriptive statistics (supplementary)
`descritiva/descritiva.R` computes descriptive statistics of the analytic file (mean, SD, median, mode, minimum, maximum, quartiles, unweighted and survey-weighted) for all adults, for adults with tooth loss and for the anthropometry subsample, plus weighted frequency tables for the categorical variables, and draws 11 illustrative figures (age-sex pyramid, sociodemographic profile, tooth loss by age, scatter of age by teeth lost, leisure-time activity, BMI and others). Labels and comments are in Portuguese; the PNG device uses `type = "quartz"` (macOS), change it to `"cairo"` on other systems. It needs `analise/base_analitica.csv` (created by `01_preparar_base.R`) and the `survey` package. Run from the project folder: `Rscript descritiva/descritiva.R`. Tables and figures are written to `descritiva/` and are not versioned here.

## Software
R 4.6.2 with the `survey` package 4.5 (base R otherwise).

## Licence
MIT.

## How to cite
Baptista RR. Code for: Dental prosthesis use and leisure-time physical activity among adults with tooth loss, a nationwide cross-sectional study in Brazil (PNS 2019). Version v1.0.0. Zenodo; 2026. https://doi.org/10.5281/zenodo.24719982
