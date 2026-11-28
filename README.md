# From Perk to Norm: replication materials

Code to reproduce all tables and figures in

Faizi, Waris Ahmad. 2026. "From Perk to Norm: The Diffusion of Remote Work and the Divergence of Its Satisfaction and Pay." *Social Currents*. https://doi.org/10.1177/23294965261509512

The paper uses six Quality of Working Life modules of the General Social Survey (2002, 2006, 2010, 2014, 2018, and 2022) to ask whether the job-satisfaction premium of working from home survived its rapid spread after 2020. Before the pandemic, remote-work intensity was associated with higher job satisfaction and more work autonomy. In 2022 the job-satisfaction association had fallen to near zero and the autonomy association had weakened, while the earnings gradient of remote work held or grew.

## What is in this repository

| File | Content |
|---|---|
| `replication.R` | One script that reads the GSS file, builds the samples, and produces every table and figure in the paper and the supplement |
| `output/tables/` | CSV versions of Tables 1 to 3 and S1 to S12, written by the script |
| `output/figures/` | PNG versions of Figures 1 to 4 and S1 to S8 (300 dpi), written by the script |
| `output/sessionInfo.txt` | R and package versions from the run that produced the outputs |

The GSS data file is not included because of its size (about 2.4 GB). It is free to download; see the next section.

## Data

1. Go to https://gss.norc.org/get-the-data and download the cumulative data file 1972-2024, release 2, in SAS format. The file is called `gss7224_r2.sas7bdat` and comes inside a zip archive with the codebook.
2. Create a folder named `data` inside this repository and put `gss7224_r2.sas7bdat` there.

The GSS is produced by NORC at the University of Chicago. Please cite the data as recommended on the GSS website when you use them.

## How to run

Open R (version 4.2 or later) with the repository folder as the working directory, then run

```r
source("replication.R")
```

The script installs any missing packages from CRAN. It uses `haven`, `dplyr`, `tidyr`, `survey`, `MASS`, `brant`, `ggplot2`, `scales`, `lavaan`, and `semTools`. Figure S7 (the measurement-model diagram) also needs `semPlot`; the script skips that figure if the package is not installed.

A full run takes about 20 to 40 minutes on a recent laptop. Most of the time goes to the structural equation models. The raw file is kept in memory until the SEM sample is built, so 8 GB of RAM or more is recommended.

## Where each result comes from

| In the paper | Section of `replication.R` | Output file |
|---|---|---|
| Table 1 | 2 | `Table1.csv` |
| Table 2 | 3 | `Table2.csv` |
| Table 3 | 13c | `Table3.csv` |
| Figure 1 | 4 | `Figure1.png` |
| Figure 2 | 5 | `Figure2.png` |
| Figure 3 | 6 | `Figure3.png` |
| Figure 4 | 13c | `Figure4.png` |
| Table S1 | 13a | `TableS1.csv` |
| Table S2 | 13b | `TableS2.csv` |
| Tables S3 and S3a | 13c | `TableS3.csv`, `TableS3a.csv` |
| Table S4 | 13d | `TableS4.csv` |
| Table S5 | 10 | `TableS5.csv` |
| Table S6 | 5 | `TableS6.csv` |
| Table S7 | 11 | `TableS7.csv` |
| Table S8 | 6 | `TableS8.csv` |
| Table S9 | 12 | `TableS9.csv` |
| Table S10 | 13c to 13e | `TableS10.csv` |
| Tables S11 and S12 | 4 | `TableS11.csv`, `TableS12.csv` |
| Figures S1 and S2 | 7 | `FigureS1.png`, `FigureS2.png` |
| Figure S3 | 8 | `FigureS3.png` |
| Figure S4 | 9 | `FigureS4.png` |
| Figures S5 to S7 | 13a | `FigureS5.png` to `FigureS7.png` |
| Figure S8 | 13c | `FigureS8.png` |

Numbers that appear only in the text (the 95% confidence interval of the main interaction, the per-step odds ratio of 0.941 in 2022, the composition of the remote workforce, the Brant test, the pairwise Wald tests, the item-level autonomy gaps, and the factor correlations) are printed to the console under a heading with the same name.

## Notes on the specification

The survey-weighted ordinal and linear models (Tables 1, 2, S5 to S9, S11, S12, and Figures 1 to 3 and S1 to S4) use the GSS weights, with strata defined by year and `VSTRAT` and clusters by `VPSU`. Their control set is sex, race, education, age, marital status, log family income, subjective social class, Census region, occupational prestige, number of children, part-time status, self-employment, government employment, and economic necessity of work.

The structural equation models (Table 3, Tables S1 to S4, S10, and Figures 4 and S5 to S8) use robust maximum likelihood, full-information treatment of missing data, normalized GSS weights, and clustering on the year by stratum by PSU combination. Their control set is sex, race, education, age, marital status, number of children, occupational prestige, part-time status, self-employment, government employment, and economic necessity of work. Subjective social class and Census region enter the survey-weighted models but not the structural equation models. Section 13f of the script re-estimates the structural model with these two controls added, as a sensitivity check; the comparison with the published coefficients is in `output/tables/TableS3_sensitivity.csv`. With the added controls, the remote-work by 2022 interaction for work autonomy is -0.097 (p < .001) instead of -0.090 (p < .01), and the interactions for the other dimensions change by 0.01 or less, except the economic dimension, where the interaction falls from 0.064 (p < .05) to 0.040 (not significant). Subjective class overlaps with the economic factor (financial satisfaction, relative income, and income), so part of that change is expected. The respondent-earnings model in Table S8, which includes class and region, is unaffected.

Negative numbers in the console and in the CSV files use a plain hyphen. The journal typeset them with a minus sign.

## Contact

Waris Ahmad Faizi, Department of Sociology, Virginia Tech. warisahmad@vt.edu
