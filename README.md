# Sick-Pay Liability and Prevention Incentives

This repository contains the R code used for the numerical analyses, sensitivity analyses and figure generation in the manuscript **"Sick-Pay Liability, Prevention Incentives, and the Design of Cost Sharing"**.

The code includes:

- Modelling employer incentives under alternative sick-pay liability schedules
- Analysis of cost-sharing arrangements, employer and insurer returns, and joint financial surplus
- Numerical verification of the theoretical conditions
- Sensitivity analyses of program costs, effectiveness and intervention timing
- Application to publicly available Norwegian sickness absence statistics
- Generation of all manuscript tables and figures

## Usage

The script was tested with R version 4.5.0. The only additional package required is `openxlsx` for Excel export.

```r
install.packages("openxlsx")
source("RMIR_Paper.R", encoding = "UTF-8")
```

All required data extracts are embedded in the script. No separate data download is necessary.

## Structure

- `RMIR_Paper.R` – Model calculations, numerical verification, sensitivity analyses and generation of manuscript tables and figures.
- `README.md` – Repository overview, usage information and data availability.

The script generates all six manuscript tables and three figures in the `RMIR_paper/` directory. Additional analyses are accessible through `rmir$analyses` in R.

## Data availability

The Norwegian illustration uses publicly available aggregate sickness absence statistics from the Norwegian Labour and Welfare Administration (NAV), covering 2002–2025.

- [NAV – Annual sickness absence statistics](https://www.nav.no/no/nav-og-samfunn/statistikk/sykefravar-statistikk/sykefravaersstatistikk-arsstatistikk)
- [Mean duration by diagnosis group (Excel)](https://www.nav.no/_/attachment/download/0a9bb9ec-9026-4c3d-8c7f-7703783a011f:5b3c1288b58132325af038f43dafaca596d26a0c/Gjennomsnittlig%20varighet%20for%20avsluttede%20sykefrav%C3%A6rstilfeller.%20Etter%20fylke%20og%20diagnosegrupper.%20%C3%85r%20_2025.xlsx)
- [Sickness absence spells by duration group (Excel)](https://www.nav.no/_/attachment/download/59a46c99-5b54-4b8d-b60f-ad3d9584c33c:3ebbaf21edc49586555d41e36b3607733cba9402/Varighet%20for%20avsluttede%20sykefrav%C3%A6r.%20Varighetsgruppe.%20%C3%85r_2025.xlsx)

Program costs and intervention effects are based on illustrative model assumptions. No individual-level or employer-level data are used.

> This repository contains the analysis code prepared for peer review.
