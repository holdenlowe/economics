# U.S. Tax Burden Explorer

Two R Shiny dashboards for exploring how U.S. income and taxes are distributed across income groups. Compare federal income tax with a broader estimate that includes payroll, state and local income, sales and excise, property, and corporate taxes.

![Grouped bar chart comparing estimated combined tax rates and federal income tax rates across seven income groups](tax-rate-preview.png)

*Preview from the combined tax dashboard. The combined rates are model estimates.*

## Explore the dashboards

| Dashboard | What you can explore |
| --- | --- |
| [Federal income tax](app.R) | Compare shares of income and federal income tax, effective rates, and average after-tax income across groups. |
| [Combined tax burden](app_total_tax.R) | Compare estimated total rates with federal income tax alone, see the breakdown by tax type, and inspect the assumptions behind the estimates. |

## Run locally

Clone or download the repository. From its root directory in R, install the dependencies once.

```r
install.packages(c("shiny", "ggplot2", "dplyr", "tidyr", "scales"))
```

Run either line to open its dashboard. Stop the running app before starting the other one.

```r
shiny::runApp("app.R")
shiny::runApp("app_total_tax.R")
```

The scripts contain the data used by the dashboards, so no separate data download is required.

## Data and methodology

The federal dashboard uses rounded tax-year 2022 figures from [IRS Statistics of Income](https://www.irs.gov/statistics/soi-tax-stats-individual-income-tax-returns-complete-report-publication-1304) and the [Tax Foundation’s 2022 federal income tax summary](https://taxfoundation.org/data/all/federal/latest-federal-income-tax-data-2025/). The combined dashboard also draws on the [Congressional Budget Office’s 2019 household income report](https://www.cbo.gov/publication/58781) and [ITEP’s *Who Pays?*, seventh edition](https://itep.org/whopays-7th-edition/).

The combined model uses sources from different years and interpolates where their income groups differ. See the dashboard’s **Assumptions & Sources** tab for the tax categories, interpolation rules, and incidence assumptions.
