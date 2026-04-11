# Economics

Personal economics research — data analysis, visualization, and original work built from primary sources. This is a side project for intellectual exploration: pulling real data, building models, and forming independent conclusions.

## Projects

### `/tax` — Tax Burden Analysis (R / Shiny)

Two interactive Shiny apps visualizing how the U.S. tax system distributes burden across the income spectrum.

| File | Description |
|------|-------------|
| `Income.R` | Federal income tax only — share of income vs. share of taxes paid, effective rates, and after-tax income by percentile group |
| `app_total_tax.R` | All taxes, all levels of government — adds payroll, state/local income, sales/excise, property, and corporate tax to show the full picture |

**Data sources:** IRS Statistics of Income (TY 2022), Congressional Budget Office (2019 distributional analysis), ITEP *Who Pays?* 7th Edition (2024), Tax Foundation (2025 update)

**Key finding:** The federal income tax alone looks highly progressive. Once you include all taxes — especially payroll, sales/excise, and property — the system is dramatically flatter. The bottom 50% pays ~21–22% of income in total taxes; the top 0.1% pays ~35%.

#### Running the apps

```r
install.packages(c("shiny", "ggplot2", "tidyr", "scales"))
shiny::runApp("Income.R")
shiny::runApp("app_total_tax.R")
```

---

*More projects to come as the mood strikes.*
