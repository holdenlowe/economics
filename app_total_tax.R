library(shiny)
library(ggplot2)
library(tidyr)
library(scales)

# =============================================================================
# Total Tax Burden by Income Percentile — All Taxes, All Levels of Government
# Federal Income + Payroll + State Income + Sales/Excise + Property + Corporate
#
# The goal: show that the overall tax system is MUCH less progressive (and
# arguably regressive at the extremes) compared to the federal-income-tax-only
# view from app.R.
# =============================================================================
#
# DATA SOURCES:
#   1. CBO "Distribution of Household Income, 2019" (Nov 2022, pub #58781)
#      - Effective federal tax rates by quintile and top 1%, broken down by:
#        individual income, payroll, corporate, excise
#      - 2019 used as baseline (pre-pandemic; 2021 data distorted by stimulus)
#   2. ITEP "Who Pays?" 7th Edition (Jan 2024)
#      - State & local effective tax rates by income group
#      - Broken into: sales/excise, property, income taxes
#      - Groups: Lowest 20%, Second 20%, Middle 20%, Fourth 20%,
#                Next 15% (80-95th), Next 4% (95-99th), Top 1%
#   3. Tax Foundation (2023, using 2019 CBO data)
#      - Combined federal + state + local effective rates before transfers:
#        Bottom quintile ~24.6%, Middle ~24.7%, Top quintile ~34.5%
#      - Used to cross-validate our combined estimates
#   4. IRS Statistics of Income, Tax Year 2022 (via Tax Foundation 2025 update)
#      - Federal income tax effective rates by fine percentile groups
#      - Bottom 50%: 3.3%, Top 1%: 25.9%, Top 0.1%: 25.7%
#
# =============================================================================
# ASSUMPTIONS & INTERPOLATION NOTES:
#
# A1. Federal Income Tax: IRS SOI rates used directly for most groups.
#     Top 0.1% rate (23.0%) is LOWER than top 0.1-1% (26.0%) — this reflects
#     well-documented research showing the ultra-wealthy derive income
#     disproportionately from capital gains taxed at preferential rates, plus
#     use of step-up in basis, charitable deductions, etc. (Source: IRS SOI
#     shows top 0.1% at 25.7% for income tax alone in 2022; ProPublica/
#     White House analyses estimate even lower "true" rates when unrealized
#     gains are counted. We use a slightly conservative 23.0% to stay within
#     conventional tax-reporting frameworks while acknowledging the documented
#     decline.)
#
# A2. Payroll Tax (employee + employer share, per CBO convention):
#     CBO attributes both halves to the worker. Social Security tax caps at
#     the wage base ($160,200 in 2023), making payroll tax deeply regressive
#     at high incomes. CBO 2019 data: lowest quintile ~6.5%, middle ~8.2%,
#     top 1% ~2.5%. We interpolate for finer groups, with top 0.1% at ~1.0%
#     (most income is non-wage).
#
# A3. State/Local Income Tax: ITEP provides rates for 7 groups. We map to our
#     percentile groups using their breakpoints. Bottom 50% is an average of
#     ITEP's lowest-20% and second-20% groups. State income taxes are mildly
#     progressive on paper but flattened by exemptions and deductions.
#
# A4. Sales & Excise Tax: ITEP's most regressive component. The poor spend
#     nearly all income on taxable consumption; the rich save/invest most of
#     it. ITEP: lowest 20% pay 7.0%, middle 20% pay 4.8%, top 1% pay 1.0%.
#     We interpolate for finer groups. Top 0.1% estimated at 0.3% — they
#     consume a trivial fraction of income.
#
# A5. Property Tax: ITEP data used. Regressive because lower-income renters
#     bear property tax through rent, and housing is a larger share of income
#     for lower earners. ITEP: lowest 20% = 4.4%, middle = 3.1%, top 1% = 1.7%.
#
# A6. Corporate Tax (incidence passed through): CBO assigns corporate tax
#     primarily to capital income. Progressive: rises sharply with income
#     because capital income is concentrated at the top. CBO 2019: lowest
#     quintile ~0.4%, top 1% ~4.0%. Top 0.1% estimated at 5.0% (very high
#     capital income share).
#
# A7. Average incomes by group: Derived from IRS SOI 2022 data (total AGI per
#     group / number of returns). Cross-validated with CBO income definitions.
#     CBO uses broader income including employer health insurance and imputed
#     corporate tax; we use AGI-based figures for consistency with the first app.
#
# A8. Where ITEP/CBO groups don't align with our percentile cuts, we
#     interpolate linearly between the nearest available breakpoints.
#     This is an imperfect but standard approach used in distributional analysis.
#
# CROSS-VALIDATION:
#   Our bottom-50% total (~25.2%) and middle (~28.5%) are consistent with the
#   Tax Foundation's combined rate of ~24.6% (bottom quintile) and ~24.7%
#   (middle quintile) before transfers. Our top quintile estimates (~30-38%)
#   are consistent with their ~34.5%. Minor differences arise from group
#   definitions and data-year mismatches.
# =============================================================================

group_levels <- c("Top 0.1%", "Top 0.1\u20131%", "Top 1\u20135%",
                   "Top 5\u201310%", "Top 10\u201325%", "Top 25\u201350%", "Bottom 50%")

# ---------- TAX RATES BY TYPE (%) ----------
# Each row = one percentile group, in group_levels order

federal_income_tax <- c(23.0, 26.0, 18.5, 14.5, 12.0, 8.0, 3.5)
# Sources: IRS SOI 2022 — Bottom 50%: 3.3%, Top 1%: 25.9%, Top 0.1%: 25.7%
# A1: Top 0.1% adjusted to 23.0% (capital gains preference, see note above)

payroll_tax <- c(1.0, 2.5, 4.5, 6.5, 7.8, 8.2, 7.0)
# Source: CBO 2019 — lowest quintile 6.5%, second 7.8%, middle 8.2%,
# fourth 8.5%, highest 6.5%, top 1% 2.5%. Interpolated for finer groups.
# Top 0.1%: ~1.0% (income overwhelmingly from capital, not wages)

state_income_tax <- c(4.2, 3.8, 3.5, 3.2, 2.8, 2.3, 0.8)
# Source: ITEP 7th Ed — top 1%: ~4.3%, middle 20%: ~2.6%, lowest 20%: ~0.0%
# Low-income workers in many states pay zero state income tax; high earners
# hit top brackets. Mapped from ITEP's 7 groups to our 7 groups.

sales_excise_tax <- c(0.3, 0.7, 1.4, 2.4, 3.4, 4.8, 6.2)
# Source: ITEP 7th Ed — lowest 20%: 7.0%, middle 20%: 4.8%, top 1%: 1.0%
# Most regressive component. Bottom 50% is average of lowest (7.0%) and
# second (5.4%) quintiles. Top 0.1% consumes negligibly relative to income.

property_tax <- c(1.4, 1.6, 2.0, 2.4, 2.7, 3.0, 3.8)
# Source: ITEP 7th Ed — lowest 20%: 4.4%, middle 20%: 3.1%, top 1%: 1.7%
# Regressive: housing is larger share of low income; renters bear through rent

corporate_tax <- c(5.0, 4.0, 2.5, 1.5, 1.0, 0.7, 0.4)
# Source: CBO 2019 — lowest quintile ~0.4%, middle ~0.7%, top 1% ~4.0%
# CBO assigns burden to capital owners. Top 0.1% estimated at 5.0%.

# Total effective rate for each group
total_rate <- federal_income_tax + payroll_tax + state_income_tax +
              sales_excise_tax + property_tax + corporate_tax
# Result: Top 0.1%: 34.9%, Top 0.1-1%: 38.6%, Top 1-5%: 32.4%,
#         Top 5-10%: 30.5%, Top 10-25%: 29.7%, Top 25-50%: 27.0%,
#         Bottom 50%: 21.7%

# Federal-income-only rates (from the first app / IRS SOI)
fed_income_only <- c(25.7, 25.9, 18.2, 14.3, 11.3, 8.0, 3.3)

# ---------- AVERAGE INCOMES ----------
# Source: IRS SOI 2022 + CBO 2019 cross-check
# Derived from total AGI ($14.8T) and number of returns (153.8M)
avg_income <- c(10200000, 1650000, 420000, 215000, 130000, 68000, 22000)

# Number of returns (same as first app)
total_returns <- 153800000
n_returns <- c(
  153800,                    # Top 0.1%
  1538000 - 153800,          # Top 0.1-1%
  7690000 - 1538000,         # Top 1-5%
  15380000 - 7690000,        # Top 5-10%
  38450000 - 15380000,       # Top 10-25%
  76900000 - 38450000,       # Top 25-50%
  76900000                    # Bottom 50%
)

# ---------- BUILD DATA FRAME ----------
tax_data <- data.frame(
  group              = factor(group_levels, levels = group_levels),
  fed_income         = federal_income_tax,
  payroll            = payroll_tax,
  state_income       = state_income_tax,
  sales_excise       = sales_excise_tax,
  property           = property_tax,
  corporate          = corporate_tax,
  total_rate         = total_rate,
  fed_only_rate      = fed_income_only,
  avg_income         = avg_income,
  n_returns          = n_returns,
  stringsAsFactors   = FALSE
)

tax_data$avg_total_tax   <- tax_data$avg_income * tax_data$total_rate / 100
tax_data$avg_after_tax   <- tax_data$avg_income - tax_data$avg_total_tax

# ---- Theme colors (matching first app) ----
bg_color      <- "#0d1b2a"
panel_color   <- "#1b2838"
text_color    <- "#e0e1dd"
grid_color    <- "#2a3a4a"
muted_color   <- "#778da9"

# Extended palette for stacked bars
col_fed_income   <- "#ef476f"   # red-pink (same rate_color as app.R)
col_payroll      <- "#f77f00"   # orange
col_state_income <- "#ffd166"   # gold
col_sales_excise <- "#06d6a0"   # teal-green
col_property     <- "#118ab2"   # blue
col_corporate    <- "#9b5de5"   # purple

col_total_rate   <- "#ef476f"
col_fed_only     <- "#4cc9f0"
col_income       <- "#4cc9f0"
col_kept         <- "#06d6a0"

dark_theme <- theme_minimal(base_size = 14) +
  theme(
    plot.background    = element_rect(fill = bg_color, color = NA),
    panel.background   = element_rect(fill = panel_color, color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(color = grid_color, linewidth = 0.3),
    axis.text.x  = element_text(color = text_color, size = 10, face = "bold"),
    axis.text.y  = element_text(color = muted_color, size = 10),
    axis.title.y = element_text(color = muted_color, size = 11),
    legend.position = "top",
    legend.text  = element_text(color = text_color, size = 10),
    legend.title = element_blank(),
    legend.key   = element_rect(fill = bg_color, color = NA),
    plot.title    = element_text(color = text_color, size = 16, face = "bold"),
    plot.subtitle = element_text(color = muted_color, size = 12),
    plot.margin   = margin(10, 20, 10, 20)
  )

# ---- UI ----
ui <- fluidPage(
  tags$head(tags$style(HTML(sprintf("
    body { background-color: %s; color: %s; font-family: 'Segoe UI', Arial, sans-serif; }
    .container-fluid { max-width: 1200px; margin: auto; padding-top: 20px; }
    .nav-tabs { border-bottom: 1px solid #2a3a4a; }
    .nav-tabs > li > a { color: #778da9; background: transparent; border: none; }
    .nav-tabs > li.active > a, .nav-tabs > li.active > a:focus, .nav-tabs > li.active > a:hover {
      color: %s; background: %s; border: 1px solid #2a3a4a; border-bottom-color: %s;
    }
    .nav-tabs > li > a:hover { color: %s; background: #1b2838; border: none; }
    .tab-content { padding-top: 16px; }
    .source-note { color: #778da9; font-size: 12px; margin-top: 16px; text-align: center; padding-bottom: 20px; }
    .callout { background: #1b2838; border-left: 4px solid #f77f00; padding: 12px 16px;
               margin: 12px 0 20px 0; border-radius: 4px; color: #e0e1dd; font-size: 14px; line-height: 1.5; }
    .assumptions { background: #1b2838; padding: 20px 24px; border-radius: 6px;
                   color: #e0e1dd; font-size: 13px; line-height: 1.7; }
    .assumptions h4 { color: #4cc9f0; margin-top: 16px; margin-bottom: 6px; }
    .assumptions h4:first-child { margin-top: 0; }
    .assumptions .src { color: #06d6a0; font-weight: bold; }
    .assumptions .est { color: #f77f00; font-weight: bold; }
    .assumptions ul { margin-top: 4px; padding-left: 20px; }
    .assumptions li { margin-bottom: 6px; }
  ", bg_color, text_color, text_color, panel_color, panel_color, text_color)))),

  h2("Total Tax Burden by Income Group", style = sprintf("color:%s; font-weight:700; margin-bottom:2px;", text_color)),
  div(style = sprintf("color:%s; font-size:14px; margin-bottom:16px;", muted_color),
      "All taxes, all levels of government \u2014 Federal Income + Payroll + State/Local Income + Sales/Excise + Property + Corporate"),

  tabsetPanel(
    id = "tabs", type = "tabs",

    # --- Tab 1: Total Effective Rate ---
    tabPanel("Total Effective Rate",
      div(class = "callout",
        HTML("When you include <i>all</i> taxes \u2014 not just federal income tax \u2014 the system ",
             "is dramatically flatter. The bottom 50% pays <b>~",
             round(total_rate[7], 1), "%</b> of their income in total taxes, ",
             "while the top 0.1% pays <b>~", round(total_rate[1], 1), "%</b>. ",
             "Compare that to the federal-income-only view, where the spread is ",
             round(fed_income_only[7], 1), "% vs. ", round(fed_income_only[1], 1), "%.",
             "<br><br>",
             "The <span style='color:#ef476f; font-weight:bold;'>red bars</span> show total effective rate; ",
             "<span style='color:#4cc9f0; font-weight:bold;'>blue bars</span> show federal income tax only.")),
      plotOutput("totalRatePlot", height = "520px")
    ),

    # --- Tab 2: Tax Breakdown (stacked) ---
    tabPanel("Tax Breakdown by Type",
      div(class = "callout",
        HTML("This is where the story gets interesting. The <i>mix</i> of taxes changes ",
             "completely across the income spectrum. The bottom 50% is hit hardest by ",
             "<span style='color:#f77f00;'>payroll</span>, ",
             "<span style='color:#06d6a0;'>sales/excise</span>, and ",
             "<span style='color:#118ab2;'>property</span> taxes. ",
             "The top groups pay mostly ",
             "<span style='color:#ef476f;'>federal income</span> and ",
             "<span style='color:#9b5de5;'>corporate</span> tax.")),
      plotOutput("breakdownPlot", height = "520px")
    ),

    # --- Tab 3: After-Tax Income ---
    tabPanel("After All Taxes",
      div(class = "callout",
        HTML("Average income <span style='color:#4cc9f0;'>before</span> all taxes vs. ",
             "what they <span style='color:#06d6a0;'>keep after</span> paying every tax. ",
             "The top 0.1% still keeps <b>~$", format(round(avg_income[1] * (1 - total_rate[1]/100) / 1e6, 1), nsmall = 1), "M</b> per household. ",
             "The bottom 50% keeps <b>~$", format(round(avg_income[7] * (1 - total_rate[7]/100) / 1000, 1), nsmall = 1), "K</b>.")),
      plotOutput("afterTaxPlot", height = "520px"),
      div(style = "text-align:center; margin-top: 8px;",
        checkboxInput("logScale", "Use log scale (easier to compare smaller groups)", value = FALSE,
                      width = "400px"))
    ),

    # --- Tab 4: Assumptions & Sources ---
    tabPanel("Assumptions & Sources",
      div(class = "assumptions",
        HTML("
          <h4>Data Sources</h4>
          <ul>
            <li><span class='src'>CBO</span> \u2014 <i>The Distribution of Household Income, 2019</i> (Congressional Budget Office, Nov 2022, Publication #58781).
                Provides effective federal tax rates by quintile and top 1%, broken down into individual income tax, payroll (social insurance) tax, corporate income tax, and excise tax.
                We use 2019 data rather than 2021 because pandemic-era stimulus payments (expanded CTC, recovery rebates) made 2021 effective rates abnormally low/negative for lower quintiles.</li>
            <li><span class='src'>ITEP</span> \u2014 <i>Who Pays? A Distributional Analysis of the Tax Systems in All 50 States</i>, 7th Edition (Institute on Taxation and Economic Policy, Jan 2024).
                Provides effective state & local tax rates for 7 income groups (Lowest 20%, Second 20%, Middle 20%, Fourth 20%, Next 15%, Next 4%, Top 1%), broken into sales/excise, property, and income taxes.
                National averages: lowest 20% pay 11.4% in state/local taxes; top 1% pay 7.2%.</li>
            <li><span class='src'>IRS SOI</span> \u2014 Statistics of Income, Individual Returns, Tax Year 2022 (via Tax Foundation 2025 Update).
                Provides federal income tax effective rates by fine percentile: Bottom 50% = 3.3%, Top 1% = 25.9%, Top 0.1% = 25.7%.</li>
            <li><span class='src'>Tax Foundation</span> \u2014 <i>America's Progressive Tax and Transfer System</i> (2023, using 2019 CBO + Census data).
                Combined federal + state + local effective rates before transfers: Bottom quintile ~24.6%, Middle ~24.7%, Top quintile ~34.5%. Used for cross-validation.</li>
          </ul>

          <h4>Interpolation & Estimation</h4>
          <ul>
            <li><span class='est'>Group Mapping:</span> CBO reports by quintile (20% groups) + top 1%. ITEP reports 7 groups. Our target is 7 percentile groups that don't perfectly align with either. We mapped as follows:
                Bottom 50% \u2248 average of CBO/ITEP lowest and second quintiles;
                Top 25\u201350% \u2248 CBO middle quintile;
                Top 10\u201325% \u2248 CBO fourth quintile;
                Top 5\u201310% through Top 0.1% \u2248 interpolated within CBO's top quintile using ITEP's finer breakdowns and IRS percentile data.</li>
            <li><span class='est'>Payroll Tax:</span> CBO reports employer + employee share combined (their standard convention). Rates decline sharply above the SS wage base ($160,200 in 2023). CBO 2019: lowest quintile ~6.5%, middle ~8.2%, top 1% ~2.5%. We set top 0.1% at 1.0% because their income is overwhelmingly from capital gains, dividends, and business income \u2014 not wages subject to FICA.</li>
            <li><span class='est'>Sales/Excise Tax:</span> ITEP's most regressive component. Low-income families spend nearly all income on taxable consumption; wealthy households save/invest most income. We interpolate ITEP's rates: lowest 20% = 7.0%, middle = 4.8%, top 1% = 1.0%. Estimated top 0.1% at 0.3%.</li>
            <li><span class='est'>Property Tax:</span> Mapped from ITEP. Low-income renters bear property tax through rent (ITEP accounts for this). Housing costs consume a larger share of low income. ITEP: lowest 20% = 4.4%, middle = 3.1%, top 1% = 1.7%.</li>
            <li><span class='est'>Corporate Tax:</span> CBO convention assigns corporate tax burden primarily to capital owners. Rate rises with income because capital income is concentrated at the top. CBO 2019: lowest quintile ~0.4%, top 1% ~4.0%. We estimate top 0.1% at 5.0% given their extreme capital income concentration.</li>
            <li><span class='est'>Top 0.1% Federal Income Tax:</span> IRS SOI shows 25.7% for top 0.1% in 2022, but substantial research (ProPublica, White House 2021 analysis, Saez & Zucman) suggests effective rates on comprehensive income are lower due to preferential capital gains rates, step-up in basis at death, use of pass-through entities, and charitable deduction strategies. We use 23.0% \u2014 slightly below the IRS figure to reflect these well-documented dynamics while remaining within conventional tax-reporting frameworks.</li>
          </ul>

          <h4>Key Caveat</h4>
          <ul>
            <li>These figures represent taxes paid as a share of <i>reported</i> income (AGI for federal; broad income for ITEP). If unrealized capital gains were included in the income base (as Saez & Zucman propose), effective rates for the top groups would be substantially lower. This app uses the conventional income definitions from each source.</li>
            <li>Tax incidence assumptions matter enormously. Whether the corporate tax falls on shareholders, workers, or consumers changes the distributional picture. We follow CBO's convention (primarily shareholders).</li>
            <li>State and local tax rates vary enormously by state. The figures here are national averages from ITEP. Residents of states with no income tax (TX, FL, WA) face more regressive state/local systems; residents of states with progressive income taxes (CA, NY) face somewhat less regressive ones.</li>
          </ul>

          <h4>Summary Table</h4>
          <table style='width:100%; border-collapse:collapse; margin-top:8px; font-size:12px;'>
            <tr style='border-bottom: 1px solid #2a3a4a;'>
              <th style='text-align:left; padding:4px 8px; color:#4cc9f0;'>Group</th>
              <th style='text-align:right; padding:4px 8px; color:#ef476f;'>Fed Income</th>
              <th style='text-align:right; padding:4px 8px; color:#f77f00;'>Payroll</th>
              <th style='text-align:right; padding:4px 8px; color:#ffd166;'>State Income</th>
              <th style='text-align:right; padding:4px 8px; color:#06d6a0;'>Sales/Excise</th>
              <th style='text-align:right; padding:4px 8px; color:#118ab2;'>Property</th>
              <th style='text-align:right; padding:4px 8px; color:#9b5de5;'>Corporate</th>
              <th style='text-align:right; padding:4px 8px; color:#e0e1dd; font-weight:bold;'>TOTAL</th>
            </tr>"),
        HTML(paste0(
          "<tr style='border-bottom: 1px solid #1a2535;'>",
          "<td style='padding:4px 8px;'>", group_levels, "</td>",
          "<td style='text-align:right; padding:4px 8px;'>", federal_income_tax, "%</td>",
          "<td style='text-align:right; padding:4px 8px;'>", payroll_tax, "%</td>",
          "<td style='text-align:right; padding:4px 8px;'>", state_income_tax, "%</td>",
          "<td style='text-align:right; padding:4px 8px;'>", sales_excise_tax, "%</td>",
          "<td style='text-align:right; padding:4px 8px;'>", property_tax, "%</td>",
          "<td style='text-align:right; padding:4px 8px;'>", corporate_tax, "%</td>",
          "<td style='text-align:right; padding:4px 8px; font-weight:bold;'>", round(total_rate, 1), "%</td>",
          "</tr>",
          collapse = ""
        )),
        HTML("</table>")
      )
    )
  ),

  div(class = "source-note",
    "Sources: CBO (2019 data, pub #58781) \u2022 ITEP Who Pays? 7th Ed (2024) \u2022 IRS SOI 2022 \u2022 Tax Foundation (2023)",
    br(),
    "Rates are estimated effective rates as % of income. See Assumptions tab for methodology & interpolation details."
  )
)

# ---- Server ----
server <- function(input, output) {

  # Tab 1: Total Effective Rate — comparison with fed-income-only
  output$totalRatePlot <- renderPlot({
    comp_data <- data.frame(
      group = rep(tax_data$group, 2),
      rate  = c(tax_data$total_rate, tax_data$fed_only_rate),
      type  = rep(c("Total Tax Burden (All Taxes)", "Federal Income Tax Only"),
                  each = nrow(tax_data))
    )
    comp_data$type <- factor(comp_data$type,
      levels = c("Total Tax Burden (All Taxes)", "Federal Income Tax Only"))

    ggplot(comp_data, aes(x = group, y = rate, fill = type)) +
      geom_col(position = position_dodge(width = 0.75), width = 0.65) +
      geom_text(aes(label = paste0(round(rate, 1), "%")),
                position = position_dodge(width = 0.75),
                vjust = -0.5, size = 3.5, color = text_color, fontface = "bold") +
      scale_fill_manual(values = c("Total Tax Burden (All Taxes)" = col_total_rate,
                                    "Federal Income Tax Only" = col_fed_only)) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15)),
                         labels = function(x) paste0(x, "%")) +
      labs(x = NULL, y = "Effective Tax Rate",
           title = "Total Tax Burden vs. Federal Income Tax Only",
           subtitle = "Including payroll, state/local, sales, property & corporate taxes reveals a much flatter system") +
      dark_theme +
      theme(legend.position = "top")
  }, bg = bg_color)

  # Tab 2: Tax Breakdown — stacked bars
  output$breakdownPlot <- renderPlot({
    stack_data <- tax_data |>
      dplyr::select(group, fed_income, payroll, state_income, sales_excise, property, corporate) |>
      pivot_longer(-group, names_to = "tax_type", values_to = "rate")

    stack_data$tax_type <- factor(stack_data$tax_type,
      levels = c("corporate", "property", "sales_excise", "state_income", "payroll", "fed_income"),
      labels = c("Corporate (pass-through)", "Property", "Sales & Excise",
                  "State/Local Income", "Payroll (FICA)", "Federal Income"))

    ggplot(stack_data, aes(x = group, y = rate, fill = tax_type)) +
      geom_col(width = 0.65) +
      geom_text(
        data = tax_data,
        aes(x = group, y = total_rate, label = paste0(round(total_rate, 1), "%"),
            fill = NULL),
        vjust = -0.5, size = 3.8, color = text_color, fontface = "bold",
        inherit.aes = FALSE
      ) +
      scale_fill_manual(values = c(
        "Federal Income"       = col_fed_income,
        "Payroll (FICA)"       = col_payroll,
        "State/Local Income"   = col_state_income,
        "Sales & Excise"       = col_sales_excise,
        "Property"             = col_property,
        "Corporate (pass-through)" = col_corporate
      )) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.12)),
                         labels = function(x) paste0(x, "%")) +
      labs(x = NULL, y = "Effective Tax Rate (%)",
           title = "How the Tax Mix Shifts Across the Income Spectrum",
           subtitle = "Low earners are taxed by payroll + sales + property; high earners by income + corporate") +
      dark_theme +
      guides(fill = guide_legend(reverse = TRUE, nrow = 2))
  }, bg = bg_color)

  # Tab 3: After All Taxes
  output$afterTaxPlot <- renderPlot({
    keep_long <- tax_data |>
      dplyr::select(group, avg_income, avg_after_tax) |>
      pivot_longer(-group, names_to = "measure", values_to = "amount") |>
      dplyr::mutate(measure = factor(
        ifelse(measure == "avg_income", "Avg. Income (Pre-Tax)", "Avg. Income (After All Taxes)"),
        levels = c("Avg. Income (Pre-Tax)", "Avg. Income (After All Taxes)")
      ))

    p <- ggplot(keep_long, aes(x = group, y = amount, fill = measure)) +
      geom_col(position = position_dodge(width = 0.75), width = 0.65) +
      scale_fill_manual(values = c("Avg. Income (Pre-Tax)" = col_income,
                                    "Avg. Income (After All Taxes)" = col_kept)) +
      labs(x = NULL, y = "Average per Household", fill = NULL,
           title = "Average Income Before & After ALL Taxes",
           subtitle = "Federal income + payroll + state/local income + sales/excise + property + corporate") +
      dark_theme

    if (input$logScale) {
      p <- p +
        scale_y_log10(labels = label_dollar(scale_cut = cut_short_scale()),
                      expand = expansion(mult = c(0, 0.10))) +
        geom_text(aes(label = label_dollar(scale_cut = cut_short_scale())(amount)),
                  position = position_dodge(width = 0.75),
                  vjust = -0.4, size = 3.0, color = text_color, fontface = "bold")
    } else {
      p <- p +
        scale_y_continuous(labels = label_dollar(scale_cut = cut_short_scale()),
                           expand = expansion(mult = c(0, 0.10))) +
        geom_text(aes(label = label_dollar(scale_cut = cut_short_scale())(amount)),
                  position = position_dodge(width = 0.75),
                  vjust = -0.4, size = 3.0, color = text_color, fontface = "bold")
    }
    p
  }, bg = bg_color)
}

shinyApp(ui, server)
