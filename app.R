library(shiny)
library(ggplot2)
library(tidyr)
library(scales)

# =============================================================================
# Income vs. Federal Income Taxes Paid — The Full Picture
# Tax Year 2022 | Source: Tax Foundation (2025 Update) / IRS Statistics of Income
# =============================================================================
#
# Cumulative data (Tax Foundation / IRS SOI, Tax Year 2022):
#   Top 0.1%:   AGI Share = 10.6%,  Tax Share = 19.5%
#   Top 1%:     AGI Share = 22.4%,  Tax Share = 40.4%
#   Top 5%:     AGI Share = 38.3%,  Tax Share = 61.0%
#   Top 10%:    AGI Share = 48.9%,  Tax Share = 72.0%
#   Top 25%:    AGI Share = 68.8%,  Tax Share = 87.2%
#   Top 50%:    AGI Share = 88.5%,  Tax Share = 97.0%
#   Bottom 50%: AGI Share = 11.5%,  Tax Share =  3.0%
#
# Totals: 153.8M returns, $14.8T total AGI, $2.1T total federal income tax
# =============================================================================

group_levels <- c("Top 0.1%", "Top 0.1\u20131%", "Top 1\u20135%",
                   "Top 5\u201310%", "Top 10\u201325%", "Top 25\u201350%", "Bottom 50%")

# Number of returns per non-overlapping group
total_returns <- 153800000
n_returns <- c(
  153800,                    # Top 0.1%
  1538000 - 153800,         # Top 0.1-1%  (1,384,200)
  7690000 - 1538000,        # Top 1-5%    (6,152,000)
  15380000 - 7690000,       # Top 5-10%   (7,690,000)
  38450000 - 15380000,      # Top 10-25%  (23,070,000)
  76900000 - 38450000,      # Top 25-50%  (38,450,000)
  76900000                   # Bottom 50%
)

total_agi <- 14.8e12
total_tax <- 2.1e12

tax_data <- data.frame(
  group        = factor(group_levels, levels = group_levels),
  income_share = c(10.6, 11.8, 15.9, 10.6, 19.9, 19.7, 11.5),
  tax_share    = c(19.5, 20.9, 20.6, 11.0, 15.2,  9.8,  3.0),
  n_returns    = n_returns
)

# Derived columns
tax_data$avg_income    <- (tax_data$income_share / 100 * total_agi) / tax_data$n_returns
tax_data$avg_tax       <- (tax_data$tax_share / 100 * total_tax) / tax_data$n_returns
tax_data$eff_rate      <- tax_data$avg_tax / tax_data$avg_income * 100
tax_data$avg_after_tax <- tax_data$avg_income - tax_data$avg_tax

# ---- Theme colors ----
bg_color      <- "#0d1b2a"
panel_color   <- "#1b2838"
text_color    <- "#e0e1dd"
grid_color    <- "#2a3a4a"
muted_color   <- "#778da9"
income_color  <- "#4cc9f0"
tax_color     <- "#f77f00"
kept_color    <- "#06d6a0"
rate_color    <- "#ef476f"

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
    legend.text = element_text(color = text_color, size = 11),
    legend.key  = element_rect(fill = bg_color, color = NA),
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
  ", bg_color, text_color, text_color, panel_color, panel_color, text_color)))),

  h2("Income vs. Federal Income Taxes", style = sprintf("color:%s; font-weight:700; margin-bottom:2px;", text_color)),
  div(style = sprintf("color:%s; font-size:14px; margin-bottom:16px;", muted_color),
      "The full picture \u2014 Tax Year 2022"),

  tabsetPanel(
    id = "tabs", type = "tabs",

    # --- Tab 1: Share of pie ---
    tabPanel("Share of the Pie",
      div(class = "callout",
        HTML("The richest 0.1% pay <b>19.5%</b> of all federal income taxes \u2014 ",
             "but they also take home <b>10.6%</b> of all income. ",
             "This chart shows each group's slice of the national total.")),
      plotOutput("sharePlot", height = "480px")
    ),

    # --- Tab 2: Effective tax rate ---
    tabPanel("Effective Tax Rate",
      div(class = "callout",
        HTML("What share of their <i>own</i> income does each group actually hand over? ",
             "The system is progressive, but the gap between top and bottom is narrower than ",
             "the 'share of taxes' chart suggests.")),
      plotOutput("ratePlot", height = "480px")
    ),

    # --- Tab 3: What they keep ---
    tabPanel("What They Keep",
      div(class = "callout",
        HTML("This is the chart that matters. Average income <i>before</i> tax (blue) vs. ",
             "what they <i>keep</i> after federal income tax (green). ",
             "The top 0.1% keeps <b>~$7.5M</b> per household. ",
             "The bottom 50% keeps <b>~$21K</b>. ",
             "Paying 'more taxes' still leaves an enormous gap.")),
      plotOutput("keepPlot", height = "480px"),
      div(style = "text-align:center; margin-top: 8px;",
        checkboxInput("logScale", "Use log scale (easier to see smaller groups)", value = FALSE,
                      width = "400px"))
    ),

    # --- Tab 4: The ratio ---
    tabPanel("After-Tax Multiple",
      div(class = "callout",
        HTML("How many times more after-tax income does each group keep ",
             "compared to the bottom 50%? Even after taxes, the top 0.1% takes home ",
             "<b>~350x</b> what the bottom half does.")),
      plotOutput("multiplePlot", height = "480px")
    )
  ),

  div(class = "source-note",
    "Source: Tax Foundation (2025 Update) \u2022 IRS Statistics of Income, Tax Year 2022",
    br(),
    "Total: 153.8M returns \u2022 $14.8T AGI \u2022 $2.1T federal income tax collected",
    br(),
    "IRS does not publish a 20% breakpoint; 25% is used. Ranges computed by subtraction from cumulative figures."
  )
)

# ---- Server ----
server <- function(input, output) {

  # Tab 1: Share of income vs share of taxes
  output$sharePlot <- renderPlot({
    share_long <- tax_data |>
      dplyr::select(group, income_share, tax_share) |>
      pivot_longer(-group, names_to = "measure", values_to = "pct") |>
      dplyr::mutate(measure = factor(
        ifelse(measure == "income_share", "Share of Income (AGI)", "Share of Federal Income Taxes"),
        levels = c("Share of Income (AGI)", "Share of Federal Income Taxes")
      ))

    ggplot(share_long, aes(x = group, y = pct, fill = measure)) +
      geom_col(position = position_dodge(width = 0.75), width = 0.65) +
      geom_text(aes(label = paste0(pct, "%")),
                position = position_dodge(width = 0.75),
                vjust = -0.5, size = 3.8, color = text_color, fontface = "bold") +
      scale_fill_manual(values = c("Share of Income (AGI)" = income_color,
                                    "Share of Federal Income Taxes" = tax_color)) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.12)),
                         labels = function(x) paste0(x, "%")) +
      labs(x = NULL, y = NULL, fill = NULL,
           title = "Share of National Income vs. Share of Taxes Paid") +
      dark_theme
  }, bg = bg_color)

  # Tab 2: Effective tax rate
  output$ratePlot <- renderPlot({
    ggplot(tax_data, aes(x = group, y = eff_rate)) +
      geom_col(fill = rate_color, width = 0.6) +
      geom_text(aes(label = paste0(round(eff_rate, 1), "%")),
                vjust = -0.5, size = 4.2, color = text_color, fontface = "bold") +
      geom_hline(yintercept = total_tax / total_agi * 100,
                 linetype = "dashed", color = muted_color, linewidth = 0.5) +
      annotate("text", x = 6.5, y = total_tax / total_agi * 100 + 1,
               label = paste0("National avg: ", round(total_tax / total_agi * 100, 1), "%"),
               color = muted_color, size = 3.5) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15)),
                         labels = function(x) paste0(x, "%")) +
      labs(x = NULL, y = "Effective Federal Income Tax Rate",
           title = "What % of Their Own Income Does Each Group Pay?") +
      dark_theme
  }, bg = bg_color)

  # Tab 3: What they keep
  output$keepPlot <- renderPlot({
    keep_long <- tax_data |>
      dplyr::select(group, avg_income, avg_after_tax) |>
      pivot_longer(-group, names_to = "measure", values_to = "amount") |>
      dplyr::mutate(measure = factor(
        ifelse(measure == "avg_income", "Avg. Income (Pre-Tax)", "Avg. Income (After Tax)"),
        levels = c("Avg. Income (Pre-Tax)", "Avg. Income (After Tax)")
      ))

    p <- ggplot(keep_long, aes(x = group, y = amount, fill = measure)) +
      geom_col(position = position_dodge(width = 0.75), width = 0.65) +
      scale_fill_manual(values = c("Avg. Income (Pre-Tax)" = income_color,
                                    "Avg. Income (After Tax)" = kept_color)) +
      labs(x = NULL, y = "Average per Return", fill = NULL,
           title = "Average Income Before & After Federal Income Tax") +
      dark_theme

    if (input$logScale) {
      p <- p +
        scale_y_log10(labels = label_dollar(scale_cut = cut_short_scale()),
                      expand = expansion(mult = c(0, 0.08))) +
        geom_text(aes(label = label_dollar(scale_cut = cut_short_scale())(amount)),
                  position = position_dodge(width = 0.75),
                  vjust = -0.4, size = 3.2, color = text_color, fontface = "bold")
    } else {
      p <- p +
        scale_y_continuous(labels = label_dollar(scale_cut = cut_short_scale()),
                           expand = expansion(mult = c(0, 0.08))) +
        geom_text(aes(label = label_dollar(scale_cut = cut_short_scale())(amount)),
                  position = position_dodge(width = 0.75),
                  vjust = -0.4, size = 3.2, color = text_color, fontface = "bold")
    }
    p
  }, bg = bg_color)

  # Tab 4: After-tax multiple vs bottom 50%
  output$multiplePlot <- renderPlot({
    bottom_50_after <- tax_data$avg_after_tax[tax_data$group == "Bottom 50%"]
    mult_data <- tax_data |>
      dplyr::mutate(multiple = avg_after_tax / bottom_50_after)

    ggplot(mult_data, aes(x = group, y = multiple)) +
      geom_col(fill = kept_color, width = 0.6) +
      geom_text(aes(label = paste0(round(multiple, 0), "x")),
                vjust = -0.4, size = 4.2, color = text_color, fontface = "bold") +
      geom_hline(yintercept = 1, linetype = "solid", color = muted_color, linewidth = 0.4) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.12)),
                         labels = function(x) paste0(x, "x")) +
      labs(x = NULL, y = "Multiple of Bottom 50% After-Tax Income",
           title = "After-Tax Income: How Many Times More Than the Bottom 50%?",
           subtitle = "Even after paying 'the most taxes,' the top 0.1% keeps ~350x more") +
      dark_theme
  }, bg = bg_color)
}

shinyApp(ui, server)
