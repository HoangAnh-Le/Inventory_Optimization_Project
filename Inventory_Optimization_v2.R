# ==============================================================================
# PROJECT : Inventory Optimization & Health Audit — Liquor Retail Dataset
# VERSION : 2.0  |  Portfolio Edition
# AUTHOR  : [Your Name]
# CONTACT : [LinkedIn / GitHub URL]
# FRAMEWORK: ABC Segmentation + Continuous Review (s, Q) + Demand Forecasting
# PURPOSE : Demonstrate supply-chain analytics competency for roles in
#           precision manufacturing & logistics (e.g. Diehl, DHL, Fonterra)
# ==============================================================================
# KEY IMPROVEMENTS OVER v1
#   1. Modular helper functions  — reusable, testable, professional
#   2. Demand forecasting        — Simple Exponential Smoothing per Class A brand
#   3. Cost sensitivity analysis — how does EOQ change with holding-cost shifts?
#   4. Enhanced ggplot2 visuals  — publication-ready corporate theme
#   5. Plotly interactivity      — hover, zoom, filter in the HTML dashboard
#   6. KPI summary table         — C-suite-ready single-page scorecard
#   7. Full inline documentation — explains the *why*, not just the *what*
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. LIBRARIES
# ------------------------------------------------------------------------------
library(readr)        # Fast CSV ingestion
library(dplyr)        # Tidyverse data wrangling
library(tidyr)        # Pivoting / reshaping
library(lubridate)    # Date parsing and floor_date()
library(psych)        # describe() — quick distributional stats
library(ABCanalysis)  # Algorithmic Pareto segmentation
library(ggplot2)      # Grammar-of-graphics visualisation
library(plotly)       # Interactive charts (used in flexdashboard)
library(DT)           # Interactive HTML tables (used in flexdashboard)
library(scales)       # Dollar / comma formatting for axis labels


# ------------------------------------------------------------------------------
# 1. CORPORATE THEME  (apply to every ggplot — consistent brand look)
# ------------------------------------------------------------------------------
theme_supply_chain <- function() {
  theme_minimal(base_family = "sans") +
    theme(
      plot.title    = element_text(face = "bold", size = 14, colour = "#1B3A6B"),
      plot.subtitle = element_text(size = 10,  colour = "#555555"),
      axis.title    = element_text(size = 10,  colour = "#333333"),
      axis.text     = element_text(size = 9,   colour = "#444444"),
      panel.grid.major = element_line(colour = "#EEEEEE"),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      plot.caption  = element_text(size = 7, colour = "#999999", hjust = 1)
    )
}


# ------------------------------------------------------------------------------
# 2. DATA INGESTION
# ------------------------------------------------------------------------------
# NOTE: All five datasets were pre-audited in Excel.
#   - BegInv  : 206,529 rows — no missing values
#   - EndInv  : 224,489 rows — missing City values (non-critical, retained)
#   - Sales   : 1,048,576+ rows — date/numeric columns converted
#   - Purchases: 4,194,304 rows — date/numeric columns converted
#   - PriceDec: 12,261 rows — Brand 4202 has 1 missing record (flagged below)

sales   <- read_csv("SalesFINAL12312016.csv")
end_inv <- read_csv("EndInvFINAL12312016.csv")
beg_inv <- read_csv("BegInvFINAL12312016.csv")

# Fix date column
sales <- sales %>%
  mutate(SalesDate = as.Date(SalesDate, format = "%m/%d/%Y"))


# ------------------------------------------------------------------------------
# 3. HELPER FUNCTIONS
# ------------------------------------------------------------------------------

#' Assign ABC categories from an ABCanalysis result and a revenue vector
#' @param revenue_vec Numeric vector of revenue values (same order as data)
#' @return Character vector: "A", "B", or "C"
assign_abc <- function(revenue_vec) {
  result <- ABCanalysis(revenue_vec, PlotIt = FALSE)
  category <- rep("C", length(revenue_vec))
  category[result$Aind] <- "A"
  category[result$Bind] <- "B"
  category
}

#' Calculate EOQ (Economic Order Quantity)
#' @param d  Mean daily demand (units/day)
#' @param K  Fixed ordering cost per order ($)
#' @param h  Daily holding cost per unit ($/unit/day)
calc_eoq <- function(d, K, h) ceiling(sqrt((2 * d * K) / h))

#' Calculate Safety Stock using the square-root-of-time rule
#' @param Z     Service-level z-score (1.645 = 95%)
#' @param sigma Daily demand standard deviation
#' @param L     Lead time in days
calc_safety_stock <- function(Z, sigma, L) ceiling(Z * sigma * sqrt(L))

#' Calculate Reorder Point
#' @param d  Mean daily demand
#' @param L  Lead time in days
#' @param ss Safety stock
calc_reorder_point <- function(d, L, ss) ceiling((d * L) + ss)

#' Label inventory health status
#' @param actual  Actual units on hand
#' @param s       Reorder point
#' @param q       Order quantity
label_health <- function(actual, s, q) {
  dplyr::case_when(
    actual < s           ~ "URGENT: Stockout Risk",
    actual > (s + q)     ~ "Warning: Overstocked",
    TRUE                 ~ "Healthy"
  )
}

#' Simple Exponential Smoothing — returns smoothed demand forecast
#' @param x     Numeric vector of historical daily demand
#' @param alpha Smoothing parameter (0 < alpha < 1); higher = more reactive
#' @return Named list: fitted values + one-step-ahead forecast
simple_exp_smooth <- function(x, alpha = 0.3) {
  n      <- length(x)
  fitted <- numeric(n)
  fitted[1] <- x[1]
  for (i in 2:n) fitted[i] <- alpha * x[i - 1] + (1 - alpha) * fitted[i - 1]
  forecast_next <- alpha * x[n] + (1 - alpha) * fitted[n]
  list(fitted = fitted, forecast = forecast_next)
}


# ------------------------------------------------------------------------------
# 4. ABC SEGMENTATION
# ------------------------------------------------------------------------------
abc_prep <- sales %>%
  group_by(Brand, Description) %>%
  summarise(Total_Sales = sum(SalesDollars), .groups = "drop") %>%
  arrange(desc(Total_Sales)) %>%
  mutate(Category = assign_abc(Total_Sales))

cat("\n=== ABC Distribution ===\n")
print(table(abc_prep$Category))
# Expected: A ~ 20% of SKUs, ~80% of revenue (Pareto principle)


# ------------------------------------------------------------------------------
# 5. INVENTORY TURNOVER & DEAD-CAPITAL DETECTION
# ------------------------------------------------------------------------------
inventory_health <- end_inv %>%
  inner_join(abc_prep %>% select(Brand, Category), by = "Brand") %>%
  mutate(Total_Value_On_Hand = onHand * Price)

health_summary <- inventory_health %>%
  group_by(Category) %>%
  summarise(
    Unique_SKUs      = n(),
    Total_Units      = sum(onHand),
    Total_Investment = sum(Total_Value_On_Hand),
    .groups          = "drop"
  )

sales_by_category <- abc_prep %>%
  group_by(Category) %>%
  summarise(Total_Category_Sales = sum(Total_Sales), .groups = "drop")

turnover_analysis <- health_summary %>%
  left_join(sales_by_category, by = "Category") %>%
  mutate(
    Turnover_Ratio    = Total_Category_Sales / Total_Investment,
    # Flag ratio < 1 as dead capital: money cycles slower than once per period
    Dead_Capital_Flag = Turnover_Ratio < 1
  )

cat("\n=== Turnover Analysis ===\n")
print(turnover_analysis)


# ------------------------------------------------------------------------------
# 6. CONTINUOUS REVIEW (s, Q) — CLASS A ONLY
# ------------------------------------------------------------------------------
# Parameters:
#   L = 7  days   — standard supplier lead time assumption
#   K = $50       — fixed cost per purchase order
#   Z = 1.645     — 95th-percentile z-score (service level target)
#   h = price-based daily holding cost (20% annual carrying rate / 365)

class_a_brands <- abc_prep %>% filter(Category == "A") %>% pull(Brand)
prices         <- beg_inv %>% select(Brand, Price) %>% distinct()

demand_stats <- sales %>%
  filter(Brand %in% class_a_brands) %>%
  group_by(Brand, SalesDate) %>%
  summarise(Daily_Qty = sum(SalesQuantity), .groups = "drop") %>%
  group_by(Brand) %>%
  summarise(
    d     = mean(Daily_Qty),
    sigma = sd(Daily_Qty),
    .groups = "drop"
  ) %>%
  mutate(sigma = ifelse(is.na(sigma), 0, sigma))

policy <- demand_stats %>%
  left_join(prices, by = "Brand") %>%
  mutate(
    L = 7, K = 50, Z = 1.645,
    h = (Price * 0.20) / 365,
    Order_Quantity_Q = calc_eoq(d, K, h),
    Safety_Stock     = calc_safety_stock(Z, sigma, L),
    Reorder_Point_s  = calc_reorder_point(d, L, Safety_Stock)
  )


# ------------------------------------------------------------------------------
# 7. DEMAND FORECASTING (Simple Exponential Smoothing — per Class A brand)
# ------------------------------------------------------------------------------
# Why SES? With only Jan–Feb data, complex models (ARIMA, Prophet) are
# over-parameterised. SES is robust with small samples and mimics the
# intuition of "more recent sales matter more."

daily_demand_wide <- sales %>%
  filter(Brand %in% class_a_brands) %>%
  group_by(Brand, SalesDate) %>%
  summarise(Daily_Qty = sum(SalesQuantity), .groups = "drop")

forecasts <- daily_demand_wide %>%
  group_by(Brand) %>%
  arrange(SalesDate) %>%
  summarise(
    SES_Forecast_NextDay = simple_exp_smooth(Daily_Qty, alpha = 0.3)$forecast,
    .groups = "drop"
  )

policy <- policy %>% left_join(forecasts, by = "Brand")

cat("\n=== Policy Table (first 6 rows) ===\n")
print(head(policy))


# ------------------------------------------------------------------------------
# 8. COST SENSITIVITY ANALYSIS
# ------------------------------------------------------------------------------
# Managerial insight: "What happens to our order quantity if holding costs
# rise 10% or 20%?" — common scenario in inflationary environments.

sensitivity <- policy %>%
  select(Brand, d, K, h, Order_Quantity_Q) %>%
  mutate(
    EOQ_hold_plus10pct  = calc_eoq(d, K, h * 1.10),
    EOQ_hold_plus20pct  = calc_eoq(d, K, h * 1.20),
    EOQ_hold_minus10pct = calc_eoq(d, K, h * 0.90),
    Delta_plus10        = EOQ_hold_plus10pct  - Order_Quantity_Q,
    Delta_plus20        = EOQ_hold_plus20pct  - Order_Quantity_Q,
    Delta_minus10       = EOQ_hold_minus10pct - Order_Quantity_Q
  )

cat("\n=== EOQ Sensitivity to Holding Cost (first 6 rows) ===\n")
print(head(sensitivity %>% select(Brand, Order_Quantity_Q,
                                   EOQ_hold_plus10pct, EOQ_hold_plus20pct,
                                   Delta_plus10, Delta_plus20)))


# ------------------------------------------------------------------------------
# 9. GAP ANALYSIS — HEALTH AUDIT
# ------------------------------------------------------------------------------
actual_stock <- end_inv %>%
  group_by(Brand) %>%
  summarise(Actual_onHand = sum(onHand), .groups = "drop")

gap_analysis <- policy %>%
  left_join(actual_stock, by = "Brand") %>%
  mutate(
    Actual_onHand = ifelse(is.na(Actual_onHand), 0, Actual_onHand),
    Status        = label_health(Actual_onHand, Reorder_Point_s, Order_Quantity_Q),
    Stock_Gap     = Actual_onHand - Reorder_Point_s   # negative = deficit
  )


# ------------------------------------------------------------------------------
# 10. KPI SUMMARY SCORECARD
# ------------------------------------------------------------------------------
kpi_summary <- tibble(
  KPI   = c("Total Class A Brands Audited",
            "Healthy",
            "URGENT: Stockout Risk",
            "Warning: Overstocked",
            "Total Class A Investment ($)",
            "Avg Inventory Turnover — Class A"),
  Value = c(
    nrow(gap_analysis),
    sum(gap_analysis$Status == "Healthy"),
    sum(gap_analysis$Status == "URGENT: Stockout Risk"),
    sum(gap_analysis$Status == "Warning: Overstocked"),
    round(sum(gap_analysis$Actual_onHand * gap_analysis$Price, na.rm = TRUE), 0),
    round(mean(turnover_analysis$Turnover_Ratio[turnover_analysis$Category == "A"],
               na.rm = TRUE), 2)
  )
)

cat("\n=== KPI SCORECARD ===\n")
print(kpi_summary)


# ------------------------------------------------------------------------------
# 11. VISUALISATIONS
# ------------------------------------------------------------------------------

## 11a. ABC Revenue Distribution (Pareto bar)
p_abc <- abc_prep %>%
  group_by(Category) %>%
  summarise(Revenue = sum(Total_Sales), SKUs = n(), .groups = "drop") %>%
  mutate(Revenue_Share = Revenue / sum(Revenue)) %>%
  ggplot(aes(x = Category, y = Revenue_Share, fill = Category)) +
  geom_col(colour = "white", width = 0.6) +
  geom_text(aes(label = scales::percent(Revenue_Share, accuracy = 1)),
            vjust = -0.5, fontface = "bold", size = 4) +
  scale_y_continuous(labels = scales::percent_format()) +
  scale_fill_manual(values = c("A" = "#1B3A6B", "B" = "#2E75B6", "C" = "#A8C8E8")) +
  labs(title = "ABC Segmentation — Revenue Share by Class",
       subtitle = "Class A (Vital Few) drives the majority of turnover",
       x = "ABC Class", y = "% of Total Revenue",
       caption = "Source: SalesFINAL12312016.csv") +
  theme_supply_chain() +
  theme(legend.position = "none")

## 11b. Inventory Turnover by Category
p_turnover <- turnover_analysis %>%
  ggplot(aes(x = reorder(Category, -Turnover_Ratio),
             y = Turnover_Ratio, fill = Category)) +
  geom_col(colour = "white", width = 0.6) +
  geom_hline(yintercept = 1, linetype = "dashed",
             colour = "#C0392B", linewidth = 0.8) +
  annotate("text", x = 0.6, y = 1.05, label = "Dead Capital threshold",
           colour = "#C0392B", size = 3, hjust = 0) +
  scale_fill_manual(values = c("A" = "#1B3A6B", "B" = "#2E75B6", "C" = "#A8C8E8")) +
  scale_y_continuous(labels = scales::number_format(accuracy = 0.1)) +
  labs(title = "Inventory Velocity (Turnover Ratio) by Class",
       subtitle = "Ratio < 1 signals capital trapped in slow-moving stock",
       x = "ABC Class", y = "Turnover Ratio (Sales / Investment)",
       caption = "Source: SalesFINAL12312016.csv + EndInvFINAL12312016.csv") +
  theme_supply_chain() +
  theme(legend.position = "none")

## 11c. Health Audit Status (traffic-light palette)
STATUS_COLOURS <- c(
  "Healthy"                = "#27AE60",
  "URGENT: Stockout Risk"  = "#C0392B",
  "Warning: Overstocked"   = "#F39C12"
)

p_health <- gap_analysis %>%
  count(Status) %>%
  ggplot(aes(x = reorder(Status, n), y = n, fill = Status)) +
  geom_col(colour = "white", width = 0.65) +
  geom_text(aes(label = n), hjust = -0.3, fontface = "bold", size = 4.5) +
  coord_flip() +
  scale_fill_manual(values = STATUS_COLOURS) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Inventory Health Audit — Class A Portfolio",
       subtitle = "Reorder Point (s) vs. Observed Ending Stock (Dec 31)",
       x = NULL, y = "Number of Brands",
       caption = "Source: EndInvFINAL12312016.csv") +
  theme_supply_chain() +
  theme(legend.position = "none")

## 11d. Stock Gap Distribution (how far are brands from ideal?)
p_gap <- gap_analysis %>%
  ggplot(aes(x = Stock_Gap, fill = Status)) +
  geom_histogram(bins = 40, colour = "white", alpha = 0.85) +
  geom_vline(xintercept = 0, linetype = "dashed",
             colour = "#333333", linewidth = 0.8) +
  scale_fill_manual(values = STATUS_COLOURS) +
  scale_x_continuous(labels = scales::comma) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Stock Gap Distribution — Class A Brands",
       subtitle = "Negative gap = below reorder point; positive = above optimal ceiling",
       x = "Stock Gap (Actual - Reorder Point, units)",
       y = "Count of Brands",
       fill = "Status",
       caption = "Source: EndInvFINAL12312016.csv") +
  theme_supply_chain()

## 11e. Cost Sensitivity: EOQ vs Holding Cost Scenario
p_sensitivity <- sensitivity %>%
  select(Brand, `Baseline` = Order_Quantity_Q,
         `h +10%` = EOQ_hold_plus10pct,
         `h +20%` = EOQ_hold_plus20pct) %>%
  pivot_longer(-Brand, names_to = "Scenario", values_to = "EOQ") %>%
  ggplot(aes(x = Scenario, y = EOQ, colour = Scenario, group = Brand)) +
  geom_line(alpha = 0.25, linewidth = 0.6) +
  geom_boxplot(aes(group = Scenario), alpha = 0.5, outlier.size = 1) +
  scale_colour_manual(values = c("Baseline" = "#1B3A6B",
                                  "h +10%"   = "#F39C12",
                                  "h +20%"   = "#C0392B")) +
  labs(title = "EOQ Sensitivity to Holding Cost Increases",
       subtitle = "Shows how order quantities contract under inflationary cost pressures",
       x = "Scenario", y = "Economic Order Quantity (units)",
       caption = "Assumption: K=$50, Z=1.645, L=7 days") +
  theme_supply_chain() +
  theme(legend.position = "none")

# Print all charts
print(p_abc)
print(p_turnover)
print(p_health)
print(p_gap)
print(p_sensitivity)


# ------------------------------------------------------------------------------
# 12. EXPORT
# ------------------------------------------------------------------------------
write_csv(gap_analysis,  "Final_Inventory_Audit_Results_v2.csv")
write_csv(kpi_summary,   "KPI_Scorecard.csv")
write_csv(sensitivity,   "EOQ_Sensitivity_Analysis.csv")

cat("\n=== Export complete. Files written to working directory. ===\n")
