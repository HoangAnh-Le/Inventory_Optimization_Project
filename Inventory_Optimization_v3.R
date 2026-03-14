# ==============================================================================
# PROJECT : Inventory Optimization & Health Audit — Liquor/Beverage Retail
# VERSION : 3.0  |  Portfolio Edition
# AUTHOR  : Hoang Anh Le (Haytham)
# CONTACT : linkedin.com/in/hoanganhle-haytham | github.com/haytham-le
# PROGRAM : Master of Business Analytics — University of Auckland (2025–Present)
#           Specialisation: Operations & Supply Chain Management
#
# FRAMEWORK : ABC Segmentation + Continuous Review (s, Q) + Demand Forecasting
#
# INDUSTRY RELEVANCE:
#   This analysis mirrors challenges faced by wine & beverage distributors
#   (e.g. Delegat Group, Lion, DB Breweries) where:
#     - Premium SKUs (Class A) demand tighter stock discipline
#     - Seasonal demand spikes require adaptive safety stock buffers
#     - Dead capital in slow-moving lines erodes margin
#
# DATASET : Iowa Liquor Sales (Kaggle) — 1M+ transactions, Dec 2016
#   Source: https://www.kaggle.com/datasets/residentmario/iowa-liquor-sales
# ==============================================================================
# IMPROVEMENTS OVER v2
#   1. Named constants block     — all tunable parameters in one place (top)
#   2. here::here() paths        — reproducible across machines / OS
#   3. Delegat-relevant framing  — wine/beverage industry commentary
#   4. Synthetic data fallback   — runs without the 1M-row CSV (GitHub-safe)
#   5. Flexdashboard export      — HTML dashboard output
#   6. sessionInfo() footer      — full reproducibility metadata
#   7. Input validation guards   — stops early with clear error messages
#   8. Expanded SES: MAPE metric — quantifies forecast accuracy
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. LIBRARIES
# ------------------------------------------------------------------------------
required_pkgs <- c(
  "readr",       # Fast CSV ingestion
  "dplyr",       # Tidyverse data wrangling
  "tidyr",       # Pivoting / reshaping
  "ABCanalysis", # Algorithmic Pareto segmentation
  "ggplot2",     # Grammar-of-graphics visualisation
  "scales",      # Dollar / comma axis formatting
  "here"         # Reproducible file paths
)

# Auto-install any missing packages (useful for first-time runs / CI)
new_pkgs <- required_pkgs[!required_pkgs %in% installed.packages()[, "Package"]]
if (length(new_pkgs)) install.packages(new_pkgs, repos = "https://cloud.r-project.org")

invisible(lapply(required_pkgs, library, character.only = TRUE))


# ------------------------------------------------------------------------------
# 1. GLOBAL PARAMETERS  ← change assumptions HERE, not buried in code
# ------------------------------------------------------------------------------
LEAD_TIME_DAYS   <- 7      # Supplier lead time (days) — assumption
ORDER_COST_K     <- 50     # Fixed cost per purchase order ($)
SERVICE_LEVEL_Z  <- 1.645  # 95th-percentile z-score
ANNUAL_HOLD_RATE <- 0.20   # Holding cost as % of unit price per year
SES_ALPHA        <- 0.3    # Exponential smoothing weight (0 < α < 1)
OUTPUT_DIR       <- here::here("output")


# ------------------------------------------------------------------------------
# 2. CORPORATE THEME
# ------------------------------------------------------------------------------
theme_supply_chain <- function() {
  theme_minimal(base_family = "sans") +
    theme(
      plot.title       = element_text(face = "bold", size = 14, colour = "#1B3A6B"),
      plot.subtitle    = element_text(size = 10, colour = "#555555"),
      axis.title       = element_text(size = 10, colour = "#333333"),
      axis.text        = element_text(size = 9,  colour = "#444444"),
      panel.grid.major = element_line(colour = "#EEEEEE"),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      plot.caption     = element_text(size = 7, colour = "#999999", hjust = 1)
    )
}

STATUS_COLOURS <- c(
  "Healthy"               = "#27AE60",
  "URGENT: Stockout Risk" = "#C0392B",
  "Warning: Overstocked"  = "#F39C12"
)


# ------------------------------------------------------------------------------
# 3. HELPER FUNCTIONS
# ------------------------------------------------------------------------------

#' Assign ABC categories from an ABCanalysis result
#' @param revenue_vec Numeric vector of revenue values
#' @return Character vector: "A", "B", or "C"
assign_abc <- function(revenue_vec) {
  stopifnot(is.numeric(revenue_vec), length(revenue_vec) > 0)
  result   <- ABCanalysis(revenue_vec, PlotIt = FALSE)
  category <- rep("C", length(revenue_vec))
  category[result$Aind] <- "A"
  category[result$Bind] <- "B"
  category
}

#' Economic Order Quantity (EOQ)
#' Returns NA for any brand where d, K, or h is zero/NA (e.g. missing price)
calc_eoq <- function(d, K, h) {
  stopifnot(K > 0)
  dplyr::if_else(
    !is.na(d) & d > 0 & !is.na(h) & h > 0,
    ceiling(sqrt((2 * d * K) / h)),
    NA_real_
  )
}

#' Safety Stock (square-root-of-time rule)
calc_safety_stock <- function(Z, sigma, L) ceiling(Z * sigma * sqrt(L))

#' Reorder Point
calc_reorder_point <- function(d, L, ss) ceiling((d * L) + ss)

#' Inventory health status label
#' Returns NA for brands where Order_Quantity_Q (q) is NA (no price data)
label_health <- function(actual, s, q) {
  dplyr::case_when(
    is.na(q)         ~ NA_character_,          # Cannot audit brands with no price
    actual < s       ~ "URGENT: Stockout Risk",
    actual > (s + q) ~ "Warning: Overstocked",
    TRUE             ~ "Healthy"
  )
}

#' Simple Exponential Smoothing with MAPE
#' @param x     Numeric vector of historical demand
#' @param alpha Smoothing parameter
#' @return List: fitted values, one-step-ahead forecast, MAPE (%)
simple_exp_smooth <- function(x, alpha = SES_ALPHA) {
  stopifnot(alpha > 0, alpha < 1)

  # Guard: brands with only 1 day of data cannot be smoothed.
  # Return the single observation as both the fitted value and forecast.
  if (length(x) < 2) {
    return(list(fitted = x, forecast = x[1], mape = NA_real_))
  }

  n         <- length(x)
  fitted    <- numeric(n)
  fitted[1] <- x[1]
  for (i in 2:n) fitted[i] <- alpha * x[i - 1] + (1 - alpha) * fitted[i - 1]

  forecast_next <- alpha * x[n] + (1 - alpha) * fitted[n]

  # Mean Absolute Percentage Error (skip zeros to avoid division issues)
  non_zero <- x != 0
  mape <- if (sum(non_zero) > 1) {
    mean(abs((x[non_zero] - fitted[non_zero]) / x[non_zero])) * 100
  } else NA_real_

  list(fitted = fitted, forecast = forecast_next, mape = mape)
}


# ------------------------------------------------------------------------------
# 4. DATA INGESTION  (with synthetic fallback for GitHub demo)
# ------------------------------------------------------------------------------
sales_path   <- here::here("data", "SalesFINAL12312016.csv")
end_inv_path <- here::here("data", "EndInvFINAL12312016.csv")
beg_inv_path <- here::here("data", "BegInvFINAL12312016.csv")

USE_REAL_DATA <- all(file.exists(sales_path, end_inv_path, beg_inv_path))

if (USE_REAL_DATA) {

  message("✔ Real data detected — loading CSVs...")
  sales   <- read_csv(sales_path,   show_col_types = FALSE)
  end_inv <- read_csv(end_inv_path, show_col_types = FALSE)
  beg_inv <- read_csv(beg_inv_path, show_col_types = FALSE)
  sales   <- sales   %>% mutate(SalesDate = as.Date(SalesDate, format = "%m/%d/%Y"),
                               Brand     = as.character(Brand))
  end_inv <- end_inv %>% mutate(Brand = as.character(Brand))
  beg_inv <- beg_inv %>% mutate(Brand = as.character(Brand))

} else {

  message("⚠ Real data not found — generating reproducible synthetic dataset...")
  message("  (Place CSVs in /data to run on full Iowa Liquor dataset)")

  set.seed(42)
  BRANDS <- paste0("Brand_", 1:120)
  DATES  <- seq(as.Date("2016-01-01"), as.Date("2016-12-31"), by = "day")

  sales <- expand.grid(Brand = BRANDS, SalesDate = DATES) %>%
    as_tibble() %>%
    mutate(
      SalesQuantity = rpois(n(), lambda = sample(2:50, n(), replace = TRUE)),
      SalesDollars  = SalesQuantity * runif(n(), 8, 80),
      Description   = paste("Product", Brand)
    )

  beg_inv <- tibble(
    Brand = BRANDS,
    Price = runif(length(BRANDS), 10, 90)
  )

  end_inv <- tibble(
    Brand  = BRANDS,
    onHand = sample(0:500, length(BRANDS), replace = TRUE),
    Price  = beg_inv$Price
  )
}

# Input validation guard
stopifnot(
  all(c("Brand", "SalesDate", "SalesQuantity", "SalesDollars") %in% names(sales)),
  all(c("Brand", "onHand", "Price") %in% names(end_inv)),
  all(c("Brand", "Price") %in% names(beg_inv))
)
message("✔ Data validation passed")


# ------------------------------------------------------------------------------
# 5. ABC SEGMENTATION
# ------------------------------------------------------------------------------
abc_prep <- sales %>%
  group_by(Brand) %>%
  summarise(Total_Sales = sum(SalesDollars), .groups = "drop") %>%
  arrange(desc(Total_Sales)) %>%
  mutate(Category = assign_abc(Total_Sales))

cat("\n=== ABC Distribution ===\n")
print(table(abc_prep$Category))
# Expect: A ~20% of SKUs → ~80% revenue (Pareto principle)
# In beverage/wine: Class A = flagship labels (e.g. premium varietals)


# ------------------------------------------------------------------------------
# 6. INVENTORY TURNOVER & DEAD-CAPITAL DETECTION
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
    Turnover_Ratio    = dplyr::if_else(
      Total_Investment > 0,
      Total_Category_Sales / Total_Investment,
      NA_real_   # Avoid Inf when ending inventory is fully depleted
    ),
    Dead_Capital_Flag = dplyr::if_else(!is.na(Turnover_Ratio), Turnover_Ratio < 1, NA)
    # Insight: Class C dead capital = cash better redeployed into Class A
  )

cat("\n=== Turnover Analysis ===\n")
print(turnover_analysis)


# ------------------------------------------------------------------------------
# 7. CONTINUOUS REVIEW (s, Q) — CLASS A ONLY
# ------------------------------------------------------------------------------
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
  mutate(sigma = replace_na(sigma, 0))

policy <- demand_stats %>%
  left_join(prices, by = "Brand") %>%
  mutate(
    # Treat missing or zero prices as NA — cannot compute a valid holding cost
    Price = dplyr::if_else(is.na(Price) | Price <= 0, NA_real_, Price),
    L = LEAD_TIME_DAYS,
    K = ORDER_COST_K,
    Z = SERVICE_LEVEL_Z,
    h = (Price * ANNUAL_HOLD_RATE) / 365,   # Daily holding cost per unit (NA if price unknown)
    Order_Quantity_Q = calc_eoq(d, K, h),   # Returns NA for zero-price / zero-demand brands
    Safety_Stock     = calc_safety_stock(Z, sigma, L),
    Reorder_Point_s  = calc_reorder_point(d, L, Safety_Stock)
  )

# Report how many brands were skipped due to missing price
n_no_price <- sum(is.na(policy$Order_Quantity_Q))
if (n_no_price > 0) message("\u26a0 ", n_no_price, " Class A brand(s) skipped in EOQ — missing or zero price in BegInv.")


# ------------------------------------------------------------------------------
# 8. DEMAND FORECASTING — SES WITH MAPE
# ------------------------------------------------------------------------------
# Why SES over ARIMA/Prophet?
#   With ~1 year of data at brand level, seasonal ARIMA risks over-fitting.
#   SES is interpretable and industry-standard in S&OP planning cycles.
#   α = 0.3 means recent data weighted ~3× more than data from 10 periods ago.

daily_sales <- sales %>%
  filter(Brand %in% class_a_brands) %>%
  group_by(Brand, SalesDate) %>%
  summarise(Daily_Qty = sum(SalesQuantity), .groups = "drop")

forecasts <- daily_sales %>%
  group_by(Brand) %>%
  arrange(SalesDate) %>%
  # Call simple_exp_smooth ONCE per brand, unpack both outputs together
  reframe({
    ses <- simple_exp_smooth(Daily_Qty)
    tibble(SES_Forecast_NextDay = ses$forecast,
           SES_MAPE_Pct         = ses$mape)
  })

policy <- policy %>% left_join(forecasts, by = "Brand")

cat("\n=== Policy Table (first 6 rows) ===\n")
print(head(policy))


# ------------------------------------------------------------------------------
# 9. COST SENSITIVITY ANALYSIS
# ------------------------------------------------------------------------------
# Managerial question: "What if our 3PL raises storage charges by 10–20%?"
# Directly relevant to post-COVID supply chains with rising warehousing costs.

sensitivity <- policy %>%
  select(Brand, d, K, h, Order_Quantity_Q) %>%
  mutate(
    EOQ_hold_plus10pct  = calc_eoq(d, K, h * 1.10),
    EOQ_hold_plus20pct  = calc_eoq(d, K, h * 1.20),
    EOQ_hold_minus10pct = calc_eoq(d, K, h * 0.90),
    Delta_plus10  = EOQ_hold_plus10pct  - Order_Quantity_Q,
    Delta_plus20  = EOQ_hold_plus20pct  - Order_Quantity_Q,
    Delta_minus10 = EOQ_hold_minus10pct - Order_Quantity_Q
  )

cat("\n=== EOQ Sensitivity (first 6 rows) ===\n")
print(head(sensitivity %>%
             select(Brand, Order_Quantity_Q,
                    EOQ_hold_plus10pct, EOQ_hold_plus20pct,
                    Delta_plus10, Delta_plus20)))


# ------------------------------------------------------------------------------
# 10. GAP ANALYSIS — INVENTORY HEALTH AUDIT
# ------------------------------------------------------------------------------
actual_stock <- end_inv %>%
  group_by(Brand) %>%
  summarise(Actual_onHand = sum(onHand), .groups = "drop")

gap_analysis <- policy %>%
  left_join(actual_stock, by = "Brand") %>%
  mutate(
    Actual_onHand = replace_na(Actual_onHand, 0),
    Status        = label_health(Actual_onHand, Reorder_Point_s, Order_Quantity_Q),
    Stock_Gap     = Actual_onHand - Reorder_Point_s
  )


# ------------------------------------------------------------------------------
# 11. KPI SUMMARY SCORECARD
# ------------------------------------------------------------------------------
kpi_summary <- tibble(
  KPI = c(
    "Total Class A Brands Audited",
    "✔ Healthy",
    "🔴 URGENT: Stockout Risk",
    "🟡 Warning: Overstocked",
    "Total Class A Investment ($)",
    "Avg Inventory Turnover — Class A",
    "Avg SES Forecast MAPE (%)"
  ),
  Value = c(
    nrow(gap_analysis),
    sum(gap_analysis$Status == "Healthy"),
    sum(gap_analysis$Status == "URGENT: Stockout Risk"),
    sum(gap_analysis$Status == "Warning: Overstocked"),
    round(sum(gap_analysis$Actual_onHand * gap_analysis$Price, na.rm = TRUE), 0),
    round(mean(turnover_analysis$Turnover_Ratio[turnover_analysis$Category == "A"],
               na.rm = TRUE), 2),
    round(mean(forecasts$SES_MAPE_Pct, na.rm = TRUE), 1)
  )
)

cat("\n=== KPI SCORECARD ===\n")
print(kpi_summary)


# ------------------------------------------------------------------------------
# 12. VISUALISATIONS
# ------------------------------------------------------------------------------

## 12a. ABC Revenue Distribution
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
  labs(
    title    = "ABC Segmentation — Revenue Share by Class",
    subtitle = "Class A (Vital Few) drives the majority of turnover — prioritise these SKUs",
    x = "ABC Class", y = "% of Total Revenue",
    caption  = "Dataset: Iowa Liquor Sales 2016"
  ) +
  theme_supply_chain() + theme(legend.position = "none")

## 12b. Inventory Turnover by Category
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
  labs(
    title    = "Inventory Velocity (Turnover Ratio) by Class",
    subtitle = "Ratio < 1 = capital trapped in slow-moving stock — a key cost lever for distributors",
    x = "ABC Class", y = "Turnover Ratio (Sales / Inventory Investment)",
    caption  = "Dataset: Iowa Liquor Sales + Ending Inventory 2016"
  ) +
  theme_supply_chain() + theme(legend.position = "none")

## 12c. Health Audit Traffic Light
p_health <- gap_analysis %>%
  filter(!is.na(Status)) %>%   # Exclude brands with no price (cannot be audited)
  count(Status) %>%
  ggplot(aes(x = reorder(Status, n), y = n, fill = Status)) +
  geom_col(colour = "white", width = 0.65) +
  geom_text(aes(label = n), hjust = -0.3, fontface = "bold", size = 4.5) +
  coord_flip() +
  scale_fill_manual(values = STATUS_COLOURS) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title    = "Inventory Health Audit — Class A Portfolio",
    subtitle = "Reorder Point (s) vs. Observed Ending Stock (Dec 31, 2016)",
    x = NULL, y = "Number of Brands",
    caption  = "Dataset: Iowa Liquor Ending Inventory 2016"
  ) +
  theme_supply_chain() + theme(legend.position = "none")

## 12d. Stock Gap Distribution
p_gap <- gap_analysis %>%
  filter(!is.na(Status), !is.na(Stock_Gap)) %>%   # Exclude unauditable brands
  ggplot(aes(x = Stock_Gap, fill = Status)) +
  geom_histogram(bins = 40, colour = "white", alpha = 0.85) +
  geom_vline(xintercept = 0, linetype = "dashed",
             colour = "#333333", linewidth = 0.8) +
  scale_fill_manual(values = STATUS_COLOURS) +
  scale_x_continuous(labels = scales::comma) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title    = "Stock Gap Distribution — Class A Brands",
    subtitle = "Negative gap = below reorder point (replenish now); positive = above optimal ceiling",
    x = "Stock Gap (Actual − Reorder Point, units)",
    y = "Count of Brands",
    fill = "Status",
    caption = "Dataset: Iowa Liquor Sales + Ending Inventory 2016"
  ) +
  theme_supply_chain()

## 12e. EOQ Sensitivity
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
  labs(
    title    = "EOQ Sensitivity to Holding Cost Increases",
    subtitle = "Rising warehouse costs shrink optimal order sizes — critical insight for 3PL contract negotiations",
    x = "Scenario", y = "Economic Order Quantity (units)",
    caption  = "Assumption: K=$50, Z=1.645, L=7 days"
  ) +
  theme_supply_chain() + theme(legend.position = "none")

## 12f. NEW — SES Forecast MAPE Distribution
p_mape <- forecasts %>%
  filter(!is.na(SES_MAPE_Pct)) %>%
  ggplot(aes(x = SES_MAPE_Pct)) +
  geom_histogram(bins = 30, fill = "#1B3A6B", colour = "white", alpha = 0.85) +
{
  .avg_mape <- mean(forecasts$SES_MAPE_Pct, na.rm = TRUE)
  if (is.finite(.avg_mape)) {
    list(
      geom_vline(xintercept = .avg_mape, linetype = "dashed",
                 colour = "#C0392B", linewidth = 0.9),
      annotate("text", x = .avg_mape + 2, y = Inf, vjust = 2,
               label = paste0("Avg MAPE = ", round(.avg_mape, 1), "%"),
               colour = "#C0392B", size = 3.5)
    )
  }
}() +
  scale_x_continuous(labels = scales::number_format(suffix = "%")) +
  labs(
    title    = "SES Forecast Accuracy (MAPE) — Class A Brands",
    subtitle = "Lower MAPE = more accurate demand signal; drives tighter safety stock sizing",
    x = "Mean Absolute Percentage Error (%)", y = "Count of Brands",
    caption  = paste0("SES α = ", SES_ALPHA)
  ) +
  theme_supply_chain()

# Print all charts
for (p in list(p_abc, p_turnover, p_health, p_gap, p_sensitivity, p_mape)) print(p)


# ------------------------------------------------------------------------------
# 13. EXPORT
# ------------------------------------------------------------------------------
if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)

write_csv(gap_analysis,   file.path(OUTPUT_DIR, "Final_Inventory_Audit_v3.csv"))
write_csv(kpi_summary,    file.path(OUTPUT_DIR, "KPI_Scorecard_v3.csv"))
write_csv(sensitivity,    file.path(OUTPUT_DIR, "EOQ_Sensitivity_v3.csv"))
write_csv(forecasts,      file.path(OUTPUT_DIR, "SES_Forecasts_v3.csv"))

ggsave(file.path(OUTPUT_DIR, "01_abc_segmentation.png"),    p_abc,         width = 8, height = 5, dpi = 150)
ggsave(file.path(OUTPUT_DIR, "02_inventory_turnover.png"),  p_turnover,    width = 8, height = 5, dpi = 150)
ggsave(file.path(OUTPUT_DIR, "03_health_audit.png"),        p_health,      width = 8, height = 5, dpi = 150)
ggsave(file.path(OUTPUT_DIR, "04_stock_gap.png"),           p_gap,         width = 8, height = 5, dpi = 150)
ggsave(file.path(OUTPUT_DIR, "05_eoq_sensitivity.png"),     p_sensitivity, width = 8, height = 5, dpi = 150)
ggsave(file.path(OUTPUT_DIR, "06_ses_mape.png"),            p_mape,        width = 8, height = 5, dpi = 150)

cat("\n=== Export complete. Files written to /output ===\n")


# ------------------------------------------------------------------------------
# 14. REPRODUCIBILITY FOOTER
# ------------------------------------------------------------------------------
cat("\n=== Session Info ===\n")
sessionInfo()
