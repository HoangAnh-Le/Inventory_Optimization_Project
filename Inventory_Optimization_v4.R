# ==============================================================================
# PROJECT : Inventory Optimization & Health Audit — Liquor/Beverage Retail
# VERSION : 4.0  |  Portfolio Edition
# AUTHOR  : Hoang Anh Le (Haytham)
# CONTACT : linkedin.com/in/hoanganhle-haytham | github.com/HoangAnh-Le
# PROGRAM : Master of Business Analytics — University of Auckland (2025–Present)
#           Specialisation: Operations & Supply Chain Management
#
# FRAMEWORK : ABC Segmentation · Continuous Review (s, Q) · Demand Forecasting
#             · Cost Sensitivity · Pareto Curve · Monthly Trend · Patchwork Dashboard
#
# INDUSTRY RELEVANCE:
#   Mirrors inventory challenges faced by wine & beverage distributors
#   (e.g. Delegat Group, Lion, DB Breweries):
#     · Premium SKUs (Class A) demand tighter stock discipline
#     · Seasonal demand spikes require adaptive safety stock buffers
#     · Dead capital in slow-moving lines erodes working capital
#
# DATASET : Iowa Liquor Sales (Kaggle) — 1M+ transactions, Dec 2016
#   Source: https://www.kaggle.com/datasets/residentmario/iowa-liquor-sales
#
# CHANGELOG v3 → v4
#   Fix A  reframe()+arrange() grouping order — SES now uses per-brand date sort
#   Fix B  KPI sum() with NA Status — na.rm = TRUE applied throughout
#   Fix C  ggplot reorder() with NA Turnover_Ratio — filter before reorder
#   Fix D  sensitivity chart filtered to priced brands only — no NA boxplots
#   Fix E  Delta columns flagged NA cleanly in sensitivity export
#   Fix F  Misleading 'Flexdashboard' header comment removed
#   New 1  Chart 7: Pareto cumulative revenue curve (proper two-axis Pareto)
#   New 2  Chart 8: Monthly demand trend + SES overlay for top 3 Class A brands
#   New 3  Chart 9: Patchwork combined 2x3 dashboard PNG — single shareable image
#   New 4  ggrepel labels on Pareto curve — no overlapping text
#   New 5  Branded patchwork title with subtitle and caption
# ==============================================================================


# ==============================================================================
# 0. LIBRARIES
# ==============================================================================
required_pkgs <- c(
  "readr",       # Fast CSV ingestion
  "dplyr",       # Tidyverse data wrangling
  "tidyr",       # Pivoting / reshaping
  "ABCanalysis", # Algorithmic Pareto segmentation
  "ggplot2",     # Grammar-of-graphics visualisation
  "scales",      # Axis label formatting
  "here",        # Reproducible file paths
  "patchwork",   # Combine multiple ggplots into one figure
  "ggrepel"      # Non-overlapping text labels on charts
)

new_pkgs <- required_pkgs[!required_pkgs %in% installed.packages()[, "Package"]]
if (length(new_pkgs)) install.packages(new_pkgs, repos = "https://cloud.r-project.org")
invisible(lapply(required_pkgs, library, character.only = TRUE))


# ==============================================================================
# 1. GLOBAL PARAMETERS  ← all tunable assumptions in one place
# ==============================================================================
LEAD_TIME_DAYS   <- 7      # Supplier lead time (days)
ORDER_COST_K     <- 50     # Fixed cost per purchase order ($)
SERVICE_LEVEL_Z  <- 1.645  # 95th-percentile z-score
ANNUAL_HOLD_RATE <- 0.20   # Annual holding cost as % of unit price
SES_ALPHA        <- 0.3    # Exponential smoothing weight  (0 < α < 1)
TOP_N_TREND      <- 3      # Number of top Class A brands to show in trend chart
OUTPUT_DIR       <- here::here("output")


# ==============================================================================
# 2. VISUAL IDENTITY
# ==============================================================================
NAVY  <- "#1B3A6B"
BLUE  <- "#2E75B6"
LBLUE <- "#A8C8E8"
RED   <- "#C0392B"
AMBER <- "#F39C12"
GREEN <- "#27AE60"

STATUS_COLOURS <- c(
  "Healthy"               = GREEN,
  "URGENT: Stockout Risk" = RED,
  "Warning: Overstocked"  = AMBER
)

ABC_COLOURS <- c("A" = NAVY, "B" = BLUE, "C" = LBLUE)

theme_supply_chain <- function(base_size = 11) {
  theme_minimal(base_family = "sans", base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 3,
                                      colour = NAVY, margin = margin(b = 4)),
      plot.subtitle    = element_text(size = base_size - 1, colour = "#555555",
                                      margin = margin(b = 8)),
      axis.title       = element_text(size = base_size - 1, colour = "#333333"),
      axis.text        = element_text(size = base_size - 2, colour = "#444444"),
      panel.grid.major = element_line(colour = "#EEEEEE"),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      legend.text      = element_text(size = base_size - 2),
      plot.caption     = element_text(size = 7, colour = "#999999", hjust = 1,
                                      margin = margin(t = 6)),
      strip.text       = element_text(face = "bold", colour = NAVY)
    )
}


# ==============================================================================
# 3. HELPER FUNCTIONS
# ==============================================================================

#' Assign ABC categories (algorithmic Pareto — not a fixed 80/20 split)
assign_abc <- function(revenue_vec) {
  stopifnot(is.numeric(revenue_vec), length(revenue_vec) > 0)
  result   <- ABCanalysis(revenue_vec, PlotIt = FALSE)
  category <- rep("C", length(revenue_vec))
  category[result$Aind] <- "A"
  category[result$Bind] <- "B"
  category
}

#' EOQ — returns NA when d or h is zero/NA rather than crashing
calc_eoq <- function(d, K, h) {
  stopifnot(K > 0)
  dplyr::if_else(
    !is.na(d) & d > 0 & !is.na(h) & h > 0,
    ceiling(sqrt((2 * d * K) / h)),
    NA_real_
  )
}

#' Safety stock (square-root-of-time rule)
calc_safety_stock <- function(Z, sigma, L) ceiling(Z * sigma * sqrt(L))

#' Reorder point
calc_reorder_point <- function(d, L, ss) ceiling(d * L + ss)

#' Inventory health — NA returned for brands with no price (q = NA)
label_health <- function(actual, s, q) {
  dplyr::case_when(
    is.na(q)         ~ NA_character_,
    actual < s       ~ "URGENT: Stockout Risk",
    actual > (s + q) ~ "Warning: Overstocked",
    TRUE             ~ "Healthy"
  )
}

#' Simple Exponential Smoothing with MAPE
#' Gracefully handles single-observation brands (returns that value as forecast)
simple_exp_smooth <- function(x, alpha = SES_ALPHA) {
  stopifnot(alpha > 0, alpha < 1)
  if (length(x) < 2) return(list(forecast = x[1], mape = NA_real_))

  n         <- length(x)
  fitted    <- numeric(n)
  fitted[1] <- x[1]
  for (i in 2:n) fitted[i] <- alpha * x[i - 1] + (1 - alpha) * fitted[i - 1]

  forecast_next <- alpha * x[n] + (1 - alpha) * fitted[n]

  non_zero <- x != 0
  mape <- if (sum(non_zero) > 1) {
    mean(abs((x[non_zero] - fitted[non_zero]) / x[non_zero])) * 100
  } else NA_real_

  list(forecast = forecast_next, mape = mape)
}


# ==============================================================================
# 4. DATA INGESTION  (synthetic fallback if CSVs are absent — GitHub-safe)
# ==============================================================================
sales_path   <- here::here("data", "SalesFINAL12312016.csv")
end_inv_path <- here::here("data", "EndInvFINAL12312016.csv")
beg_inv_path <- here::here("data", "BegInvFINAL12312016.csv")

USE_REAL_DATA <- all(file.exists(sales_path, end_inv_path, beg_inv_path))

if (USE_REAL_DATA) {

  message("\u2714 Real data detected — loading CSVs...")
  sales   <- read_csv(sales_path,   show_col_types = FALSE)
  end_inv <- read_csv(end_inv_path, show_col_types = FALSE)
  beg_inv <- read_csv(beg_inv_path, show_col_types = FALSE)

  # Standardise types: Brand always character, SalesDate always Date
  sales   <- sales   %>% mutate(Brand     = as.character(Brand),
                                SalesDate = as.Date(SalesDate, format = "%m/%d/%Y"))
  end_inv <- end_inv %>% mutate(Brand = as.character(Brand))
  beg_inv <- beg_inv %>% mutate(Brand = as.character(Brand))

} else {

  message("\u26a0  Real data not found — generating reproducible synthetic dataset.")
  message("   Place CSVs in /data/ to run on the full Iowa Liquor dataset.")

  set.seed(42)
  BRANDS <- paste0("Brand_", 1:120)
  DATES  <- seq(as.Date("2016-01-01"), as.Date("2016-12-31"), by = "day")

  sales <- expand.grid(Brand = BRANDS, SalesDate = DATES, stringsAsFactors = FALSE) %>%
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

# Schema guard — fail loudly with a clear message if columns are missing
stopifnot(
  "sales missing columns"   = all(c("Brand", "SalesDate", "SalesQuantity", "SalesDollars") %in% names(sales)),
  "end_inv missing columns" = all(c("Brand", "onHand", "Price") %in% names(end_inv)),
  "beg_inv missing columns" = all(c("Brand", "Price") %in% names(beg_inv))
)
message("\u2714 Schema validation passed")


# ==============================================================================
# 5. ABC SEGMENTATION
# ==============================================================================
abc_prep <- sales %>%
  group_by(Brand) %>%
  summarise(Total_Sales = sum(SalesDollars), .groups = "drop") %>%
  arrange(desc(Total_Sales)) %>%
  mutate(
    Category       = assign_abc(Total_Sales),
    Cumulative_Pct = cumsum(Total_Sales) / sum(Total_Sales),
    SKU_Rank       = row_number(),
    SKU_Pct        = SKU_Rank / n()
  )

cat("\n=== ABC Distribution ===\n")
print(table(abc_prep$Category))


# ==============================================================================
# 6. INVENTORY TURNOVER & DEAD-CAPITAL DETECTION
# ==============================================================================
inventory_health <- end_inv %>%
  inner_join(abc_prep %>% select(Brand, Category), by = "Brand") %>%
  mutate(Total_Value_On_Hand = onHand * Price)

health_summary <- inventory_health %>%
  group_by(Category) %>%
  summarise(
    Unique_SKUs      = n(),
    Total_Units      = sum(onHand),
    Total_Investment = sum(Total_Value_On_Hand),
    .groups = "drop"
  )

sales_by_category <- abc_prep %>%
  group_by(Category) %>%
  summarise(Total_Category_Sales = sum(Total_Sales), .groups = "drop")

turnover_analysis <- health_summary %>%
  left_join(sales_by_category, by = "Category") %>%
  mutate(
    # Guard: avoid Inf when all ending inventory is zero for a category
    Turnover_Ratio    = dplyr::if_else(
      Total_Investment > 0,
      Total_Category_Sales / Total_Investment,
      NA_real_
    ),
    Dead_Capital_Flag = dplyr::if_else(!is.na(Turnover_Ratio), Turnover_Ratio < 1, NA)
  )

cat("\n=== Turnover Analysis ===\n")
print(turnover_analysis)


# ==============================================================================
# 7. CONTINUOUS REVIEW (s, Q) — CLASS A BRANDS ONLY
# ==============================================================================
class_a_brands <- abc_prep %>% filter(Category == "A") %>% pull(Brand)
prices         <- beg_inv %>% select(Brand, Price) %>% distinct()

demand_stats <- sales %>%
  filter(Brand %in% class_a_brands) %>%
  # Sort BEFORE grouping so SES sees dates in the correct order per brand
  arrange(Brand, SalesDate) %>%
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
    Price = dplyr::if_else(is.na(Price) | Price <= 0, NA_real_, Price),
    L = LEAD_TIME_DAYS,
    K = ORDER_COST_K,
    Z = SERVICE_LEVEL_Z,
    h = (Price * ANNUAL_HOLD_RATE) / 365,
    Order_Quantity_Q = calc_eoq(d, K, h),
    Safety_Stock     = calc_safety_stock(Z, sigma, L),
    Reorder_Point_s  = calc_reorder_point(d, L, Safety_Stock)
  )

n_no_price <- sum(is.na(policy$Order_Quantity_Q))
if (n_no_price > 0)
  message("\u26a0  ", n_no_price,
          " Class A brand(s) skipped in EOQ — missing or zero price in BegInv.")


# ==============================================================================
# 8. DEMAND FORECASTING — SES + MAPE (per brand, single pass)
# ==============================================================================
# Sort globally FIRST (Fix A), then group. This guarantees correct date order
# within each brand before simple_exp_smooth() sees the data.

daily_sales <- sales %>%
  filter(Brand %in% class_a_brands) %>%
  arrange(Brand, SalesDate) %>%          # <-- global sort before grouping
  group_by(Brand, SalesDate) %>%
  summarise(Daily_Qty = sum(SalesQuantity), .groups = "drop")

# Call simple_exp_smooth ONCE per brand using a list-column, then unpack.
# Avoids calling the function twice (old approach was wasteful).
forecasts <- daily_sales %>%
  group_by(Brand) %>%
  summarise(
    ses_out = list(simple_exp_smooth(Daily_Qty)),
    .groups = "drop"
  ) %>%
  mutate(
    SES_Forecast_NextDay = sapply(ses_out, `[[`, "forecast"),
    SES_MAPE_Pct         = sapply(ses_out, `[[`, "mape")
  ) %>%
  select(-ses_out)

policy <- policy %>% left_join(forecasts, by = "Brand")

cat("\n=== Policy Table (first 6 rows) ===\n")
print(head(policy))


# ==============================================================================
# 9. COST SENSITIVITY ANALYSIS
# ==============================================================================
# Only run sensitivity on brands that have a valid baseline EOQ (priced brands).
# This prevents NA delta columns in the export (Fix E).

sensitivity <- policy %>%
  filter(!is.na(Order_Quantity_Q)) %>%          # Fix E: exclude unpriced brands
  select(Brand, d, K, h, Order_Quantity_Q) %>%
  mutate(
    EOQ_hold_plus10pct  = calc_eoq(d, K, h * 1.10),
    EOQ_hold_plus20pct  = calc_eoq(d, K, h * 1.20),
    EOQ_hold_minus10pct = calc_eoq(d, K, h * 0.90),
    Delta_plus10        = EOQ_hold_plus10pct  - Order_Quantity_Q,
    Delta_plus20        = EOQ_hold_plus20pct  - Order_Quantity_Q,
    Delta_minus10       = EOQ_hold_minus10pct - Order_Quantity_Q
  )

cat("\n=== EOQ Sensitivity (first 6 rows) ===\n")
print(head(sensitivity %>%
             select(Brand, Order_Quantity_Q,
                    EOQ_hold_plus10pct, EOQ_hold_plus20pct,
                    Delta_plus10, Delta_plus20)))


# ==============================================================================
# 10. GAP ANALYSIS — INVENTORY HEALTH AUDIT
# ==============================================================================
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


# ==============================================================================
# 11. KPI SUMMARY SCORECARD
# ==============================================================================
# Fix B: use sum(..., na.rm = TRUE) — Status column may contain NA rows
#        for brands that had no price data.

kpi_summary <- tibble(
  KPI = c(
    "Total Class A Brands Audited",
    "Healthy",
    "URGENT: Stockout Risk",
    "Warning: Overstocked",
    "Unauditable (no price data)",
    "Total Class A Investment ($)",
    "Avg Inventory Turnover — Class A",
    "Avg SES Forecast MAPE (%)"
  ),
  Value = c(
    nrow(gap_analysis),
    sum(gap_analysis$Status == "Healthy",               na.rm = TRUE),
    sum(gap_analysis$Status == "URGENT: Stockout Risk", na.rm = TRUE),
    sum(gap_analysis$Status == "Warning: Overstocked",  na.rm = TRUE),
    sum(is.na(gap_analysis$Status)),
    scales::dollar(
      round(sum(gap_analysis$Actual_onHand * gap_analysis$Price, na.rm = TRUE), 0),
      prefix = "$"
    ),
    round(mean(turnover_analysis$Turnover_Ratio[turnover_analysis$Category == "A"],
               na.rm = TRUE), 2),
    round(mean(forecasts$SES_MAPE_Pct, na.rm = TRUE), 1)
  )
)

cat("\n=== KPI SCORECARD ===\n")
print(kpi_summary)


# ==============================================================================
# 12. VISUALISATIONS
# ==============================================================================

## ── 12a. ABC Revenue Bar ────────────────────────────────────────────────────
p_abc <- abc_prep %>%
  group_by(Category) %>%
  summarise(Revenue = sum(Total_Sales), SKUs = n(), .groups = "drop") %>%
  mutate(Revenue_Share = Revenue / sum(Revenue),
         label = paste0(scales::percent(Revenue_Share, accuracy = 1),
                        "\n(", SKUs, " SKUs)")) %>%
  ggplot(aes(x = Category, y = Revenue_Share, fill = Category)) +
  geom_col(colour = "white", width = 0.6) +
  geom_text(aes(label = label), vjust = -0.4, size = 3.2, fontface = "bold",
            colour = NAVY) +
  scale_y_continuous(labels = scales::percent_format(),
                     expand = expansion(mult = c(0, 0.18))) +
  scale_fill_manual(values = ABC_COLOURS) +
  labs(title    = "ABC Segmentation — Revenue Share by Class",
       subtitle = "Class A (vital few) drives the majority of turnover — SKU count shown per bar",
       x = "ABC Class", y = "% of Total Revenue",
       caption  = "Source: Iowa Liquor Sales 2016") +
  theme_supply_chain() +
  theme(legend.position = "none")


## ── 12b. Pareto Cumulative Curve (NEW) ─────────────────────────────────────
# Shows the exact shape of revenue concentration: where the curve bends
# sharply is where Class A ends and Class B begins.

pareto_data <- abc_prep %>%
  arrange(desc(Total_Sales)) %>%
  mutate(SKU_Pct  = row_number() / n(),
         Rev_Pct  = cumsum(Total_Sales) / sum(Total_Sales))

# Label only the Class A/B and B/C boundaries
boundary_labels <- pareto_data %>%
  group_by(Category) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  filter(Category %in% c("A", "B")) %>%
  mutate(label = paste0("End of Class ", Category,
                        "\n", scales::percent(SKU_Pct, accuracy = 1), " SKUs → ",
                        scales::percent(Rev_Pct, accuracy = 1), " revenue"))

p_pareto <- pareto_data %>%
  ggplot(aes(x = SKU_Pct, y = Rev_Pct)) +
  geom_line(colour = NAVY, linewidth = 1) +
  geom_area(fill = NAVY, alpha = 0.08) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed",
              colour = "#AAAAAA", linewidth = 0.6) +
  geom_point(data = boundary_labels, aes(x = SKU_Pct, y = Rev_Pct),
             colour = RED, size = 3) +
  ggrepel::geom_label_repel(
    data = boundary_labels,
    aes(x = SKU_Pct, y = Rev_Pct, label = label),
    size = 2.8, colour = NAVY, fill = "white",
    box.padding = 0.6, min.segment.length = 0
  ) +
  scale_x_continuous(labels = scales::percent_format()) +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(title    = "Pareto Cumulative Revenue Curve",
       subtitle = "Steepness shows how concentrated revenue is in a small SKU subset",
       x = "Cumulative % of SKUs (ranked by revenue)",
       y = "Cumulative % of Total Revenue",
       caption  = "Dashed line = perfect equality baseline") +
  theme_supply_chain()


## ── 12c. Inventory Turnover ─────────────────────────────────────────────────
# Fix C: filter NA Turnover_Ratio before reorder() — avoids ggplot warning
p_turnover <- turnover_analysis %>%
  filter(!is.na(Turnover_Ratio)) %>%
  ggplot(aes(x = reorder(Category, -Turnover_Ratio),
             y = Turnover_Ratio, fill = Category)) +
  geom_col(colour = "white", width = 0.6) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = RED, linewidth = 0.8) +
  annotate("text", x = 0.55, y = 1.05, label = "Dead capital threshold",
           colour = RED, size = 3, hjust = 0) +
  scale_fill_manual(values = ABC_COLOURS) +
  scale_y_continuous(labels = scales::number_format(accuracy = 0.1),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(title    = "Inventory Velocity (Turnover Ratio) by Class",
       subtitle = "Ratio < 1 = capital tied up in stock that turns slower than once per period",
       x = "ABC Class", y = "Turnover Ratio (Sales / Inventory Investment)",
       caption  = "Source: Iowa Liquor Sales + Ending Inventory 2016") +
  theme_supply_chain() +
  theme(legend.position = "none")


## ── 12d. Health Audit Traffic Light ─────────────────────────────────────────
p_health <- gap_analysis %>%
  filter(!is.na(Status)) %>%
  count(Status) %>%
  ggplot(aes(x = reorder(Status, n), y = n, fill = Status)) +
  geom_col(colour = "white", width = 0.65) +
  geom_text(aes(label = n), hjust = -0.3, fontface = "bold", size = 4.5,
            colour = "#222222") +
  coord_flip() +
  scale_fill_manual(values = STATUS_COLOURS) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(title    = "Inventory Health Audit — Class A Portfolio",
       subtitle = "Reorder Point (s) vs. Observed Ending Stock (Dec 31, 2016)",
       x = NULL, y = "Number of Brands",
       caption  = "Source: Iowa Liquor Ending Inventory 2016") +
  theme_supply_chain() +
  theme(legend.position = "none")


## ── 12e. Stock Gap Distribution ─────────────────────────────────────────────
p_gap <- gap_analysis %>%
  filter(!is.na(Status), !is.na(Stock_Gap)) %>%
  ggplot(aes(x = Stock_Gap, fill = Status)) +
  geom_histogram(bins = 40, colour = "white", alpha = 0.85) +
  geom_vline(xintercept = 0, linetype = "dashed",
             colour = "#333333", linewidth = 0.8) +
  scale_fill_manual(values = STATUS_COLOURS) +
  scale_x_continuous(labels = scales::comma) +
  scale_y_continuous(labels = scales::comma) +
  labs(title    = "Stock Gap Distribution — Class A Brands",
       subtitle = "Negative = below reorder point (urgent replenishment); positive = above ceiling",
       x = "Stock Gap (Actual \u2212 Reorder Point, units)",
       y = "Count of Brands",
       fill = "Status",
       caption = "Source: Iowa Liquor Sales + Ending Inventory 2016") +
  theme_supply_chain()


## ── 12f. EOQ Sensitivity ────────────────────────────────────────────────────
# Fix D: sensitivity is already filtered to priced brands — no NA boxplots
p_sensitivity <- sensitivity %>%
  select(Brand, `Baseline` = Order_Quantity_Q,
         `h +10%`  = EOQ_hold_plus10pct,
         `h +20%`  = EOQ_hold_plus20pct) %>%
  pivot_longer(-Brand, names_to = "Scenario", values_to = "EOQ") %>%
  filter(!is.na(EOQ)) %>%
  ggplot(aes(x = Scenario, y = EOQ, colour = Scenario, group = Brand)) +
  geom_line(alpha = 0.2, linewidth = 0.5) +
  geom_boxplot(aes(group = Scenario), alpha = 0.55, outlier.size = 0.8,
               colour = "grey40") +
  scale_colour_manual(values = c("Baseline" = NAVY,
                                 "h +10%"   = AMBER,
                                 "h +20%"   = RED)) +
  labs(title    = "EOQ Sensitivity to Holding Cost Increases",
       subtitle = "Each line = one brand. Rising storage costs contract optimal order sizes.",
       x = "Scenario", y = "Economic Order Quantity (units)",
       caption  = paste0("Assumptions: K=$", ORDER_COST_K,
                         ", Z=", SERVICE_LEVEL_Z,
                         ", L=", LEAD_TIME_DAYS, " days")) +
  theme_supply_chain() +
  theme(legend.position = "none")


## ── 12g. SES MAPE Distribution ──────────────────────────────────────────────
.avg_mape <- mean(forecasts$SES_MAPE_Pct, na.rm = TRUE)

p_mape <- forecasts %>%
  filter(!is.na(SES_MAPE_Pct)) %>%
  ggplot(aes(x = SES_MAPE_Pct)) +
  geom_histogram(bins = 30, fill = NAVY, colour = "white", alpha = 0.85) +
  scale_x_continuous(labels = scales::number_format(suffix = "%")) +
  labs(title    = "SES Forecast Accuracy (MAPE) — Class A Brands",
       subtitle = "Lower MAPE = tighter demand signal; directly drives safety stock sizing",
       x = "Mean Absolute Percentage Error (%)", y = "Count of Brands",
       caption  = paste0("SES \u03b1 = ", SES_ALPHA)) +
  theme_supply_chain()

# Conditionally add vline + label (only when a finite mean MAPE exists)
if (is.finite(.avg_mape)) {
  p_mape <- p_mape +
    geom_vline(xintercept = .avg_mape, linetype = "dashed",
               colour = RED, linewidth = 0.9) +
    annotate("text", x = .avg_mape + 2, y = Inf, vjust = 2,
             label = paste0("Avg MAPE = ", round(.avg_mape, 1), "%"),
             colour = RED, size = 3.2)
}


## ── 12h. Monthly Demand Trend + SES Overlay for Top Class A Brands (NEW) ───
top_brands <- abc_prep %>%
  filter(Category == "A") %>%
  arrange(desc(Total_Sales)) %>%
  slice_head(n = TOP_N_TREND) %>%
  pull(Brand)

monthly_trend <- sales %>%
  filter(Brand %in% top_brands) %>%
  mutate(Month = as.Date(format(SalesDate, "%Y-%m-01"))) %>%
  group_by(Brand, Month) %>%
  summarise(Monthly_Qty = sum(SalesQuantity), .groups = "drop") %>%
  group_by(Brand) %>%
  arrange(Month) %>%
  mutate(
    SES_Fitted = {
      x <- Monthly_Qty
      f <- numeric(length(x)); f[1] <- x[1]
      for (i in 2:length(x)) f[i] <- SES_ALPHA * x[i-1] + (1 - SES_ALPHA) * f[i-1]
      f
    }
  ) %>%
  ungroup()

p_trend <- monthly_trend %>%
  ggplot(aes(x = Month)) +
  geom_col(aes(y = Monthly_Qty, fill = Brand), alpha = 0.45, width = 20) +
  geom_line(aes(y = SES_Fitted, colour = Brand), linewidth = 1) +
  geom_point(aes(y = SES_Fitted, colour = Brand), size = 1.8) +
  facet_wrap(~Brand, scales = "free_y", ncol = 1) +
  scale_x_date(date_labels = "%b", date_breaks = "2 months") +
  scale_y_continuous(labels = scales::comma) +
  labs(title    = paste0("Monthly Demand Trend — Top ", TOP_N_TREND, " Class A Brands"),
       subtitle = "Bars = actual monthly sales volume; Line = SES smoothed trend",
       x = NULL, y = "Units Sold",
       caption  = paste0("SES \u03b1 = ", SES_ALPHA)) +
  theme_supply_chain() +
  theme(legend.position = "none",
        strip.background = element_rect(fill = "#EEF3FA", colour = NA))


## ── 12i. Patchwork Combined Dashboard (NEW) ─────────────────────────────────
# Single exportable image combining the 6 core portfolio charts.
# Designed to paste into a LinkedIn post or README as a one-image summary.

dashboard <- (p_abc | p_pareto | p_turnover) /
             (p_health | p_gap | p_mape) +
  plot_annotation(
    title    = "Inventory Optimization & Health Audit — Beverage Retail",
    subtitle = paste0("ABC Segmentation  \u00b7  EOQ Policy  \u00b7  Demand Forecasting  \u00b7  ",
                      "Dataset: Iowa Liquor Sales 2016  \u00b7  Author: Hoang Anh Le (Haytham)"),
    caption  = paste0("MBusAnalytics \u00b7 University of Auckland \u00b7 ",
                      "github.com/HoangAnh-Le"),
    theme = theme(
      plot.title    = element_text(face = "bold", size = 15, colour = NAVY),
      plot.subtitle = element_text(size = 9, colour = "#555555"),
      plot.caption  = element_text(size = 8, colour = "#999999", hjust = 1)
    )
  )


# ==============================================================================
# 13. PRINT ALL CHARTS
# ==============================================================================
for (p in list(p_abc, p_pareto, p_turnover, p_health,
               p_gap, p_sensitivity, p_mape, p_trend)) {
  print(p)
}
print(dashboard)


# ==============================================================================
# 14. EXPORT
# ==============================================================================
if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)

# CSV tables
write_csv(gap_analysis,    file.path(OUTPUT_DIR, "Final_Inventory_Audit_v4.csv"))
write_csv(kpi_summary,     file.path(OUTPUT_DIR, "KPI_Scorecard_v4.csv"))
write_csv(sensitivity,     file.path(OUTPUT_DIR, "EOQ_Sensitivity_v4.csv"))
write_csv(forecasts,       file.path(OUTPUT_DIR, "SES_Forecasts_v4.csv"))
write_csv(turnover_analysis, file.path(OUTPUT_DIR, "Turnover_Analysis_v4.csv"))

# Individual charts
ggsave(file.path(OUTPUT_DIR, "01_abc_bar.png"),         p_abc,         width = 8, height = 5, dpi = 150)
ggsave(file.path(OUTPUT_DIR, "02_pareto_curve.png"),    p_pareto,      width = 8, height = 5, dpi = 150)
ggsave(file.path(OUTPUT_DIR, "03_inventory_turnover.png"), p_turnover,  width = 8, height = 5, dpi = 150)
ggsave(file.path(OUTPUT_DIR, "04_health_audit.png"),    p_health,      width = 8, height = 5, dpi = 150)
ggsave(file.path(OUTPUT_DIR, "05_stock_gap.png"),       p_gap,         width = 8, height = 5, dpi = 150)
ggsave(file.path(OUTPUT_DIR, "06_eoq_sensitivity.png"), p_sensitivity, width = 8, height = 5, dpi = 150)
ggsave(file.path(OUTPUT_DIR, "07_ses_mape.png"),        p_mape,        width = 8, height = 5, dpi = 150)
ggsave(file.path(OUTPUT_DIR, "08_monthly_trend.png"),   p_trend,       width = 8, height = 9, dpi = 150)

# Combined dashboard — high-res for LinkedIn / README
ggsave(file.path(OUTPUT_DIR, "00_DASHBOARD.png"),       dashboard,
       width = 18, height = 10, dpi = 180, bg = "white")

cat("\n=== Export complete — files written to /output ===\n")
cat("    Key file for portfolio: output/00_DASHBOARD.png\n")


# ==============================================================================
# 15. REPRODUCIBILITY FOOTER
# ==============================================================================
cat("\n=== Session Info ===\n")
sessionInfo()
