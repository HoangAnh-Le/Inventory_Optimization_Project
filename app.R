# encoding: UTF-8
# ==============================================================================
# SHINY APP : Inventory Optimization & Health Audit -- Interactive Dashboard
# AUTHOR    : Hoang Anh Le (Haytham)
# PROGRAM   : Master of Business Analytics -- University of Auckland
# RUN       : shiny::runApp("app.R")  OR  click "Run App" in RStudio
# HOST      : rsconnect::deployApp() -> free URL on shinyapps.io
# ==============================================================================

# ---- 0. Packages -------------------------------------------------------------
# Force UTF-8 locale for string handling on all platforms
options(encoding = "UTF-8")

pkgs <- c("shiny","bslib","bsicons","dplyr","tidyr","readr",
          "ggplot2","plotly","scales","DT","ABCanalysis","htmltools")
# 'here', 'quarto', 'ggrepel', 'patchwork' removed:
#   - 'here'      : unused (APP_DIR uses getwd() directly)
#   - 'quarto'    : optional; download handler has its own graceful fallback
#   - 'ggrepel'   : only needed for static ggplot labels, not used in plotly app
#   - 'patchwork' : only needed for multi-panel static plots, not used here
new <- pkgs[!pkgs %in% installed.packages()[,"Package"]]
if (length(new)) install.packages(new, repos = "https://cloud.r-project.org")
invisible(lapply(pkgs, library, character.only = TRUE))

# Optional: quarto -- only loaded if installed
if (requireNamespace("quarto", quietly = TRUE)) library(quarto)

# ── 0b. App directory (used for reliable file paths) ────────────────────────────
# shiny::runApp() and RStudio "Run App" both set the working directory to the
# folder containing app.R before sourcing it, so getwd() is always correct.
APP_DIR <- getwd()

# ── 1. Visual identity ─────────────────────────────────────────────────────────
NAVY  <- "#1B3A6B"; BLUE <- "#2E75B6"; LBLUE <- "#A8C8E8"
RED   <- "#C0392B"; AMBER <- "#F39C12"; GREEN <- "#27AE60"
STATUS_COLOURS <- c("Healthy"=GREEN, "URGENT: Stockout Risk"=RED,
                    "Warning: Overstocked"=AMBER)
ABC_COLOURS    <- c("A"=NAVY, "B"=BLUE, "C"=LBLUE)

gg_theme <- function(base_size = 11) {
  theme_minimal(base_family = "sans", base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 2,
                                      colour = NAVY, margin = margin(b = 4)),
      plot.subtitle    = element_text(size = base_size - 1, colour = "#555",
                                      margin = margin(b = 6)),
      axis.title       = element_text(size = base_size - 1, colour = "#333"),
      axis.text        = element_text(size = base_size - 2, colour = "#444"),
      panel.grid.major = element_line(colour = "#EEE"),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      legend.text      = element_text(size = base_size - 2),
      plot.caption     = element_text(size = 7, colour = "#999", hjust = 1),
      plot.background  = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA),
      strip.text       = element_text(face = "bold", colour = NAVY)
    )
}

# ── 2. Helper functions ────────────────────────────────────────────────────────
assign_abc <- function(rev) {
  r   <- ABCanalysis(rev, PlotIt = FALSE)
  cat <- rep("C", length(rev))
  cat[r$Aind] <- "A"; cat[r$Bind] <- "B"; cat
}

calc_eoq <- function(d, K, h)
  dplyr::if_else(!is.na(d)&d>0&!is.na(h)&h>0,
                 ceiling(sqrt((2*d*K)/h)), NA_real_)

calc_ss  <- function(Z, s, L) ceiling(Z * s * sqrt(L))
calc_rop <- function(d, L, ss) ceiling(d * L + ss)

label_health <- function(actual, s, q)
  dplyr::case_when(
    is.na(q)         ~ NA_character_,
    actual < s       ~ "URGENT: Stockout Risk",
    actual > (s + q) ~ "Warning: Overstocked",
    TRUE             ~ "Healthy"
  )

run_ses <- function(x, alpha) {
  if (length(x) < 2) return(list(forecast = x[1], mape = NA_real_))
  n <- length(x); f <- numeric(n); f[1] <- x[1]
  for (i in 2:n) f[i] <- alpha*x[i-1] + (1-alpha)*f[i-1]
  fc <- alpha*x[n] + (1-alpha)*f[n]
  nz <- x != 0
  mape <- if (sum(nz) > 1) mean(abs((x[nz]-f[nz])/x[nz]))*100 else NA_real_
  list(forecast = fc, mape = mape)
}

# ---- 3. Data load (real CSVs or synthetic fallback) -------------------------
# Searches: 1) data/ subfolder, 2) same folder as app.R, 3) working directory
find_csv <- function(filename, app_dir) {
  cands <- c(
    file.path(app_dir, "data", filename),
    file.path(app_dir, filename),
    file.path(getwd(), "data", filename),
    file.path(getwd(), filename)
  )
  found <- cands[file.exists(cands)]
  if (length(found) > 0) found[1] else NA_character_
}

load_data <- function(app_dir = APP_DIR) {
  sp <- find_csv("SalesFINAL12312016.csv", app_dir)
  ep <- find_csv("EndInvFINAL12312016.csv", app_dir)
  bp <- find_csv("BegInvFINAL12312016.csv", app_dir)

  if (!is.na(sp) && !is.na(ep) && !is.na(bp)) {
    sales   <- read_csv(sp, show_col_types = FALSE) %>%
      mutate(Brand = as.character(Brand),
             SalesDate = as.Date(SalesDate, format = "%m/%d/%Y"))
    end_inv <- read_csv(ep, show_col_types = FALSE) %>%
      mutate(Brand = as.character(Brand))
    beg_inv <- read_csv(bp, show_col_types = FALSE) %>%
      mutate(Brand = as.character(Brand))
    src <- "Iowa Liquor Sales 2016 (real data)"
  } else {
    set.seed(42)
    BRANDS <- paste0("Brand_", 1:120)
    DATES  <- seq(as.Date("2016-01-01"), as.Date("2016-12-31"), by = "day")
    sales <- expand.grid(Brand=BRANDS, SalesDate=DATES, stringsAsFactors=FALSE) %>%
      as_tibble() %>%
      mutate(SalesQuantity = rpois(n(), lambda = sample(2:50, n(), replace=TRUE)),
             SalesDollars  = SalesQuantity * runif(n(), 8, 80),
             Description   = paste("Product", Brand))
    beg_inv <- tibble(Brand=BRANDS, Price=runif(length(BRANDS), 10, 90))
    end_inv <- tibble(Brand=BRANDS,
                      onHand = sample(0:500, length(BRANDS), replace=TRUE),
                      Price  = beg_inv$Price)
    src <- "Synthetic demo data (set.seed=42)"
  }
  list(sales=sales, end_inv=end_inv, beg_inv=beg_inv, source=src)
}

# Load once at startup — wrapped in tryCatch so a bad path never crashes sourcing
DAT <- tryCatch(
  load_data(),
  error = function(e) {
    message("load_data() failed: ", conditionMessage(e),
            "\n  Falling back to synthetic dataset.")
    load_data(app_dir = tempdir())
  }
)

# ── 4. Core reactive analysis ──────────────────────────────────────────────────
run_analysis <- function(sales, end_inv, beg_inv,
                         LEAD, K, Z, HOLD, ALPHA, TOP_N) {

  # ABC
  abc <- sales %>%
    group_by(Brand) %>%
    summarise(Total_Sales = sum(SalesDollars), .groups = "drop") %>%
    arrange(desc(Total_Sales)) %>%
    mutate(Category      = assign_abc(Total_Sales),
           Cumulative_Pct = cumsum(Total_Sales) / sum(Total_Sales),
           SKU_Pct        = row_number() / n())

  # Turnover
  inv_h <- end_inv %>%
    inner_join(abc %>% select(Brand, Category), by = "Brand") %>%
    mutate(Total_Value = onHand * Price)

  turnover <- inv_h %>%
    group_by(Category) %>%
    summarise(Unique_SKUs=n(), Total_Units=sum(onHand),
              Total_Investment=sum(Total_Value), .groups="drop") %>%
    left_join(abc %>% group_by(Category) %>%
                summarise(Total_Cat_Sales=sum(Total_Sales),.groups="drop"),
              by="Category") %>%
    mutate(Turnover_Ratio = dplyr::if_else(Total_Investment > 0,
                                           Total_Cat_Sales / Total_Investment,
                                           NA_real_),
           Dead_Capital = dplyr::if_else(!is.na(Turnover_Ratio),
                                         Turnover_Ratio < 1, NA))

  # Policy
  class_a <- abc %>% filter(Category == "A") %>% pull(Brand)
  prices  <- beg_inv %>% select(Brand, Price) %>% distinct()

  demand <- sales %>%
    filter(Brand %in% class_a) %>%
    arrange(Brand, SalesDate) %>%
    group_by(Brand, SalesDate) %>%
    summarise(Daily_Qty = sum(SalesQuantity), .groups = "drop") %>%
    group_by(Brand) %>%
    summarise(d=mean(Daily_Qty), sigma=sd(Daily_Qty), .groups="drop") %>%
    mutate(sigma = replace_na(sigma, 0))

  policy <- demand %>%
    left_join(prices, by = "Brand") %>%
    mutate(Price = dplyr::if_else(is.na(Price)|Price<=0, NA_real_, Price),
           L=LEAD, K=K, Z=Z,
           h = (Price * HOLD) / 365,
           Order_Quantity_Q = calc_eoq(d, K, h),
           Safety_Stock     = calc_ss(Z, sigma, L),
           Reorder_Point_s  = calc_rop(d, L, Safety_Stock))

  # SES forecasts
  daily <- sales %>%
    filter(Brand %in% class_a) %>%
    arrange(Brand, SalesDate) %>%
    group_by(Brand, SalesDate) %>%
    summarise(Daily_Qty = sum(SalesQuantity), .groups = "drop")

  forecasts <- daily %>%
    group_by(Brand) %>%
    summarise(ses_out = list(run_ses(Daily_Qty, ALPHA)), .groups = "drop") %>%
    mutate(SES_Forecast = sapply(ses_out, `[[`, "forecast"),
           SES_MAPE     = sapply(ses_out, `[[`, "mape")) %>%
    select(-ses_out)

  policy <- policy %>% left_join(forecasts, by = "Brand")

  # Sensitivity
  sensitivity <- policy %>%
    filter(!is.na(Order_Quantity_Q)) %>%
    select(Brand, d, K, h, Baseline=Order_Quantity_Q) %>%
    mutate(`h +10%`  = calc_eoq(d, K, h*1.10),
           `h +20%`  = calc_eoq(d, K, h*1.20),
           `h -10%`  = calc_eoq(d, K, h*0.90),
           # FIX B1 + B5: Column names now use plain ASCII (Delta_p10, Delta_p20, Delta_m10)
           # to avoid ALL encoding issues on Windows with backtick-quoted Unicode names.
           Delta_p10  = `h +10%`  - Baseline,
           Delta_p20  = `h +20%`  - Baseline,
           Delta_m10  = `h -10%`  - Baseline)

  # Gap / health
  actual <- end_inv %>%
    group_by(Brand) %>%
    summarise(Actual_onHand = sum(onHand), .groups = "drop")

  gap <- policy %>%
    left_join(actual, by = "Brand") %>%
    mutate(Actual_onHand = replace_na(Actual_onHand, 0),
           Status    = label_health(Actual_onHand, Reorder_Point_s, Order_Quantity_Q),
           Stock_Gap = Actual_onHand - Reorder_Point_s)

  # Monthly trend top N
  top_brands <- abc %>% filter(Category=="A") %>%
    arrange(desc(Total_Sales)) %>% slice_head(n=TOP_N) %>% pull(Brand)

  monthly <- sales %>%
    filter(Brand %in% top_brands) %>%
    mutate(Month = as.Date(format(SalesDate, "%Y-%m-01"))) %>%
    group_by(Brand, Month) %>%
    summarise(Monthly_Qty = sum(SalesQuantity), .groups = "drop") %>%
    arrange(Brand, Month) %>%
    group_by(Brand) %>%
    mutate(SES_Fitted = {
      x <- Monthly_Qty; f <- numeric(length(x)); f[1] <- x[1]
      for (i in 2:length(x)) f[i] <- ALPHA*x[i-1] + (1-ALPHA)*f[i-1]; f
    }) %>% ungroup()

  list(abc=abc, turnover=turnover, policy=policy,
       forecasts=forecasts, sensitivity=sensitivity,
       gap=gap, monthly=monthly, class_a=class_a)
}


# ==============================================================================
# REPORT GENERATION — self-contained HTML, no Quarto dependency
# ==============================================================================
generate_report_html <- function(r, params, data_source = "Iowa Liquor Sales 2016") {

  # ── Helpers ──────────────────────────────────────────────────────────────────
  fmt_n   <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
  fmt_d   <- function(x, d = 1) formatC(x, format = "f", digits = d)
  fmt_pct <- function(x, d = 1) paste0(formatC(x * 100, format = "f", digits = d), "%")
  dollar  <- function(x) paste0("$", formatC(round(x, 0), format = "f", digits = 0, big.mark = ","))

  today_str <- format(Sys.Date(), "%d %B %Y")

  # ── Pull KPIs ─────────────────────────────────────────────────────────────────
  gap         <- r$gap
  turnover    <- r$turnover
  forecasts   <- r$forecasts
  abc         <- r$abc
  sensitivity <- r$sensitivity

  n_total     <- nrow(gap)
  n_healthy   <- sum(gap$Status == "Healthy",               na.rm = TRUE)
  n_stockout  <- sum(gap$Status == "URGENT: Stockout Risk", na.rm = TRUE)
  n_overstock <- sum(gap$Status == "Warning: Overstocked",  na.rm = TRUE)
  n_unaudited <- sum(is.na(gap$Status))
  inv_value   <- sum(gap$Actual_onHand * gap$Price, na.rm = TRUE)
  avg_turn_a  <- mean(turnover$Turnover_Ratio[turnover$Category == "A"], na.rm = TRUE)
  avg_mape    <- mean(forecasts$SES_MAPE, na.rm = TRUE)

  n_a_skus     <- sum(abc$Category == "A")
  n_total_skus <- nrow(abc)
  rev_share_a  <- sum(abc$Total_Sales[abc$Category == "A"]) / sum(abc$Total_Sales)
  dead_cats    <- turnover$Category[!is.na(turnover$Dead_Capital) & turnover$Dead_Capital == TRUE]

  # Stockout brands list (top 5)
  urgent_brands <- gap %>%
    filter(Status == "URGENT: Stockout Risk") %>%
    arrange(Stock_Gap) %>%
    slice_head(n = 5) %>%
    pull(Brand)

  # FIX B1+B5: References updated to use ASCII column names Delta_p20 etc.
  avg_delta_20 <- mean(sensitivity$Delta_p20, na.rm = TRUE)

  # ── Interpretation engine ────────────────────────────────────────────────────
  abc_headline <- if (rev_share_a >= 0.7)
    paste0("A small group of ", n_a_skus, " brands accounts for ",
           fmt_pct(rev_share_a), " of total revenue \u2014 strong Pareto concentration.")
  else
    paste0(n_a_skus, " priority brands drive ", fmt_pct(rev_share_a),
           " of total revenue \u2014 moderate concentration.")

  abc_action <- if (rev_share_a >= 0.8)
    "These brands must receive dedicated inventory management attention. Any stockout in this group has an outsized revenue impact compared to the broader portfolio."
  else
    "While revenue is moderately concentrated, the top brands still warrant tighter stock controls and more frequent replenishment reviews than lower-tier lines."

  health_headline <- dplyr::case_when(
    n_stockout == 0  ~ paste0("Inventory health is strong: all ", n_healthy, " audited brands are within safe stock levels."),
    n_stockout <= 3  ~ paste0(n_stockout, " brand(s) require immediate replenishment \u2014 current stock is below the calculated reorder point."),
    n_stockout <= 10 ~ paste0(n_stockout, " brands are at stockout risk, representing a material gap in portfolio coverage that requires urgent action."),
    TRUE             ~ paste0("CRITICAL: ", n_stockout, " brands are below their reorder points. Immediate procurement action is required to prevent service failures.")
  )

  health_action <- if (n_stockout == 0)
    "Continue current replenishment cadence. Monitor reorder points quarterly or when supplier lead times change."
  else
    paste0("Raise purchase orders for the following brands immediately: ",
           if (length(urgent_brands) > 0) paste(urgent_brands, collapse = ", ") else "see detailed table",
           ". Review whether lead time assumptions still reflect current supplier performance.")

  turnover_headline <- if (is.finite(avg_turn_a) && avg_turn_a >= 1.0)
    paste0("Priority brand inventory is cycling efficiently at ", fmt_d(avg_turn_a), "\u00d7 \u2014 capital is not trapped in excess stock.")
  else if (is.finite(avg_turn_a))
    paste0("Priority brand turnover of ", fmt_d(avg_turn_a), "\u00d7 is below the 1.0\u00d7 threshold \u2014 ",
           dollar(inv_value * (1 - avg_turn_a)), " may be tied up in slow-moving stock.")
  else
    "Inventory turnover could not be calculated \u2014 price data may be missing for some brands."

  dead_cap_action <- if (length(dead_cats) > 0)
    paste0("Class ", paste(dead_cats, collapse = " and "), " inventory is turning slower than once per period. ",
           "Options: negotiate return-to-supplier agreements, run targeted promotions to clear slow lines, or reduce future order quantities.")
  else
    "All classes are turning above the dead capital threshold. No immediate action required on working capital."

  forecast_headline <- if (is.finite(avg_mape) && avg_mape <= 20)
    paste0("Demand forecasts are accurate to within ", fmt_d(avg_mape), "% on average \u2014 sufficient confidence for forward planning.")
  else if (is.finite(avg_mape))
    paste0("Average forecast error of ", fmt_d(avg_mape), "% suggests demand variability is high \u2014 safety stock buffers should be reviewed.")
  else
    "Forecast accuracy data is limited \u2014 insufficient historical demand for some brands."

  sensitivity_headline <- if (is.finite(avg_delta_20) && avg_delta_20 < 0)
    paste0("If holding costs rise by 20% \u2014 for example through 3PL rate increases \u2014 optimal order quantities would decrease by ",
           fmt_d(abs(avg_delta_20)), " units on average, reducing individual order sizes but increasing order frequency.")
  else
    "EOQ sensitivity analysis indicates order quantities are relatively stable under holding cost changes."

  # ── Traffic light helper ─────────────────────────────────────────────────────
  tl <- function(status) {
    switch(status,
      "green"  = '<span style="display:inline-block;width:12px;height:12px;border-radius:50%;background:#27AE60;margin-right:6px;vertical-align:middle"></span>',
      "amber"  = '<span style="display:inline-block;width:12px;height:12px;border-radius:50%;background:#F39C12;margin-right:6px;vertical-align:middle"></span>',
      "red"    = '<span style="display:inline-block;width:12px;height:12px;border-radius:50%;background:#C0392B;margin-right:6px;vertical-align:middle"></span>',
      ""
    )
  }

  # FIX B2: Pre-compute all conditional values BEFORE the sprintf() call.
  # In the original, assignment expressions (e.g. kpi_stockout_col <- ...) were
  # placed inside sprintf()'s argument list, which is not valid R syntax and
  # causes "unexpected '<-' in sprintf(...)" parse errors.
  health_status_color <- if (n_stockout == 0) "green" else if (n_stockout <= 3) "amber" else "red"
  turn_color          <- if (is.finite(avg_turn_a) && avg_turn_a >= 1.0) "green" else "amber"
  forecast_color      <- if (is.finite(avg_mape) && avg_mape <= 20) "green" else "amber"

  kpi_stockout_col  <- if (n_stockout  > 0) "#C0392B" else "#27AE60"
  kpi_overstock_col <- if (n_overstock > 0) "#F39C12" else "#27AE60"
  kpi_turn_val      <- if (is.finite(avg_turn_a)) fmt_d(avg_turn_a, 2) else "\u2014"
  kpi_turn_col      <- if (is.finite(avg_turn_a) && avg_turn_a >= 1) "#27AE60" else "#F39C12"
  kpi_mape_val      <- if (is.finite(avg_mape)) paste0(fmt_d(avg_mape, 1), "%")  else "\u2014"
  kpi_mape_col      <- if (is.finite(avg_mape) && avg_mape <= 20) "#27AE60" else "#F39C12"

  forecast_action_txt <- if (is.finite(avg_mape) && avg_mape <= 20)
    "Maintain current forecasting parameters. Review alpha (\u03b1) if demand patterns shift seasonally."
  else
    "Consider collecting longer sales history or adjusting the smoothing weight (\u03b1) for high-variability brands. Larger \u03b1 values (closer to 0.9) react faster to recent changes."

  health_border_col <- if (n_stockout > 0) "#C0392B" else "#27AE60"

  # ── KPI card builder ─────────────────────────────────────────────────────────
  kpi_card <- function(value, label, color = "#1B3A6B") {
    sprintf('<div style="background:#fff;border:1px solid #e8e8e8;border-top:3px solid %s;
border-radius:8px;padding:16px 18px;text-align:center;">
<div style="font-size:1.9rem;font-weight:700;color:%s;line-height:1.1">%s</div>
<div style="font-size:0.72rem;color:#777;text-transform:uppercase;letter-spacing:.05em;margin-top:4px">%s</div>
</div>', color, color, value, label)
  }

  # ── Finding block builder ────────────────────────────────────────────────────
  finding_block <- function(number, title, headline, body, action,
                             status_dot = "green", border = "#1B3A6B") {
    sprintf('
<div style="border-left:4px solid %s;padding:0 0 0 20px;margin-bottom:32px">
  <div style="font-size:0.75rem;color:#888;font-weight:600;letter-spacing:.08em;
              text-transform:uppercase;margin-bottom:4px">Finding %s</div>
  <h3 style="color:#1B3A6B;font-size:1.15rem;margin:0 0 8px">%s%s</h3>
  <p style="color:#333;font-size:0.95rem;line-height:1.7;margin-bottom:12px"><strong>%s</strong></p>
  <p style="color:#555;font-size:0.9rem;line-height:1.7;margin-bottom:12px">%s</p>
  <div style="background:#F2F6FB;border-radius:6px;padding:12px 16px;font-size:0.88rem;color:#1B3A6B">
    <strong>Recommended action:</strong> %s
  </div>
</div>',
      border, number, tl(status_dot), title, headline, body, action)
  }

  # ── Parameter summary table ──────────────────────────────────────────────────
  param_rows <- paste0(
    "<tr><td>Lead time</td><td>", params$LEAD, " days</td></tr>",
    "<tr><td>Order cost (K)</td><td>$", params$K, " per order</td></tr>",
    "<tr><td>Service level (Z)</td><td>", params$Z, " (", round(pnorm(params$Z)*100,1), "%)</td></tr>",
    "<tr><td>Annual holding rate</td><td>", round(params$HOLD * 100), "%</td></tr>",
    "<tr><td>SES smoothing (\u03b1)</td><td>", params$ALPHA, "</td></tr>",
    "<tr><td>Data source</td><td>", data_source, "</td></tr>",
    "<tr><td>Report generated</td><td>", today_str, "</td></tr>"
  )

  # ── Stockout table (top 10 urgent brands) ────────────────────────────────────
  urgent_tbl_rows <- gap %>%
    filter(Status == "URGENT: Stockout Risk") %>%
    arrange(Stock_Gap) %>%
    slice_head(n = 10) %>%
    mutate(
      Gap_Label = paste0(round(Stock_Gap), " units below reorder point"),
      ROP_Label = paste0(round(Reorder_Point_s), " units"),
      OH_Label  = paste0(round(Actual_onHand), " units")
    ) %>%
    { paste0(sprintf(
        '<tr><td style="font-weight:600">%s</td><td>%s</td><td>%s</td>
         <td style="color:#C0392B;font-weight:600">%s</td></tr>',
        .$Brand, .$OH_Label, .$ROP_Label, .$Gap_Label
      ), collapse = "\n") }

  urgent_section <- if (n_stockout > 0) sprintf('
<h2 style="color:#1B3A6B;border-bottom:2px solid #A8C8E8;padding-bottom:8px;margin:40px 0 16px">
  Urgent Action Required \u2014 Stockout Risk Brands</h2>
<p style="color:#C0392B;margin-bottom:16px"><strong>%d brand(s) are currently below their reorder point.
Purchase orders should be raised immediately.</strong></p>
<table style="width:100%%;border-collapse:collapse;font-size:0.88rem">
  <thead><tr style="background:#C0392B;color:white">
    <th style="padding:10px 12px;text-align:left">Brand</th>
    <th style="padding:10px 12px;text-align:left">Current Stock</th>
    <th style="padding:10px 12px;text-align:left">Reorder Point</th>
    <th style="padding:10px 12px;text-align:left">Deficit</th>
  </tr></thead>
  <tbody>%s</tbody>
</table>', n_stockout, urgent_tbl_rows) else
  '<p style="color:#27AE60;padding:12px 16px;background:#EAF3DE;border-radius:6px;margin-top:32px">
  <strong>No stockout risks detected.</strong> All priority brands are within safe stock levels.</p>'

  # ── Pre-build finding blocks (avoids inline expressions inside sprintf args) ──
  # FIX B2 (continued): Build each finding_block() result into a variable first,
  # then pass the variables to sprintf(). This prevents R parse errors that occur
  # when complex expressions appear directly inside sprintf()'s vararg list.
  fb1 <- finding_block("1", "Portfolio Revenue Concentration", abc_headline,
    paste0("Of ", n_total_skus, " brands in the portfolio, ", n_a_skus,
           " are classified as priority (Class A). This group drives ",
           fmt_pct(rev_share_a), " of total revenue, confirming high concentration ",
           "typical of premium product portfolios. The remaining brands contribute ",
           fmt_pct(1 - rev_share_a), " of revenue across a much larger number of lines."),
    abc_action, "green", "#1B3A6B")

  fb2 <- finding_block("2", "Inventory Health Status", health_headline,
    paste0("Of the ", n_total, " priority brands audited: ", n_healthy,
           " are within safe stock levels, ", n_stockout,
           " are below their reorder point (immediate replenishment required), and ",
           n_overstock, " are overstocked (capital may be unnecessarily tied up). ",
           if (n_unaudited > 0)
             paste0(n_unaudited, " brands could not be fully assessed due to missing price data.")
           else ""),
    health_action,
    health_status_color,
    health_border_col)

  fb3 <- finding_block("3", "Inventory Velocity &amp; Working Capital", turnover_headline,
    paste0("The inventory turnover ratio measures how efficiently stock investment is converting ",
           "into sales. A ratio above 1.0 indicates the portfolio value in stock is turning over ",
           "at least once per period. ",
           if (length(dead_cats) > 0)
             paste0("Class ", paste(dead_cats, collapse = " and "),
                    " inventory is turning below this threshold, indicating capital that is cycling ",
                    "slower than it is generating revenue \u2014 commonly referred to as 'dead capital'.")
           else
             "All classes are currently turning above the dead capital threshold."),
    dead_cap_action,
    turn_color, "#2E75B6")

  fb4 <- finding_block("4", "Demand Forecast Accuracy", forecast_headline,
    paste0("Demand forecasts were generated using Simple Exponential Smoothing for each priority brand. ",
           if (is.finite(avg_mape))
             paste0("The average forecast error across Class A brands is ", fmt_d(avg_mape, 1),
                    "%. For context, industry best practice in consumer goods forecasting generally ",
                    "targets MAPE below 20-25% at the SKU level. ",
                    if (avg_mape <= 20) "Current accuracy is within this target range."
                    else "Some brands exceed this threshold and may benefit from additional demand data or model tuning.")
           else
             "Insufficient historical data was available to compute forecast accuracy for all brands."),
    forecast_action_txt,
    forecast_color, "#2E75B6")

  fb5 <- finding_block("5", "Cost Sensitivity &amp; Scenario Planning", sensitivity_headline,
    paste0("This analysis answers a practical operational question: how do our optimal order ",
           "quantities change if storage or warehousing costs increase? ",
           if (is.finite(avg_delta_20) && avg_delta_20 < 0)
             paste0("Under a 20% increase in holding costs, order quantities would decrease by an ",
                    "average of ", fmt_d(abs(avg_delta_20)), " units. This means each individual ",
                    "order would be smaller, but replenishment would need to occur more frequently ",
                    "to maintain the same service level.")
           else
             "Order quantities appear relatively stable across holding cost scenarios."),
    "When negotiating 3PL or warehousing contracts, model the impact on order quantities before agreeing to rate changes. A higher storage rate can increase total procurement and logistics costs even if the per-unit storage rate appears modest.",
    "green", "#2E75B6")

  # ── KPI card values (pre-built) ───────────────────────────────────────────────
  kc1 <- kpi_card(n_total,     "Brands audited",   "#1B3A6B")
  kc2 <- kpi_card(n_healthy,   "Healthy",          "#27AE60")
  kc3 <- kpi_card(n_stockout,  "Stockout risk",    kpi_stockout_col)
  kc4 <- kpi_card(n_overstock, "Overstocked",      kpi_overstock_col)
  kc5 <- kpi_card(kpi_turn_val,"Avg turnover (A)", kpi_turn_col)
  kc6 <- kpi_card(kpi_mape_val,"Avg forecast MAPE",kpi_mape_col)

  # ── Full HTML assembly ────────────────────────────────────────────────────────
  # FIX B2 (final): sprintf() now receives only simple pre-computed variables —
  # no inline assignments, no nested if/else, no function calls with complex args.
  html <- sprintf('<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<meta name="viewport" content="width=device-width,initial-scale=1">
<title>Inventory Health Report \u2014 %s</title>
<style>
  *{box-sizing:border-box;margin:0;padding:0}
  body{font-family:"Segoe UI",Arial,sans-serif;color:#222;background:#f7f9fc;line-height:1.6}
  .page{max-width:960px;margin:0 auto;padding:40px 32px}
  table{border-collapse:collapse;width:100%%}
  th,td{padding:9px 12px;text-align:left;border-bottom:1px solid #eee}
  tbody tr:nth-child(even){background:#f7f9fc}
  @media print{body{background:white}.page{padding:20px}}
</style>
</head>
<body>
<div class="page">

<!-- HEADER -->
<div style="background:#1B3A6B;color:white;padding:36px 40px;border-radius:10px;margin-bottom:36px">
  <div style="font-size:0.8rem;letter-spacing:.1em;text-transform:uppercase;opacity:.7;margin-bottom:6px">
    Confidential \u2014 Management Report</div>
  <h1 style="font-size:1.9rem;font-weight:700;margin-bottom:6px">
    Inventory Optimization &amp; Health Audit</h1>
  <div style="font-size:1rem;opacity:.85">Priority Brand Portfolio &middot; %s</div>
  <div style="margin-top:16px;font-size:0.85rem;opacity:.7">
    Prepared by Hoang Anh Le (Haytham) &nbsp;&middot;&nbsp;
    Master of Business Analytics, University of Auckland &nbsp;&middot;&nbsp; %s</div>
</div>

<!-- EXECUTIVE SUMMARY -->
<h2 style="color:#1B3A6B;border-bottom:2px solid #A8C8E8;padding-bottom:8px;margin-bottom:16px">
  Executive Summary</h2>
<p style="font-size:1rem;color:#444;line-height:1.8;margin-bottom:24px">
This report presents the findings of an inventory health audit conducted on the priority brand
(Class A) portfolio. The analysis covers stock coverage relative to calculated reorder points,
inventory velocity, demand forecasting accuracy, and the financial sensitivity of ordering
decisions to changes in holding costs. All results reflect the parameters set at the time
of report generation.</p>

<!-- KPI GRID -->
<div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(140px,1fr));gap:14px;margin-bottom:36px">
  %s
  %s
  %s
  %s
  %s
  %s
</div>

<!-- FINDINGS -->
<h2 style="color:#1B3A6B;border-bottom:2px solid #A8C8E8;padding-bottom:8px;margin:36px 0 24px">
  Key Findings &amp; Interpretation</h2>

%s
%s
%s
%s
%s

<!-- URGENT TABLE -->
%s

<!-- ASSUMPTIONS -->
<h2 style="color:#1B3A6B;border-bottom:2px solid #A8C8E8;padding-bottom:8px;margin:40px 0 16px">
  Model Assumptions &amp; Parameters</h2>
<p style="color:#555;font-size:0.9rem;margin-bottom:14px">
All inventory policy recommendations (reorder points, order quantities, safety stock levels)
are derived from the following parameters. Changing any of these values will alter the
recommendations accordingly.</p>
<table style="font-size:0.9rem;max-width:500px">
  <thead><tr style="background:#1B3A6B;color:white">
    <th>Parameter</th><th>Value used</th></tr></thead>
  <tbody>%s</tbody>
</table>

<!-- METHODOLOGY NOTE -->
<div style="background:#F2F6FB;border-radius:8px;padding:20px 24px;margin-top:40px;font-size:0.85rem;color:#555">
  <strong style="color:#1B3A6B">Methodology note</strong><br><br>
  <strong>ABC Segmentation</strong> classifies brands by revenue concentration using an algorithmic
  Pareto cut (not a fixed 80/20 rule), ensuring Class A reflects the genuine vital few for this
  specific portfolio. <strong>Reorder points</strong> are calculated as mean daily demand multiplied
  by supplier lead time, plus a safety stock buffer sized to the chosen service level. The
  <strong>Economic Order Quantity</strong> minimises the combined cost of ordering and holding inventory.
  <strong>Demand forecasts</strong> use Simple Exponential Smoothing with a smoothing weight of
  \u03b1=%s, giving greater weight to more recent sales history. Forecast accuracy is reported as
  Mean Absolute Percentage Error (MAPE).
</div>

<!-- FOOTER -->
<div style="margin-top:48px;padding-top:16px;border-top:1px solid #ddd;
            font-size:0.78rem;color:#aaa;display:flex;justify-content:space-between">
  <span>Inventory Optimization &amp; Health Audit &nbsp;&middot;&nbsp; Haytham Le &nbsp;&middot;&nbsp; MBusAnalytics UoA</span>
  <span>%s</span>
</div>

</div>
</body>
</html>',
    today_str,       # <title> date
    data_source,     # header subtitle data source
    today_str,       # header prepared date
    kc1, kc2, kc3, kc4, kc5, kc6,   # 6 KPI cards
    fb1, fb2, fb3, fb4, fb5,         # 5 finding blocks
    urgent_section,  # urgent stockout table (or green banner)
    param_rows,      # assumptions table rows
    params$ALPHA,    # methodology note alpha value
    today_str        # footer date
  )

  html
}

# ── 5. UI ──────────────────────────────────────────────────────────────────────
ui <- bslib::page_navbar(
  title = div(
    span(style="font-weight:600;color:#1B3A6B", "Inventory Optimization"),
    span(style="font-size:13px;color:#666;margin-left:8px", "| Haytham Le \u00b7 MBusAnalytics UoA")
  ),
  theme = bslib::bs_theme(
    version    = 5,
    bootswatch = "cosmo",
    primary    = "#1B3A6B"
  ),
  bg = "white",

  # ── Sidebar (global controls) ────────────────────────────────────────────────
  bslib::nav_panel(
    title = "Overview",
    icon  = bsicons::bs_icon("grid-3x3-gap"),

    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 280,
        title = "Parameters",

        bslib::card(
          bslib::card_header("Supply chain assumptions"),
          sliderInput("lead_time", "Lead time (days)", 1, 30, 7, 1),
          numericInput("order_cost", "Order cost K ($)", 50, 1, 500, 5),
          sliderInput("service_z", "Service level Z",
                      0.842, 2.576, 1.645, 0.001,
                      ticks = FALSE),
          tags$small(class="text-muted",
                     textOutput("service_pct", inline = TRUE))
        ),

        bslib::card(
          bslib::card_header("Forecasting"),
          sliderInput("hold_rate", "Annual holding rate (%)", 5, 50, 20, 5,
                      post = "%"),
          sliderInput("ses_alpha", "\u03b1 (SES weight)", 0.1, 0.9, 0.3, 0.05),
          sliderInput("top_n", "Trend: top N brands", 1, 6, 3, 1)
        ),

        div(style="margin-top:8px",
            downloadButton("dl_report", "Download report (.html)",
                           class = "btn btn-primary w-100"))
      ),

      # KPI row
      bslib::layout_columns(
        col_widths = c(2, 2, 2, 2, 2, 2),
        bslib::value_box(title="Class A brands", value=textOutput("kpi_total"),
                         showcase=bsicons::bs_icon("box-seam"),
                         theme="primary"),
        bslib::value_box(title="Healthy",        value=textOutput("kpi_healthy"),
                         showcase=bsicons::bs_icon("check-circle"),
                         theme="success"),
        bslib::value_box(title="Stockout risk",  value=textOutput("kpi_stockout"),
                         showcase=bsicons::bs_icon("exclamation-triangle"),
                         theme="danger"),
        bslib::value_box(title="Overstocked",    value=textOutput("kpi_overstock"),
                         showcase=bsicons::bs_icon("arrow-up-circle"),
                         theme="warning"),
        bslib::value_box(title="Turnover A",     value=textOutput("kpi_turnover"),
                         showcase=bsicons::bs_icon("arrow-repeat"),
                         theme="secondary"),
        bslib::value_box(title="Avg MAPE",       value=textOutput("kpi_mape"),
                         showcase=bsicons::bs_icon("graph-up"),
                         theme="secondary")
      ),

      # Charts row
      bslib::layout_columns(
        col_widths = c(6, 6),
        bslib::card(bslib::card_header("ABC revenue distribution"),
                    plotlyOutput("plot_abc", height = "320px")),
        bslib::card(bslib::card_header("Pareto cumulative curve"),
                    plotlyOutput("plot_pareto", height = "320px"))
      ),

      bslib::layout_columns(
        col_widths = c(5, 7),
        bslib::card(bslib::card_header("Inventory health audit"),
                    plotlyOutput("plot_health", height = "320px")),
        bslib::card(bslib::card_header("Stock gap distribution"),
                    plotlyOutput("plot_gap", height = "320px"))
      )
    )
  ),

  # ── Forecasting tab ──────────────────────────────────────────────────────────
  bslib::nav_panel(
    title = "Forecasting",
    icon  = bsicons::bs_icon("graph-up-arrow"),

    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(bslib::card_header("SES forecast accuracy (MAPE)"),
                  plotlyOutput("plot_mape", height = "340px")),
      bslib::card(bslib::card_header("Monthly demand trend + SES"),
                  plotlyOutput("plot_trend", height = "340px"))
    ),
    bslib::card(
      bslib::card_header("Forecast table \u2014 all Class A brands"),
      DTOutput("tbl_forecast")
    )
  ),

  # ── EOQ tab ──────────────────────────────────────────────────────────────────
  bslib::nav_panel(
    title = "EOQ & Sensitivity",
    icon  = bsicons::bs_icon("sliders"),

    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(bslib::card_header("EOQ sensitivity to holding cost changes"),
                  plotlyOutput("plot_sensitivity", height = "360px")),
      bslib::card(bslib::card_header("Inventory turnover by class"),
                  plotlyOutput("plot_turnover", height = "360px"))
    ),
    bslib::card(
      bslib::card_header("EOQ sensitivity table"),
      DTOutput("tbl_sensitivity")
    )
  ),

  # ── Health audit tab ─────────────────────────────────────────────────────────
  bslib::nav_panel(
    title = "Health Audit",
    icon  = bsicons::bs_icon("clipboard2-pulse"),

    bslib::card(
      bslib::card_header("Brand-level inventory health \u2014 Class A"),
      DTOutput("tbl_health")
    )
  ),

  # ── Report tab ───────────────────────────────────────────────────────────────
  bslib::nav_panel(
    title = "Report",
    icon  = bsicons::bs_icon("file-earmark-text"),

    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 260,
        title = "Report options",
        bg    = "#f8f9fa",

        bslib::card(
          bslib::card_header("Audience"),
          tags$p(style = "font-size:13px;color:#555;margin-bottom:12px",
            "This report is written for non-technical and corporate audiences. ",
            "No R code, no statistical jargon \u2014 plain business language with clear actions."),
          tags$hr(),
          tags$small(class = "text-muted d-block mb-2", "The report reflects current slider values."),
          actionButton("btn_refresh_report", "Refresh report",
                       class = "btn btn-outline-primary w-100 mb-2",
                       icon  = icon("rotate-right")),
          downloadButton("dl_exec_report", "Download as HTML",
                         class = "btn btn-primary w-100")
        ),

        bslib::card(
          bslib::card_header("What is included"),
          tags$ul(style = "font-size:12px;color:#555;padding-left:16px;margin:0",
            tags$li("Executive summary with 6 KPI metrics"),
            tags$li("5 findings \u2014 each with plain-English headline, interpretation, and recommended action"),
            tags$li("Urgent stockout action table (if any)"),
            tags$li("Model parameters used"),
            tags$li("Methodology note in plain language")
          )
        )
      ),

      # Report preview pane
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          div(style = "display:flex;align-items:center;justify-content:space-between;width:100%",
            span("Live Report Preview"),
            tags$small(class = "text-muted",
                       "Updates automatically when parameters change \u00b7 Use Download button to save")
          )
        ),
        bslib::card_body(
          style = "padding:0;background:#f7f9fc",
          htmlOutput("report_preview")
        )
      )
    )
  ),

  # ── About tab ────────────────────────────────────────────────────────────────
  bslib::nav_panel(
    title = "About",
    icon  = bsicons::bs_icon("info-circle"),

    bslib::card(
      bslib::card_header("Project information"),
      bslib::card_body(
        tags$h4("Inventory Optimization & Health Audit"),
        tags$p(style="color:#555",
          "Built by ", tags$strong("Hoang Anh Le (Haytham)"), " as part of the ",
          tags$strong("Master of Business Analytics"), " programme at the ",
          "University of Auckland (2025\u2013Present). Specialisation: Operations & Supply Chain Management."),
        tags$hr(),
        tags$h5("Framework"),
        tags$ul(
          tags$li(tags$strong("ABC Segmentation"), " \u2014 algorithmic Pareto cut via ABCanalysis"),
          tags$li(tags$strong("Continuous Review (s,Q) Policy"), " \u2014 EOQ + safety stock + reorder point"),
          tags$li(tags$strong("Simple Exponential Smoothing"), " \u2014 per-brand demand forecasting with MAPE"),
          tags$li(tags$strong("Cost Sensitivity Analysis"), " \u2014 EOQ response to holding cost shifts")
        ),
        tags$h5("Dataset"),
        tags$p(tags$a("Iowa Liquor Sales 2016 (Kaggle)",
                      href="https://www.kaggle.com/datasets/residentmario/iowa-liquor-sales",
                      target="_blank"), " \u2014 1M+ transactions. If CSVs are absent, synthetic data is generated automatically."),
        tags$h5("Industry relevance"),
        tags$p("Methodology directly mirrors inventory challenges at wine & beverage distributors (e.g. Delegat Group, Lion, DB Breweries): premium SKU discipline, seasonal demand buffering, dead capital in slow-moving lines."),
        tags$hr(),
        tags$p(style="font-size:13px;color:#888",
          "github.com/HoangAnh-Le \u00b7 linkedin.com/in/hoanganhle-haytham \u00b7 hoanganhle.3004@gmail.com")
      )
    )
  )
)

# ── 6. Server ──────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  # Debounced reactive analysis — withProgress gives user feedback during compute
  raw_res <- reactive({
    req(isTruthy(input$order_cost))   # guard against NA when field is cleared
    withProgress(message = "Running analysis\u2026", value = 0.5, {
      run_analysis(
        DAT$sales, DAT$end_inv, DAT$beg_inv,
        LEAD  = input$lead_time,
        K     = input$order_cost,
        Z     = input$service_z,
        HOLD  = input$hold_rate / 100,
        ALPHA = input$ses_alpha,
        TOP_N = input$top_n
      )
    })
  })
  res <- debounce(raw_res, 400)   # wait 400 ms after last slider change

  # Service level label
  output$service_pct <- renderText({
    paste0("Service level: ", round(pnorm(input$service_z)*100, 1), "%")
  })

  # ── KPIs ─────────────────────────────────────────────────────────────────────
  output$kpi_total    <- renderText(nrow(res()$gap))
  output$kpi_healthy  <- renderText(sum(res()$gap$Status=="Healthy", na.rm=TRUE))
  output$kpi_stockout <- renderText(sum(res()$gap$Status=="URGENT: Stockout Risk", na.rm=TRUE))
  output$kpi_overstock<- renderText(sum(res()$gap$Status=="Warning: Overstocked",  na.rm=TRUE))
  output$kpi_turnover <- renderText({
    v <- mean(res()$turnover$Turnover_Ratio[res()$turnover$Category=="A"], na.rm=TRUE)
    round(v, 2)
  })
  output$kpi_mape <- renderText({
    v <- mean(res()$forecasts$SES_MAPE, na.rm=TRUE)
    paste0(round(v, 1), "%")
  })

  # ── Charts ───────────────────────────────────────────────────────────────────

  # ABC bar (plotly)
  output$plot_abc <- renderPlotly({
    tryCatch({
      d <- res()$abc %>%
        group_by(Category) %>%
        summarise(Revenue=sum(Total_Sales), SKUs=n(), .groups="drop") %>%
        mutate(Share=Revenue/sum(Revenue),
               label=paste0(scales::percent(Share,1),"\n(",SKUs," SKUs)"))

      plot_ly(d, x=~Category, y=~Share, type="bar",
              color=~Category,
              colors=ABC_COLOURS,
              text=~label, textposition="outside",
              hovertemplate=paste0("<b>Class %{x}</b><br>",
                                   "Revenue share: %{y:.1%}<br>",
                                   "<extra></extra>")) %>%
        layout(yaxis=list(tickformat=".0%", title="% of total revenue"),
               xaxis=list(title="ABC Class"),
               showlegend=FALSE,
               paper_bgcolor="white", plot_bgcolor="white",
               font=list(family="Inter, sans-serif"))
    }, error = function(e)
      plotly_empty() %>% layout(title = list(text = paste("Error:", e$message)))
    )
  })

  # Pareto curve (plotly)
  output$plot_pareto <- renderPlotly({
    tryCatch({
      d <- res()$abc %>% arrange(desc(Total_Sales))
      pts <- d %>% group_by(Category) %>% slice_tail(n=1) %>% ungroup() %>%
        filter(Category %in% c("A","B"))

      plot_ly() %>%
        add_trace(data=d, x=~SKU_Pct, y=~Cumulative_Pct,
                  type="scatter", mode="lines",
                  line=list(color=NAVY, width=2),
                  fill="tozeroy", fillcolor="rgba(27,58,107,0.08)",
                  name="Cumulative revenue",
                  hovertemplate="SKUs: %{x:.1%}<br>Revenue: %{y:.1%}<extra></extra>") %>%
        add_segments(x=0, xend=1, y=0, yend=1,
                     line=list(color="#AAA", dash="dash", width=1),
                     name="Equal distribution") %>%
        add_trace(data=pts, x=~SKU_Pct, y=~Cumulative_Pct,
                  type="scatter", mode="markers+text",
                  marker=list(color=RED, size=9),
                  text=~paste0("End of Class ",Category),
                  textposition="top right",
                  textfont=list(size=10, color=NAVY),
                  hovertemplate=paste0("Class %{text}<br>",
                                       "%{x:.1%} SKUs \u2192 %{y:.1%} revenue<extra></extra>")) %>%
        layout(xaxis=list(tickformat=".0%", title="Cumulative % of SKUs"),
               yaxis=list(tickformat=".0%", title="Cumulative % of revenue"),
               showlegend=FALSE,
               paper_bgcolor="white", plot_bgcolor="white",
               font=list(family="Inter, sans-serif"))
    }, error = function(e)
      plotly_empty() %>% layout(title = list(text = paste("Error:", e$message)))
    )
  })

  # Health audit (plotly)
  output$plot_health <- renderPlotly({
    tryCatch({
      d <- res()$gap %>% filter(!is.na(Status)) %>% count(Status)
      d <- d %>% mutate(Status = factor(Status, levels = d$Status[order(d$n)]))

      plot_ly(d, x=~n, y=~Status, type="bar",
              orientation="h",
              color=~Status,
              colors=STATUS_COLOURS,
              text=~n, textposition="outside",
              hovertemplate="<b>%{y}</b>: %{x} brands<extra></extra>") %>%
        layout(xaxis=list(title="Number of brands"),
               yaxis=list(title="", categoryorder="array",
                          categoryarray=levels(d$Status)),
               showlegend=FALSE,
               paper_bgcolor="white", plot_bgcolor="white",
               font=list(family="Inter, sans-serif"))
    }, error = function(e)
      plotly_empty() %>% layout(title = list(text = paste("Error:", e$message)))
    )
  })

  # Stock gap (plotly)
  output$plot_gap <- renderPlotly({
    tryCatch({
      d <- res()$gap %>% filter(!is.na(Status), !is.na(Stock_Gap))

      plot_ly(d, x=~Stock_Gap, color=~Status, colors=STATUS_COLOURS,
              type="histogram", nbinsx=40, opacity=0.85,
              hovertemplate="Gap: %{x}<br>Count: %{y}<extra></extra>") %>%
        add_segments(x=0, xend=0, y=0, yend=1e9,
                     line=list(color="#555", dash="dash", width=1.5),
                     showlegend=FALSE, hoverinfo="skip") %>%
        layout(barmode="overlay",
               xaxis=list(title="Stock gap (actual \u2212 reorder point, units)"),
               yaxis=list(title="Count of brands"),
               paper_bgcolor="white", plot_bgcolor="white",
               font=list(family="Inter, sans-serif"))
    }, error = function(e)
      plotly_empty() %>% layout(title = list(text = paste("Error:", e$message)))
    )
  })

  # MAPE distribution (plotly)
  output$plot_mape <- renderPlotly({
    tryCatch({
      d   <- res()$forecasts %>% filter(!is.na(SES_MAPE))
      avg <- mean(d$SES_MAPE, na.rm=TRUE)

      p <- plot_ly(d, x=~SES_MAPE, type="histogram",
                   nbinsx=30,
                   marker=list(color=NAVY, line=list(color="white",width=1)),
                   hovertemplate="MAPE: %{x:.1f}%%<br>Count: %{y}<extra></extra>")

      if (is.finite(avg)) {
        p <- p %>%
          add_segments(x=avg, xend=avg, y=0, yend=1e9,
                       line=list(color=RED, dash="dash", width=2),
                       name=paste0("Avg MAPE = ", round(avg,1), "%"))
      }

      p %>% layout(
        xaxis=list(title="MAPE (%)", ticksuffix="%"),
        yaxis=list(title="Count of brands"),
        showlegend=TRUE,
        paper_bgcolor="white", plot_bgcolor="white",
        font=list(family="Inter, sans-serif")
      )
    }, error = function(e)
      plotly_empty() %>% layout(title = list(text = paste("Error:", e$message)))
    )
  })

  # Monthly trend (plotly)
  output$plot_trend <- renderPlotly({
    tryCatch({
      d <- res()$monthly

      plot_ly() %>%
        add_trace(data=d, x=~Month, y=~Monthly_Qty, color=~Brand,
                  type="bar", opacity=0.4,
                  hovertemplate="%{x|%b %Y}<br>Actual: %{y:,}<extra>%{fullData.name}</extra>") %>%
        add_trace(data=d, x=~Month, y=~SES_Fitted, color=~Brand,
                  type="scatter", mode="lines+markers",
                  line=list(width=2),
                  hovertemplate="%{x|%b %Y}<br>SES: %{y:.0f}<extra>%{fullData.name}</extra>") %>%
        layout(barmode="group",
               xaxis=list(title="", tickformat="%b"),
               yaxis=list(title="Units sold"),
               paper_bgcolor="white", plot_bgcolor="white",
               font=list(family="Inter, sans-serif"),
               legend=list(orientation="h", y=-0.2))
    }, error = function(e)
      plotly_empty() %>% layout(title = list(text = paste("Error:", e$message)))
    )
  })

  # EOQ sensitivity (plotly)
  output$plot_sensitivity <- renderPlotly({
    tryCatch({
      d <- res()$sensitivity %>%
        select(Brand, Baseline, `h +10%`, `h +20%`) %>%
        pivot_longer(-Brand, names_to="Scenario", values_to="EOQ") %>%
        filter(!is.na(EOQ))

      plot_ly(d, x=~Scenario, y=~EOQ, color=~Scenario,
              colors=c("Baseline"=NAVY,"h +10%"=AMBER,"h +20%"=RED),
              type="box", boxpoints="all", jitter=0.3,
              pointpos=-1.5,
              hovertemplate="<b>%{x}</b><br>EOQ: %{y} units<extra></extra>") %>%
        layout(xaxis=list(title="Holding cost scenario"),
               yaxis=list(title="Economic Order Quantity (units)"),
               showlegend=FALSE,
               paper_bgcolor="white", plot_bgcolor="white",
               font=list(family="Inter, sans-serif"))
    }, error = function(e)
      plotly_empty() %>% layout(title = list(text = paste("Error:", e$message)))
    )
  })

  # Turnover (plotly)
  output$plot_turnover <- renderPlotly({
    tryCatch({
      d <- res()$turnover %>% filter(!is.na(Turnover_Ratio))
      d <- d %>% arrange(Turnover_Ratio) %>%
        mutate(Category = factor(Category, levels = Category))

      plot_ly(d, x=~Category, y=~Turnover_Ratio,
              type="bar", color=~Category,
              colors=ABC_COLOURS,
              hovertemplate="<b>Class %{x}</b><br>Turnover: %{y:.2f}\u00d7<extra></extra>") %>%
        add_segments(x=0.5, xend=length(levels(d$Category))+0.5, y=1, yend=1,
                     line=list(color=RED, dash="dash", width=2),
                     name="Dead capital threshold (1.0\u00d7)") %>%
        layout(xaxis=list(title="ABC Class"),
               yaxis=list(title="Turnover ratio"),
               showlegend=TRUE,
               paper_bgcolor="white", plot_bgcolor="white",
               font=list(family="Inter, sans-serif"))
    }, error = function(e)
      plotly_empty() %>% layout(title = list(text = paste("Error:", e$message)))
    )
  })

  # ── DT Tables ────────────────────────────────────────────────────────────────

  output$tbl_health <- renderDT({
    res()$gap %>%
      filter(!is.na(Status)) %>%
      arrange(Status, Stock_Gap) %>%
      transmute(Brand,
                `Daily demand` = round(d, 1),
                `Safety stock` = Safety_Stock,
                `Reorder point`= Reorder_Point_s,
                `Order qty`    = Order_Quantity_Q,
                `On hand`      = Actual_onHand,
                `Stock gap`    = round(Stock_Gap, 0),
                Status) %>%
      datatable(rownames=FALSE, filter="top",
                extensions="Buttons",
                options=list(pageLength=12, scrollX=TRUE,
                             dom="Bfrtip", buttons=c("csv","excel")),
                class="compact stripe hover") %>%
      formatStyle("Status",
        backgroundColor=styleEqual(
          c("Healthy","URGENT: Stockout Risk","Warning: Overstocked"),
          c("#EAF3DE","#FCEBEB","#FAEEDA"))) %>%
      formatStyle("Stock gap",
        color=styleInterval(0, c(RED, GREEN)))
  })

  output$tbl_forecast <- renderDT({
    res()$forecasts %>%
      arrange(desc(SES_MAPE)) %>%
      transmute(Brand,
                `Next-day forecast` = round(SES_Forecast, 1),
                `MAPE (%)`          = round(SES_MAPE, 1)) %>%
      datatable(rownames=FALSE, filter="top",
                extensions="Buttons",
                options=list(pageLength=12, dom="Bfrtip",
                             buttons=c("csv")),
                class="compact stripe hover") %>%
      formatStyle("MAPE (%)",
        background=styleColorBar(c(0,100), "#B5D4F4"),
        backgroundSize="100% 90%",
        backgroundRepeat="no-repeat",
        backgroundPosition="center")
  })

  # FIX B3+B5: Column names are now plain ASCII (Delta_p10, Delta_p20).
  # The original used Unicode Δ/\u0394 in backtick-quoted column names which
  # causes sourcing failures on Windows due to locale/encoding mismatches.
  # Display labels are renamed inline via transmute() for the DT output.
  output$tbl_sensitivity <- renderDT({
    res()$sensitivity %>%
      transmute(
        Brand,
        Baseline,
        `h +10%`  = `h +10%`,
        `h +20%`  = `h +20%`,
        `D +10%`  = Delta_p10,   # ASCII-safe display label (no Unicode)
        `D +20%`  = Delta_p20
      ) %>%
      mutate(across(where(is.numeric), ~round(.x, 0))) %>%
      datatable(rownames=FALSE, filter="top",
                extensions="Buttons",
                options=list(pageLength=12, scrollX=TRUE,
                             dom="Bfrtip", buttons=c("csv","excel")),
                class="compact stripe hover") %>%
      formatStyle(c("D +10%","D +20%"),
        color=styleInterval(0, c(RED, GREEN)))
  })

  # ── Download report (Quarto .qmd — optional) ─────────────────────────────────
  output$dl_report <- downloadHandler(
    filename = function() {
      paste0("Inventory_Report_", format(Sys.Date(),"%Y%m%d"), ".html")
    },
    content = function(file) {
      qmd_path <- file.path(APP_DIR, "report.qmd")

      if (!file.exists(qmd_path)) {
        writeLines("<h2>report.qmd not found \u2014 place it in the project root.</h2>", file)
        return()
      }

      # FIX B4: Guard against quarto package not being installed.
      # Previously this would crash with "could not find function quarto_render"
      # if quarto was not installed. Now falls back gracefully.
      if (!requireNamespace("quarto", quietly = TRUE)) {
        writeLines(paste0(
          "<h2>quarto package not installed</h2>",
          "<p>Install it with: <code>install.packages('quarto')</code></p>"
        ), file)
        return()
      }

      params_list <- list(
        lead_time  = input$lead_time,
        order_cost = input$order_cost,
        service_z  = input$service_z,
        hold_rate  = input$hold_rate / 100,
        ses_alpha  = input$ses_alpha,
        top_n_trend= input$top_n
      )

      tmp <- tempfile(fileext = ".qmd")
      file.copy(qmd_path, tmp)
      out <- tempfile(fileext = ".html")

      tryCatch({
        quarto::quarto_render(
          input          = tmp,
          output_format  = "html",
          output_file    = out,
          execute_params = params_list
        )
        file.copy(out, file)
      }, error = function(e) {
        writeLines(paste0("<h3>Render error</h3><pre>", e$message, "</pre>"), file)
      })
    }
  )

  # ── Report preview & executive HTML download ─────────────────────────────────
  report_params <- reactive({
    list(
      LEAD  = input$lead_time,
      K     = input$order_cost,
      Z     = input$service_z,
      HOLD  = input$hold_rate / 100,
      ALPHA = input$ses_alpha
    )
  })

  output$report_preview <- renderUI({
    input$btn_refresh_report   # also re-renders on manual refresh

    tryCatch({
      html_str <- generate_report_html(
        r           = res(),
        params      = report_params(),
        data_source = DAT$source
      )
      tags$iframe(
        srcdoc      = html_str,
        style       = "width:100%;height:78vh;border:none;background:white",
        frameborder = "0"
      )
    }, error = function(e) {
      div(class = "alert alert-danger m-3",
          strong("Report generation error: "), e$message)
    })
  })

  output$dl_exec_report <- downloadHandler(
    filename = function()
      paste0("Inventory_Executive_Report_", format(Sys.Date(), "%Y%m%d"), ".html"),
    content  = function(file) {
      tryCatch({
        html_str <- generate_report_html(
          r           = res(),
          params      = report_params(),
          data_source = DAT$source
        )
        writeLines(html_str, file, useBytes = FALSE)
      }, error = function(e) {
        writeLines(paste0("<h2>Error generating report</h2><pre>", e$message, "</pre>"), file)
      })
    }
  )
}

# ── 7. Launch ──────────────────────────────────────────────────────────────────
shinyApp(ui = ui, server = server)
