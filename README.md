# 📦 Inventory Optimization & Health Audit
### Beverage/Liquor Retail | R · ABC Segmentation · EOQ · Demand Forecasting

**Author:** Hoang Anh Le (Haytham)  
**Program:** Master of Business Analytics — University of Auckland (2025–Present)  
**Specialisation:** Operations & Supply Chain Management  
**Contact:** [LinkedIn](https://linkedin.com/in/hoanganhle-haytham) · [Email](mailto:hoanganhle.3004@gmail.com)

---

## 🎯 Project Overview

This project applies core supply chain analytics to a real-world **liquor & beverage retail dataset** (1M+ transactions), addressing challenges directly relevant to wine and beverage distributors:

| Business Problem | Analytical Solution |
|---|---|
| Which SKUs matter most? | ABC Segmentation (Pareto) |
| How much to order & when? | Continuous Review (s, Q) Policy |
| Are we at stockout risk? | Inventory Health Audit |
| What does demand look like tomorrow? | Simple Exponential Smoothing (SES) |
| What if warehousing costs rise 20%? | EOQ Cost Sensitivity Analysis |

---

## 📊 Key Findings

> *(Numbers below reflect the Iowa Liquor dataset — swap in your own CSVs to get live results)*

- **Class A brands** (~20% of SKUs) drive **~80% of revenue** — confirming Pareto principle in beverage retail
- **Dead capital detected** in Class C inventory: turnover ratio < 1, meaning capital cycles slower than once per period
- **EOQ shrinks ~5% for every 10% rise in holding costs** — critical insight for 3PL contract negotiations
- **SES MAPE < 20%** for most Class A brands, indicating reliable short-term demand signals

---

## 🗂️ Project Structure

```
inventory-optimization/
├── R/
│   └── Inventory_Optimization_v3.R   # Main analysis script
├── data/
│   ├── README_data.md                # Data dictionary & download instructions
│   └── (CSVs not included — see instructions below)
├── output/
│   ├── Final_Inventory_Audit_v3.csv
│   ├── KPI_Scorecard_v3.csv
│   ├── EOQ_Sensitivity_v3.csv
│   ├── SES_Forecasts_v3.csv
│   └── *.png                         # Exported charts
└── README.md
```

---

## ⚙️ How to Run

### Option A — With Real Data (Full Iowa Liquor Dataset)

1. Download from Kaggle: [Iowa Liquor Sales](https://www.kaggle.com/datasets/residentmario/iowa-liquor-sales)
2. Place these files in `/data/`:
   - `SalesFINAL12312016.csv`
   - `EndInvFINAL12312016.csv`
   - `BegInvFINAL12312016.csv`
3. Open `R/Inventory_Optimization_v3.R` in RStudio and click **Source**

### Option B — Synthetic Data Demo (No Download Needed)

Simply run the script without placing any CSVs in `/data/`. The script auto-detects missing files and generates a reproducible synthetic dataset (`set.seed(42)`) so all outputs are deterministic.

```r
# Install dependencies (first time only — script handles this automatically)
source("R/Inventory_Optimization_v3.R")
```

---

## 🔧 Tunable Parameters

All assumptions are declared at the top of the script — no hunting through code:

| Parameter | Default | Description |
|---|---|---|
| `LEAD_TIME_DAYS` | 7 | Supplier lead time (days) |
| `ORDER_COST_K` | $50 | Fixed cost per purchase order |
| `SERVICE_LEVEL_Z` | 1.645 | 95% service level z-score |
| `ANNUAL_HOLD_RATE` | 20% | Annual holding cost as % of unit price |
| `SES_ALPHA` | 0.3 | Exponential smoothing weight |

---

## 📈 Methodology

### ABC Segmentation
Uses the `ABCanalysis` package's algorithmic Pareto cut (not a fixed 80/20 rule) to objectively classify brands into A (vital few), B (significant middle), and C (trivial many).

### Continuous Review (s, Q) Policy
- **EOQ** minimises total ordering + holding cost: `Q* = √(2dK/h)`
- **Safety stock** buffers against demand variability: `SS = Z · σ · √L`
- **Reorder point** triggers replenishment: `s = d·L + SS`

### Simple Exponential Smoothing (SES)
Chosen over ARIMA/Prophet because:
- With ~12 months of brand-level data, complex seasonal models risk over-fitting
- SES is interpretable and widely used in S&OP planning
- α = 0.3 weights recent demand ~3× more than observations from 10 periods ago
- MAPE reported per brand for honest forecast accuracy disclosure

### Cost Sensitivity Analysis
Simulates ±10%/20% shifts in holding cost to quantify EOQ impact — a common scenario in inflationary environments or after 3PL contract renegotiations.

---

## 📦 R Packages Used

| Package | Purpose |
|---|---|
| `readr` | Fast CSV ingestion |
| `dplyr` / `tidyr` | Data wrangling |
| `lubridate` | Date handling |
| `ABCanalysis` | Algorithmic Pareto segmentation |
| `ggplot2` | Publication-ready visualisations |
| `plotly` | Interactive charts |
| `DT` | Interactive HTML tables |
| `scales` | Axis formatting |
| `here` | Reproducible file paths |

---

## 📄 Data Source

**Iowa Liquor Sales** — Iowa Department of Commerce (via Kaggle)  
1,048,576+ transaction records · Fiscal Year 2016  
[https://www.kaggle.com/datasets/residentmario/iowa-liquor-sales](https://www.kaggle.com/datasets/residentmario/iowa-liquor-sales)

*Note: This is a public government dataset used here for educational/portfolio purposes.*

---

## 🙏 Acknowledgements

Built as a portfolio project to demonstrate supply chain analytics competency, with particular relevance to beverage distribution and wine industry operations in New Zealand.
