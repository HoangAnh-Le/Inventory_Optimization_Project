# Data Directory

The raw CSV files are **not included** in this repository due to file size (1M+ rows).

## How to Download

1. Go to [Kaggle — Iowa Liquor Sales](https://www.kaggle.com/datasets/residentmario/iowa-liquor-sales)
2. Download and place these three files here:

| File | Rows | Description |
|---|---|---|
| `SalesFINAL12312016.csv` | 1,048,576+ | Transaction-level sales records |
| `EndInvFINAL12312016.csv` | 224,489 | Ending inventory snapshot (Dec 31, 2016) |
| `BegInvFINAL12312016.csv` | 206,529 | Beginning inventory snapshot |

## Data Dictionary

### SalesFINAL12312016.csv
| Column | Type | Description |
|---|---|---|
| `Brand` | Integer | Brand identifier |
| `Description` | String | Product description |
| `SalesDate` | Date (MM/DD/YYYY) | Transaction date |
| `SalesQuantity` | Integer | Units sold |
| `SalesDollars` | Numeric | Revenue in USD |

### EndInvFINAL12312016.csv / BegInvFINAL12312016.csv
| Column | Type | Description |
|---|---|---|
| `Brand` | Integer | Brand identifier |
| `onHand` | Integer | Units on hand |
| `Price` | Numeric | Unit price in USD |
| `City` | String | Store city (EndInv has some missing values — non-critical) |

## Known Data Quality Notes
- `EndInvFINAL12312016.csv`: Some missing `City` values — retained as non-critical for this analysis
- `BegInvFINAL12312016.csv`: Brand 4202 has 1 missing price record — flagged in script
- If CSVs are absent, the script auto-generates synthetic data for demo purposes
