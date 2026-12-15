# Northwind Traders: Revenue, Discount & Shipping Performance | SQL & R

## Project Overview

This project analyzes revenue, promotional discounts, and shipping performance at Northwind Traders, a sample wholesale food distribution company. A single SQL query combined six relational tables into one dataset of 609,283 line items, which was then cleaned, validated, and analyzed in R.

The objective is to identify the highest-revenue product categories, measure how much revenue depends on discounts, compare shipping carrier performance, and examine the relationship between freight charges and order revenue.

## Tools & Technologies

![SQL](https://img.shields.io/badge/SQL-SQLite-003B57?style=for-the-badge&logo=sqlite&logoColor=white) ![R](https://img.shields.io/badge/R-276DC3?style=for-the-badge&logo=r&logoColor=white) ![tidyverse](https://img.shields.io/badge/tidyverse-1A162D?style=for-the-badge) ![ggplot2](https://img.shields.io/badge/ggplot2-1F6F8B?style=for-the-badge)

* SQL (SQLite, DB Browser for SQLite)
* R and RStudio (tidyverse, scales, gt, ggplot2)
* Data validation and reconciliation
* Long-to-wide data restructuring
* Correlation and linear regression
* Executive reporting

## Project Objectives

* Combine six relational tables into one analysis-ready dataset.
* Identify the product categories that generate the most revenue.
* Measure how much revenue comes from discounted sales.
* Compare on-time and late shipment rates across three carriers.
* Examine the relationship between freight charges and order revenue.

## Dataset Overview

**Source:** Northwind Traders sample relational database (SQLite)

| Item | Value |
|---|---:|
| Tables joined | 6 (Orders, Order Details, Products, Categories, Customers, Shippers) |
| Line items | 609,283 |
| Orders | 16,282 |
| Customers | 93 |
| Products | 77 |
| Product categories | 8 |
| Shipping carriers | 3 |
| Order dates | July 10, 2012 – October 28, 2023 |

The raw data export (about 100 MB) is not included in this repository.

## Project Workflow

1. **SQL extraction:** joined six tables into one dataset with inner and left joins
2. **Import and type checks:** explicit column types and date parsing
3. **Data quality validation:** missing values, duplicates, invalid values, and date order
4. **Calculated variables:** gross revenue, net revenue, discount amount, shipping days
5. **Recoding:** discount tiers (none, 1–10%, above 10%) and delivery status (on time, late, unshipped)
6. **Restructuring:** category-by-discount-tier summary converted to wide format
7. **Order-level analysis:** one row per order so freight is not double-counted
8. **Visualization and reporting:** executive tables, five charts, and a written report

## Data Cleaning & Validation

* **No records were removed.** All 609,283 rows were kept.
* No duplicate rows or duplicate order-product combinations were found.
* No negative prices, invalid quantities, or discounts outside 0–100%.
* 73 line items (21 orders) had no shipped date and were classified as **Unshipped**.
* 13,283 records (about 2.18%) had a missing customer country and were kept, because country was not needed for the main analysis.
* Every summary was reconciled back to the line-item totals, and the project passed **24 of 24** final validation checks.

## Visualizations

### Net Revenue by Product Category

![Net revenue by category](charts/category_revenue_chart.png)

### Promotional Revenue by Product Category

![Promotional revenue by category](charts/promotional_revenue_chart.png)

### Late Shipment Rate by Carrier

![Late shipment rate by carrier](charts/carrier_late_rate_chart.png)

### Average Freight by Carrier

![Average freight by carrier](charts/carrier_freight_chart.png)

### Freight vs. Order Net Revenue

![Freight vs. order revenue](charts/freight_revenue_plot.png)

## Key Findings

### 1. Three categories generate about half of revenue

Total net revenue was **$448.39 million**.

| Category | Net revenue |
|---|---:|
| Beverages | $92.16M |
| Confections | $66.34M |
| Meat/Poultry | $64.88M |
| Dairy Products | $58.02M |
| Condiments | $55.80M |
| Seafood | $49.92M |
| Produce | $32.70M |
| Grains/Cereals | $28.57M |

The top three categories made up **49.82%** of net revenue.

### 2. Discounts play almost no role in revenue

Only **838 of 609,283** line items had a discount. Discounted sales totaled **$515.09K**, just **0.115%** of net revenue. High discounts (above 10%) accounted for $275.63K of that. Beverages had the most high-discount revenue ($58.21K), while Dairy Products had the largest high-discount share of its own revenue (0.095%).

### 3. About one in five shipped orders was late

| Metric | Result |
|---|---:|
| Shipped orders | 16,261 |
| Late orders | 3,542 |
| Late shipment rate | **21.78%** |
| Unshipped orders | 21 |
| Average days to ship | 7.85 |

### 4. Carriers perform almost the same

| Carrier | Shipped orders | Late rate | Avg. freight |
|---|---:|---:|---:|
| Federal Shipping | 5,455 | 21.67% | $248.93 |
| United Package | 5,475 | 21.68% | $248.08 |
| Speedy Express | 5,331 | 22.00% | $249.63 |

Late rates differ by **less than one percentage point**, so the late-shipment problem is not caused by one carrier.

### 5. Freight rises with order size

Freight and order net revenue were strongly correlated (**Pearson r = 0.971, R² = 0.943**). Each additional dollar of freight was associated with about **$115.57** more order revenue. Larger orders likely explain this pattern; it does not mean higher shipping charges increase revenue.

## Business Recommendations

1. **Protect the top three categories.** Keep enough inventory of Beverages, Confections, and Meat/Poultry.
2. **Test discounts before expanding them.** Run discounts on selected products and compare sales and profit margins.
3. **Fix the shipping process, not the carrier.** Track late shipments weekly and review warehouse processing, order size, and destinations, with a first goal of a late rate below 20%.

## Project Limitations

* The analysis shows patterns, not causes.
* The data has no actual delivery dates, product costs, or payments, so "late" means shipped after the required date, not delivered late.
* Profit could not be measured because product costs are not available.
* Records with a missing customer country were kept.

## Skills Demonstrated

* SQL Joins and Data Extraction
* Data Cleaning and Validation in R
* Data Reconciliation and Quality Control
* Feature Engineering and Recoding
* Long-to-Wide Data Restructuring
* Order-Level Aggregation
* Correlation and Regression
* Data Visualization (ggplot2) and Formatted Tables (gt)
* Executive Reporting and Business Recommendations

## Repository Structure

```text
northwind-traders-analytics/
├── scripts/
│   ├── northwind_query.sql         SQL extraction (six-table join)
│   └── northwind_analysis.R        R cleaning, validation, analysis, and charts
├── charts/                         five charts (PNG)
├── results/                        key result tables (CSV) and formatted tables (HTML)
├── report/
│   └── Patel_Northwind_Traders_Executive_Report.pdf
├── Northwind_Term_Project.Rproj
└── README.md
```

## How to Run the Project

1. Open the Northwind SQLite database in DB Browser for SQLite.
2. Run `scripts/northwind_query.sql` and export the result as `northwind_orders_export.csv`.
3. Place the CSV in the project folder next to `Northwind_Term_Project.Rproj`.
4. Open the `.Rproj` file in RStudio and install the packages once: `install.packages(c("tidyverse", "scales", "gt"))`.
5. Run `scripts/northwind_analysis.R`. All results are saved to an `outputs` folder.

## Full Report

The three-page executive report is in [report/Patel_Northwind_Traders_Executive_Report.pdf](report/Patel_Northwind_Traders_Executive_Report.pdf).

## Future Improvements

* Add product costs to measure profit, not only revenue.
* Use actual delivery dates to measure customer-facing delays.
* Test discounts with a controlled experiment.
* Build an interactive dashboard in Power BI or Tableau.

## Author

**Krishita Patel**

Business Analytics Student
The University of Texas at San Antonio (UTSA)
Expected Graduation: May 2027

Aspiring Data Analyst | Business Analyst | Healthcare Analyst | Business Intelligence Analyst

[LinkedIn](https://www.linkedin.com/in/krishitapatel17/) | [GitHub](https://github.com/Krishita177)

*This project was developed for educational and portfolio purposes (BAN 3083 – Programming for Analytics).*
