# Install required packages once, if needed:
# install.packages(c("tidyverse", "scales", "gt"))

# ============================================================
# BAN 3083: Programming for Analytics (R, SAS & SQL)
# Term Project: Northwind Traders
# Author: Krishita Patel
# ============================================================

# Project Title:
# Northwind Traders: Revenue, Discount and Shipping
# Performance Analytics

# Objective:
# Analyze promotional discounting, product category revenue,
# and shipping performance using an integrated SQL dataset.

# Dataset:
# northwind_orders_export.csv
# Total line items: 609,283
# Unique orders: 16,282
# Product categories: 8
# Shipping carriers: 3

# ============================================================
# SECTION 1: Environment Setup
# ============================================================

# Load required packages
library(tidyverse)
library(scales)
library(gt)

# Create an output directory if it does not exist
dir.create("outputs", showWarnings = FALSE)

# Verify that the source CSV file exists
stopifnot(file.exists("northwind_orders_export.csv"))

# ============================================================
# SECTION 2: Import Raw Data
# ============================================================

# Import the SQL-exported CSV using a relative file path.
# Explicitly define column types to ensure consistent parsing.
# Import date fields as character values before converting
# them into Date objects.

northwind_raw <- read_csv(
  "northwind_orders_export.csv",
  na = c("", "NA", "NULL"),
  col_types = cols(
    OrderID = col_integer(),
    CustomerID = col_character(),
    CustomerName = col_character(),
    Country = col_character(),
    OrderDate = col_character(),
    RequiredDate = col_character(),
    ShippedDate = col_character(),
    ShipperName = col_character(),
    Freight = col_double(),
    ShipCountry = col_character(),
    ProductID = col_integer(),
    ProductName = col_character(),
    CategoryName = col_character(),
    Discontinued = col_integer(),
    UnitPrice = col_double(),
    Quantity = col_integer(),
    Discount = col_double()
  )
)

# Display dataset dimensions
dim(northwind_raw)

# Display column names
names(northwind_raw)

# Inspect the first six records
head(northwind_raw)

# Inspect the dataset structure and column types
glimpse(northwind_raw)

# Check for CSV parsing problems
problems(northwind_raw)

# ============================================================
# SECTION 3: Date Parsing and Data Type Validation
# ============================================================

# Convert character date columns into Date objects
# using the explicit YYYY-MM-DD format.

northwind_clean <- northwind_raw %>%
  mutate(
    OrderDate = as.Date(
      OrderDate, format = "%Y-%m-%d"
    ),
    RequiredDate = as.Date(
      RequiredDate, format = "%Y-%m-%d"
    ),
    ShippedDate = as.Date(
      ShippedDate, format = "%Y-%m-%d"
    )
  )

# Verify the converted date column types
sapply(
  northwind_clean[c(
    "OrderDate",
    "RequiredDate",
    "ShippedDate"
  )],
  class
)

# Verify numeric column types
sapply(
  northwind_clean[c(
    "UnitPrice",
    "Quantity",
    "Discount",
    "Freight"
  )],
  class
)

# Check for missing values before date conversion
date_missing_before <- sapply(
  northwind_raw[c(
    "OrderDate",
    "RequiredDate",
    "ShippedDate"
  )],
  function(x) sum(is.na(x))
)

# Check for missing values after date conversion
date_missing_after <- sapply(
  northwind_clean[c(
    "OrderDate",
    "RequiredDate",
    "ShippedDate"
  )],
  function(x) sum(is.na(x))
)

# Compare missing values before and after conversion
date_validation <- tibble(
  Date_Column = names(date_missing_before),
  Missing_Before = as.integer(date_missing_before),
  Missing_After = as.integer(date_missing_after),
  New_Missing = Missing_After - Missing_Before
)

print(date_validation)

# Confirm that date conversion introduced no new missing values
stopifnot(all(date_validation$New_Missing == 0))

# Confirm that all required numeric columns are numeric
stopifnot(
  is.numeric(northwind_clean$UnitPrice),
  is.numeric(northwind_clean$Quantity),
  is.numeric(northwind_clean$Discount),
  is.numeric(northwind_clean$Freight)
)

# Verify that no records were lost during conversion
stopifnot(nrow(northwind_clean) == nrow(northwind_raw))

# Inspect the updated dataset structure
glimpse(northwind_clean)

# ============================================================
# SECTION 4: Data Cleaning and Validation
# ============================================================

# ------------------------------------------------------------
# 4.1 Check missing values across all columns
# ------------------------------------------------------------

missing_summary <- tibble(
  Column = names(northwind_clean),
  Missing_Count = colSums(is.na(northwind_clean)),
  Missing_Percentage = round(
    colSums(is.na(northwind_clean)) /
      nrow(northwind_clean) * 100, 4
  )
)

print(missing_summary, n = Inf)

# ------------------------------------------------------------
# 4.2 Check duplicate records
# ------------------------------------------------------------

# Check for completely duplicated rows
duplicate_rows <- sum(duplicated(northwind_clean))

# Check for duplicate OrderID and ProductID combinations
duplicate_order_products <- sum(
  duplicated(
    northwind_clean[c("OrderID", "ProductID")]
  )
)

cat("Duplicate rows:", duplicate_rows, "\n")

cat(
  "Duplicate OrderID-ProductID combinations:",
  duplicate_order_products, "\n"
)

# ------------------------------------------------------------
# 4.3 Verify dataset coverage
# ------------------------------------------------------------

dataset_summary <- northwind_clean %>%
  summarise(
    Total_Line_Items = n(),
    Unique_Orders = n_distinct(OrderID),
    Unique_Customers = n_distinct(CustomerID),
    Unique_Products = n_distinct(ProductID),
    Product_Categories = n_distinct(CategoryName),
    Shipping_Carriers = n_distinct(ShipperName),
    Unshipped_Line_Items = sum(is.na(ShippedDate)),
    Unshipped_Orders = n_distinct(
      OrderID[is.na(ShippedDate)]
    )
  )

print(dataset_summary, width = Inf)

# ------------------------------------------------------------
# 4.4 Check invalid numeric values and date sequences
# ------------------------------------------------------------

quality_checks <- tibble(
  Validation_Check = c(
    "Missing order IDs",
    "Missing product IDs",
    "Missing customer IDs",
    "Missing product categories",
    "Missing shipping carriers",
    "Missing unit prices",
    "Missing quantities",
    "Missing discounts",
    "Missing freight values",
    "Missing order dates",
    "Missing required dates",
    "Negative unit prices",
    "Zero or negative quantities",
    "Discounts outside 0 to 1",
    "Negative freight values",
    "Required date before order date",
    "Shipped date before order date"
  ),
  
  Invalid_Count = c(
    sum(is.na(northwind_clean$OrderID)),
    sum(is.na(northwind_clean$ProductID)),
    sum(is.na(northwind_clean$CustomerID)),
    sum(is.na(northwind_clean$CategoryName)),
    sum(is.na(northwind_clean$ShipperName)),
    sum(is.na(northwind_clean$UnitPrice)),
    sum(is.na(northwind_clean$Quantity)),
    sum(is.na(northwind_clean$Discount)),
    sum(is.na(northwind_clean$Freight)),
    sum(is.na(northwind_clean$OrderDate)),
    sum(is.na(northwind_clean$RequiredDate)),
    
    sum(
      northwind_clean$UnitPrice < 0,
      na.rm = TRUE
    ),
    
    sum(
      northwind_clean$Quantity <= 0,
      na.rm = TRUE
    ),
    
    sum(
      northwind_clean$Discount < 0 |
        northwind_clean$Discount > 1,
      na.rm = TRUE
    ),
    
    sum(
      northwind_clean$Freight < 0,
      na.rm = TRUE
    ),
    
    sum(
      northwind_clean$RequiredDate <
        northwind_clean$OrderDate,
      na.rm = TRUE
    ),
    
    sum(
      northwind_clean$ShippedDate <
        northwind_clean$OrderDate,
      na.rm = TRUE
    )
  )
)

# Display all data quality checks
print(quality_checks, n = Inf)

# ------------------------------------------------------------
# 4.5 Inspect product categories and shipping carriers
# ------------------------------------------------------------

category_counts <- northwind_clean %>%
  count(CategoryName, sort = TRUE)

print(category_counts, n = Inf)

shipper_counts <- northwind_clean %>%
  count(ShipperName, sort = TRUE)

print(shipper_counts, n = Inf)

# ------------------------------------------------------------
# 4.6 Final data quality validation
# ------------------------------------------------------------

stopifnot(
  nrow(problems(northwind_raw)) == 0,
  duplicate_rows == 0,
  duplicate_order_products == 0,
  all(quality_checks$Invalid_Count == 0),
  nrow(northwind_clean) == nrow(northwind_raw)
)

cat("All data quality validation checks passed.\n")

# Export validation results for documentation
write_csv(
  missing_summary,
  "outputs/missing_values_summary.csv"
)

write_csv(
  dataset_summary,
  "outputs/dataset_summary.csv"
)

write_csv(
  quality_checks,
  "outputs/data_quality_checks.csv"
)

# Data quality decisions:
# Country contains 13,283 missing values (approximately 2.18%).
# These records are retained because customer country is not
# required for the primary revenue and shipping analysis.
# ShipCountry is not used to replace missing customer country
# because the two fields represent different business concepts.
#
# ShippedDate contains 73 missing values across 21 orders.
# These records are retained and will be classified as Unshipped.
#
# No records were removed during data preparation.

# ============================================================
# SECTION 5: Create Calculated Variables
# ============================================================

# ------------------------------------------------------------
# 5.1 Calculate revenue and shipping metrics
# ------------------------------------------------------------

northwind_clean <- northwind_clean %>%
  mutate(
    
    # Revenue before promotional discounts
    Gross_Revenue = UnitPrice * Quantity,
    
    # Revenue after promotional discounts
    Net_Revenue = Gross_Revenue * (1 - Discount),
    
    # Monetary value of promotional discounts
    Discount_Amount = Gross_Revenue - Net_Revenue,
    
    # Number of calendar days between ordering and shipping
    # Unshipped orders retain missing shipping durations
    Shipping_Days = as.numeric(
      difftime(
        ShippedDate,
        OrderDate,
        units = "days"
      )
    )
  )

# ------------------------------------------------------------
# 5.2 Inspect calculated variables
# ------------------------------------------------------------

northwind_clean %>%
  select(
    OrderID,
    ProductName,
    UnitPrice,
    Quantity,
    Discount,
    Gross_Revenue,
    Net_Revenue,
    Discount_Amount,
    Shipping_Days
  ) %>%
  head(10) %>%
  print(width = Inf)

# ------------------------------------------------------------
# 5.3 Calculate overall business metrics
# ------------------------------------------------------------

overall_metrics <- northwind_clean %>%
  summarise(
    Total_Line_Items = n(),
    Total_Orders = n_distinct(OrderID),
    
    Total_Gross_Revenue = sum(Gross_Revenue),
    
    Total_Net_Revenue = sum(Net_Revenue),
    
    Total_Discount_Amount = sum(Discount_Amount),
    
    Average_Line_Revenue = mean(Net_Revenue),
    
    Average_Discount_Percentage = mean(Discount) * 100,
    
    Effective_Discount_Percentage =
      sum(Discount_Amount) / sum(Gross_Revenue) * 100,
    
    Average_Shipping_Days_Line_Level =
      mean(Shipping_Days, na.rm = TRUE),
    
    Minimum_Shipping_Days =
      min(Shipping_Days, na.rm = TRUE),
    
    Maximum_Shipping_Days =
      max(Shipping_Days, na.rm = TRUE),
    
    Unshipped_Line_Items = sum(is.na(Shipping_Days))
  )

print(overall_metrics, width = Inf)

# ------------------------------------------------------------
# 5.4 Display formatted business metrics
# ------------------------------------------------------------

cat(
  "Total Gross Revenue:",
  scales::dollar(overall_metrics$Total_Gross_Revenue),
  "\n"
)

cat(
  "Total Net Revenue:",
  scales::dollar(overall_metrics$Total_Net_Revenue),
  "\n"
)

cat(
  "Total Discount Amount:",
  scales::dollar(overall_metrics$Total_Discount_Amount),
  "\n"
)

cat(
  "Average Line Revenue:",
  scales::dollar(overall_metrics$Average_Line_Revenue),
  "\n"
)

cat(
  "Average Discount Percentage:",
  round(overall_metrics$Average_Discount_Percentage, 2),
  "%\n"
)

cat(
  "Effective Discount Percentage:",
  round(overall_metrics$Effective_Discount_Percentage, 2),
  "%\n"
)

cat(
  "Average Shipping Days (Line-Level):",
  round(overall_metrics$Average_Shipping_Days_Line_Level, 2),
  "days\n"
)

# ------------------------------------------------------------
# 5.5 Validate calculated variables
# ------------------------------------------------------------

stopifnot(
  
  # Revenue calculations must not contain missing values
  all(is.finite(northwind_clean$Gross_Revenue)),
  all(is.finite(northwind_clean$Net_Revenue)),
  all(is.finite(northwind_clean$Discount_Amount)),
  
  # Revenue values must be nonnegative
  all(northwind_clean$Gross_Revenue >= 0),
  all(northwind_clean$Net_Revenue >= 0),
  
  # Net revenue cannot exceed gross revenue
  all(
    northwind_clean$Net_Revenue <=
      northwind_clean$Gross_Revenue
  ),
  
  # Discount amounts must be nonnegative
  all(northwind_clean$Discount_Amount >= 0),
  
  # Shipping duration cannot be negative
  all(
    northwind_clean$Shipping_Days >= 0,
    na.rm = TRUE
  ),
  
  # Missing shipping durations must correspond to
  # missing shipping dates
  all(
    is.na(northwind_clean$Shipping_Days) ==
      is.na(northwind_clean$ShippedDate)
  ),
  
  # Revenue reconciliation
  isTRUE(
    all.equal(
      sum(northwind_clean$Gross_Revenue),
      sum(northwind_clean$Net_Revenue) +
        sum(northwind_clean$Discount_Amount)
    )
  ),
  
  # Confirm no records were removed
  nrow(northwind_clean) == nrow(northwind_raw)
)

cat("All calculated variable validation checks passed.\n")

# ------------------------------------------------------------
# 5.6 Export overall business metrics
# ------------------------------------------------------------

write_csv(
  overall_metrics,
  "outputs/overall_business_metrics.csv"
)

# Inspect the updated dataset dimensions
dim(northwind_clean)


# ============================================================
# SECTION 6: Recode Discount Tiers and Delivery Status
# ============================================================

# ------------------------------------------------------------
# 6.1 Create categorical business variables
# ------------------------------------------------------------

northwind_clean <- northwind_clean %>%
  mutate(
    
    # Classify promotional discount levels
    Discount_Tier = case_when(
      Discount == 0 ~ "No Discount",
      Discount > 0 & Discount <= 0.10 ~
        "Low Discount (1%-10%)",
      Discount > 0.10 ~ "High Discount (>10%)",
      TRUE ~ NA_character_
    ),
    
    # Classify shipment timeliness
    Delivery_Status = case_when(
      is.na(ShippedDate) ~ "Unshipped",
      ShippedDate <= RequiredDate ~ "On Time",
      ShippedDate > RequiredDate ~ "Late",
      TRUE ~ NA_character_
    ),
    
    # Establish logical ordering for discount tiers
    Discount_Tier = factor(
      Discount_Tier,
      levels = c(
        "No Discount",
        "Low Discount (1%-10%)",
        "High Discount (>10%)"
      ),
      ordered = TRUE
    ),
    
    # Establish consistent ordering for shipment status
    Delivery_Status = factor(
      Delivery_Status,
      levels = c(
        "On Time",
        "Late",
        "Unshipped"
      )
    )
  )

# ------------------------------------------------------------
# 6.2 Inspect recoded variables
# ------------------------------------------------------------

northwind_clean %>%
  select(
    OrderID,
    ProductName,
    Discount,
    Discount_Tier,
    OrderDate,
    RequiredDate,
    ShippedDate,
    Shipping_Days,
    Delivery_Status
  ) %>%
  head(15) %>%
  print(width = Inf)

# ------------------------------------------------------------
# 6.3 Examine original discount values
# ------------------------------------------------------------

discount_value_distribution <- northwind_clean %>%
  count(Discount, name = "Line_Items") %>%
  mutate(
    Percentage = Line_Items / sum(Line_Items) * 100
  ) %>%
  arrange(Discount)

print(
  discount_value_distribution,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 6.4 Summarize discount tier performance
# ------------------------------------------------------------

discount_tier_summary <- northwind_clean %>%
  group_by(Discount_Tier, .drop = FALSE) %>%
  summarise(
    Total_Line_Items = n(),
    
    Unique_Orders = n_distinct(OrderID),
    
    Total_Gross_Revenue = sum(Gross_Revenue),
    
    Total_Net_Revenue = sum(Net_Revenue),
    
    Total_Discount_Amount = sum(Discount_Amount),
    
    Average_Discount_Percentage =
      mean(Discount) * 100,
    
    Average_Line_Revenue = mean(Net_Revenue),
    
    .groups = "drop"
  ) %>%
  mutate(
    Line_Item_Share_Percentage =
      Total_Line_Items / sum(Total_Line_Items) * 100,
    
    Net_Revenue_Share_Percentage =
      Total_Net_Revenue / sum(Total_Net_Revenue) * 100
  )

print(
  discount_tier_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 6.5 Summarize delivery status at line-item level
# ------------------------------------------------------------

delivery_status_summary <- northwind_clean %>%
  group_by(Delivery_Status, .drop = FALSE) %>%
  summarise(
    Total_Line_Items = n(),
    
    Unique_Orders = n_distinct(OrderID),
    
    Total_Net_Revenue = sum(Net_Revenue),
    
    .groups = "drop"
  ) %>%
  mutate(
    Line_Item_Percentage =
      Total_Line_Items / sum(Total_Line_Items) * 100
  )

print(
  delivery_status_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 6.6 Validate consistency of order-level shipping fields
# ------------------------------------------------------------

# Each order should have consistent shipping information
# across all associated product line items.

order_consistency <- northwind_clean %>%
  group_by(OrderID) %>%
  summarise(
    Status_Count = n_distinct(Delivery_Status),
    Shipper_Count = n_distinct(ShipperName),
    Freight_Count = n_distinct(Freight),
    Order_Date_Count = n_distinct(OrderDate),
    Required_Date_Count = n_distinct(RequiredDate),
    Shipped_Date_Count = n_distinct(ShippedDate),
    .groups = "drop"
  )

inconsistent_orders <- order_consistency %>%
  filter(
    Status_Count != 1 |
      Shipper_Count != 1 |
      Freight_Count != 1 |
      Order_Date_Count != 1 |
      Required_Date_Count != 1 |
      Shipped_Date_Count != 1
  )

cat(
  "Orders with inconsistent shipping information:",
  nrow(inconsistent_orders),
  "\n"
)

stopifnot(nrow(inconsistent_orders) == 0)

# ------------------------------------------------------------
# 6.7 Calculate order-level delivery status
# ------------------------------------------------------------

# Use one record per order to avoid counting orders
# multiple times because they contain several products.

order_delivery_summary <- northwind_clean %>%
  distinct(OrderID, Delivery_Status) %>%
  count(
    Delivery_Status,
    name = "Total_Orders",
    .drop = FALSE
  ) %>%
  mutate(
    Order_Percentage =
      Total_Orders / sum(Total_Orders) * 100
  )

print(
  order_delivery_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 6.8 Calculate order-level shipment performance
# ------------------------------------------------------------

shipment_metrics <- northwind_clean %>%
  distinct(OrderID, Delivery_Status, Shipping_Days) %>%
  summarise(
    Total_Orders = n(),
    
    Shipped_Orders =
      sum(Delivery_Status != "Unshipped"),
    
    On_Time_Orders =
      sum(Delivery_Status == "On Time"),
    
    Late_Orders =
      sum(Delivery_Status == "Late"),
    
    Unshipped_Orders =
      sum(Delivery_Status == "Unshipped"),
    
    On_Time_Rate_Percentage =
      On_Time_Orders / Shipped_Orders * 100,
    
    Late_Rate_Percentage =
      Late_Orders / Shipped_Orders * 100,
    
    Late_Rate_All_Orders_Percentage =
      Late_Orders / Total_Orders * 100,
    
    Unshipped_Rate_Percentage =
      Unshipped_Orders / Total_Orders * 100,
    
    Average_Shipping_Days_Order_Level =
      mean(Shipping_Days, na.rm = TRUE)
  )

print(shipment_metrics, width = Inf)

# ------------------------------------------------------------
# 6.9 Validate recoded variables
# ------------------------------------------------------------

stopifnot(
  
  # All records must have valid classifications
  !anyNA(northwind_clean$Discount_Tier),
  !anyNA(northwind_clean$Delivery_Status),
  
  # Validate the three discount tier conditions
  all(
    northwind_clean$Discount[
      northwind_clean$Discount_Tier == "No Discount"
    ] == 0
  ),
  
  all(
    northwind_clean$Discount[
      northwind_clean$Discount_Tier ==
        "Low Discount (1%-10%)"
    ] > 0 &
      northwind_clean$Discount[
        northwind_clean$Discount_Tier ==
          "Low Discount (1%-10%)"
      ] <= 0.10
  ),
  
  all(
    northwind_clean$Discount[
      northwind_clean$Discount_Tier ==
        "High Discount (>10%)"
    ] > 0.10
  ),
  
  # Validate shipment status classifications
  all(
    (northwind_clean$Delivery_Status == "Unshipped") ==
      is.na(northwind_clean$ShippedDate)
  ),
  
  all(
    northwind_clean$ShippedDate[
      northwind_clean$Delivery_Status == "On Time"
    ] <=
      northwind_clean$RequiredDate[
        northwind_clean$Delivery_Status == "On Time"
      ]
  ),
  
  all(
    northwind_clean$ShippedDate[
      northwind_clean$Delivery_Status == "Late"
    ] >
      northwind_clean$RequiredDate[
        northwind_clean$Delivery_Status == "Late"
      ]
  ),
  
  # Reconcile line-item counts
  sum(discount_tier_summary$Total_Line_Items) ==
    nrow(northwind_clean),
  
  sum(delivery_status_summary$Total_Line_Items) ==
    nrow(northwind_clean),
  
  # Reconcile unique order counts
  sum(order_delivery_summary$Total_Orders) ==
    n_distinct(northwind_clean$OrderID),
  
  # Reconcile shipment status totals
  shipment_metrics$On_Time_Orders +
    shipment_metrics$Late_Orders +
    shipment_metrics$Unshipped_Orders ==
    shipment_metrics$Total_Orders,
  
  # Reconcile net revenue across discount tiers
  isTRUE(
    all.equal(
      sum(discount_tier_summary$Total_Net_Revenue),
      sum(northwind_clean$Net_Revenue)
    )
  ),
  
  # Confirm that no records were removed
  nrow(northwind_clean) == nrow(northwind_raw)
)

cat("All categorical recoding validation checks passed.\n")

# ------------------------------------------------------------
# 6.10 Export categorical analysis results
# ------------------------------------------------------------

write_csv(
  discount_value_distribution,
  "outputs/discount_value_distribution.csv"
)

write_csv(
  discount_tier_summary,
  "outputs/discount_tier_summary.csv"
)

write_csv(
  delivery_status_summary,
  "outputs/delivery_status_summary.csv"
)

write_csv(
  order_delivery_summary,
  "outputs/order_delivery_summary.csv"
)

write_csv(
  shipment_metrics,
  "outputs/shipment_metrics.csv"
)

# Inspect the updated dataset
dim(northwind_clean)

glimpse(northwind_clean)


# ============================================================
# SECTION 7: Restructure Data into Wide Format
# ============================================================

# ------------------------------------------------------------
# 7.1 Aggregate revenue by category and discount tier
# ------------------------------------------------------------

category_discount_long <- northwind_clean %>%
  group_by(CategoryName, Discount_Tier) %>%
  summarise(
    Total_Line_Items = n(),
    
    Unique_Orders = n_distinct(OrderID),
    
    Total_Gross_Revenue = sum(Gross_Revenue),
    
    Total_Net_Revenue = sum(Net_Revenue),
    
    Total_Discount_Amount = sum(Discount_Amount),
    
    Average_Discount_Percentage = mean(Discount) * 100,
    
    Average_Line_Revenue = mean(Net_Revenue),
    
    Average_Shipping_Days = if (
      all(is.na(Shipping_Days))
    ) {
      NA_real_
    } else {
      mean(Shipping_Days, na.rm = TRUE)
    },
    
    Shipped_Orders = n_distinct(
      OrderID[Delivery_Status != "Unshipped"]
    ),
    
    Late_Orders = n_distinct(
      OrderID[Delivery_Status == "Late"]
    ),
    
    .groups = "drop"
  ) %>%
  mutate(
    Late_Rate_Percentage = if_else(
      Shipped_Orders > 0,
      Late_Orders / Shipped_Orders * 100,
      NA_real_
    )
  ) %>%
  arrange(CategoryName, Discount_Tier)

print(
  category_discount_long,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 7.2 Restructure net revenue into wide format
# ------------------------------------------------------------

# Convert discount tier values into separate columns.
# Missing category-tier combinations receive zero revenue.

category_discount_wide <- category_discount_long %>%
  select(
    CategoryName,
    Discount_Tier,
    Total_Net_Revenue
  ) %>%
  pivot_wider(
    names_from = Discount_Tier,
    values_from = Total_Net_Revenue,
    names_expand = TRUE,
    values_fill = 0
  ) %>%
  rename(
    No_Discount_Revenue = `No Discount`,
    Low_Discount_Revenue = `Low Discount (1%-10%)`,
    High_Discount_Revenue = `High Discount (>10%)`
  )

print(
  category_discount_wide,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 7.3 Calculate category-level business metrics
# ------------------------------------------------------------

category_summary <- northwind_clean %>%
  group_by(CategoryName) %>%
  summarise(
    Total_Line_Items = n(),
    
    Unique_Orders = n_distinct(OrderID),
    
    Total_Gross_Revenue = sum(Gross_Revenue),
    
    Total_Net_Revenue = sum(Net_Revenue),
    
    Total_Discount_Amount = sum(Discount_Amount),
    
    Average_Discount_Percentage = mean(Discount) * 100,
    
    Average_Line_Revenue = mean(Net_Revenue),
    
    Average_Shipping_Days = if (
      all(is.na(Shipping_Days))
    ) {
      NA_real_
    } else {
      mean(Shipping_Days, na.rm = TRUE)
    },
    
    Shipped_Orders = n_distinct(
      OrderID[Delivery_Status != "Unshipped"]
    ),
    
    Late_Orders = n_distinct(
      OrderID[Delivery_Status == "Late"]
    ),
    
    .groups = "drop"
  ) %>%
  mutate(
    Late_Rate_Percentage = if_else(
      Shipped_Orders > 0,
      Late_Orders / Shipped_Orders * 100,
      NA_real_
    )
  )

print(
  category_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 7.4 Combine category metrics with wide-format revenue
# ------------------------------------------------------------

category_final_summary <- category_summary %>%
  left_join(
    category_discount_wide,
    by = "CategoryName"
  ) %>%
  mutate(
    
    # Combined revenue from promotional transactions
    Promotional_Revenue =
      Low_Discount_Revenue + High_Discount_Revenue,
    
    # Percentage of category revenue from promotions
    Promotional_Revenue_Share = if_else(
      Total_Net_Revenue > 0,
      Promotional_Revenue / Total_Net_Revenue * 100,
      NA_real_
    ),
    
    # Percentage of category revenue from high discounts
    High_Discount_Revenue_Share = if_else(
      Total_Net_Revenue > 0,
      High_Discount_Revenue / Total_Net_Revenue * 100,
      NA_real_
    ),
    
    # Contribution to overall company net revenue
    Category_Revenue_Share =
      Total_Net_Revenue / sum(Total_Net_Revenue) * 100
  ) %>%
  arrange(desc(Total_Net_Revenue))

print(
  category_final_summary,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 7.5 Identify the highest-revenue product categories
# ------------------------------------------------------------

top_revenue_categories <- category_final_summary %>%
  select(
    CategoryName,
    Total_Net_Revenue,
    Category_Revenue_Share
  ) %>%
  arrange(desc(Total_Net_Revenue)) %>%
  slice_head(n = 3)

cat("\nTop 3 categories by net revenue:\n")

print(
  top_revenue_categories,
  width = Inf
)

# ------------------------------------------------------------
# 7.6 Identify categories generating high-discount revenue
# ------------------------------------------------------------

top_high_discount_categories <- category_final_summary %>%
  select(
    CategoryName,
    Total_Net_Revenue,
    High_Discount_Revenue,
    High_Discount_Revenue_Share
  ) %>%
  arrange(desc(High_Discount_Revenue))

cat("\nCategories ranked by high-discount revenue:\n")

print(
  top_high_discount_categories,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 7.7 Identify categories most reliant on high discounts
# ------------------------------------------------------------

high_discount_reliance <- category_final_summary %>%
  select(
    CategoryName,
    Total_Net_Revenue,
    High_Discount_Revenue,
    High_Discount_Revenue_Share
  ) %>%
  arrange(desc(High_Discount_Revenue_Share))

cat("\nCategories ranked by high-discount revenue share:\n")

print(
  high_discount_reliance,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 7.8 Examine category-level shipment performance
# ------------------------------------------------------------

category_shipping_performance <- category_final_summary %>%
  select(
    CategoryName,
    Unique_Orders,
    Shipped_Orders,
    Late_Orders,
    Late_Rate_Percentage,
    Average_Shipping_Days
  ) %>%
  arrange(desc(Late_Rate_Percentage))

cat("\nCategory-level shipment performance:\n")

print(
  category_shipping_performance,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 7.9 Validate wide-format transformation
# ------------------------------------------------------------

stopifnot(
  
  # Each product category appears exactly once
  nrow(category_discount_wide) ==
    n_distinct(northwind_clean$CategoryName),
  
  nrow(category_final_summary) ==
    n_distinct(northwind_clean$CategoryName),
  
  !anyDuplicated(category_final_summary$CategoryName),
  
  # All three discount revenue columns exist
  all(
    c(
      "No_Discount_Revenue",
      "Low_Discount_Revenue",
      "High_Discount_Revenue"
    ) %in% names(category_discount_wide)
  ),
  
  # No missing values in wide-format revenue columns
  !anyNA(category_discount_wide),
  
  # Reconcile total line items
  sum(category_discount_long$Total_Line_Items) ==
    nrow(northwind_clean),
  
  sum(category_final_summary$Total_Line_Items) ==
    nrow(northwind_clean),
  
  # Reconcile total category revenue
  isTRUE(
    all.equal(
      sum(category_final_summary$Total_Net_Revenue),
      sum(northwind_clean$Net_Revenue)
    )
  ),
  
  # Reconcile discount tier revenue within each category
  isTRUE(
    all.equal(
      category_final_summary$Total_Net_Revenue,
      
      category_final_summary$No_Discount_Revenue +
        category_final_summary$Low_Discount_Revenue +
        category_final_summary$High_Discount_Revenue
    )
  ),
  
  # Category revenue shares must total 100 percent
  isTRUE(
    all.equal(
      sum(category_final_summary$Category_Revenue_Share),
      100
    )
  ),
  
  # Late orders cannot exceed shipped orders
  all(
    category_final_summary$Late_Orders <=
      category_final_summary$Shipped_Orders
  ),
  
  # Confirm original dataset remains unchanged
  nrow(northwind_clean) == nrow(northwind_raw)
)

cat("All wide-format transformation validation checks passed.\n")

# ------------------------------------------------------------
# 7.10 Export category-level analysis results
# ------------------------------------------------------------

write_csv(
  category_discount_long,
  "outputs/category_discount_long.csv"
)

write_csv(
  category_discount_wide,
  "outputs/category_discount_wide.csv"
)

write_csv(
  category_final_summary,
  "outputs/category_final_summary.csv"
)

write_csv(
  top_revenue_categories,
  "outputs/top_revenue_categories.csv"
)

write_csv(
  top_high_discount_categories,
  "outputs/top_high_discount_categories.csv"
)

write_csv(
  high_discount_reliance,
  "outputs/high_discount_reliance.csv"
)

write_csv(
  category_shipping_performance,
  "outputs/category_shipping_performance.csv"
)

# ------------------------------------------------------------
# 7.11 Inspect final dataset dimensions
# ------------------------------------------------------------

cat("\nLong-format dataset dimensions:\n")
dim(category_discount_long)

cat("\nWide-format dataset dimensions:\n")
dim(category_discount_wide)

cat("\nFinal category summary dimensions:\n")
dim(category_final_summary)

cat("\nCleaned transaction dataset dimensions:\n")
dim(northwind_clean)


# ============================================================
# SECTION 8: Final Data Preparation Verification
# ============================================================

# ------------------------------------------------------------
# 8.1 Define required analytical variables
# ------------------------------------------------------------

required_variables <- c(
  "OrderID",
  "CustomerID",
  "CustomerName",
  "Country",
  "OrderDate",
  "RequiredDate",
  "ShippedDate",
  "ShipperName",
  "Freight",
  "ProductName",
  "CategoryName",
  "UnitPrice",
  "Quantity",
  "Discount",
  "Gross_Revenue",
  "Net_Revenue",
  "Discount_Amount",
  "Shipping_Days",
  "Discount_Tier",
  "Delivery_Status"
)

# ------------------------------------------------------------
# 8.2 Perform comprehensive final validation
# ------------------------------------------------------------

final_validation <- tibble(
  
  Validation_Check = c(
    "All required variables exist",
    "Original row count preserved",
    "Expected cleaned column count",
    "Expected unique order count",
    "Expected product category count",
    "Expected shipping carrier count",
    "No duplicate records",
    "No duplicate order-product combinations",
    "No CSV parsing problems",
    "All date conversions successful",
    "All numeric quality checks passed",
    "No missing discount classifications",
    "No missing shipment classifications",
    "Consistent order-level shipping information",
    "Gross and net revenue reconciliation",
    "Discount tier revenue reconciliation",
    "Category revenue reconciliation",
    "Category line-item reconciliation",
    "Wide-format category count",
    "Category revenue shares total 100 percent",
    "Shipment status totals reconcile"
  ),
  
  Passed = c(
    
    all(
      required_variables %in% names(northwind_clean)
    ),
    
    nrow(northwind_clean) == nrow(northwind_raw),
    
    ncol(northwind_clean) == 23,
    
    n_distinct(northwind_clean$OrderID) == 16282,
    
    n_distinct(northwind_clean$CategoryName) == 8,
    
    n_distinct(northwind_clean$ShipperName) == 3,
    
    sum(duplicated(northwind_clean)) == 0,
    
    sum(
      duplicated(
        northwind_clean[c("OrderID", "ProductID")]
      )
    ) == 0,
    
    nrow(problems(northwind_raw)) == 0,
    
    all(date_validation$New_Missing == 0),
    
    all(quality_checks$Invalid_Count == 0),
    
    !anyNA(northwind_clean$Discount_Tier),
    
    !anyNA(northwind_clean$Delivery_Status),
    
    nrow(inconsistent_orders) == 0,
    
    isTRUE(
      all.equal(
        sum(northwind_clean$Gross_Revenue),
        sum(northwind_clean$Net_Revenue) +
          sum(northwind_clean$Discount_Amount)
      )
    ),
    
    isTRUE(
      all.equal(
        sum(discount_tier_summary$Total_Net_Revenue),
        sum(northwind_clean$Net_Revenue)
      )
    ),
    
    isTRUE(
      all.equal(
        sum(category_final_summary$Total_Net_Revenue),
        sum(northwind_clean$Net_Revenue)
      )
    ),
    
    sum(category_final_summary$Total_Line_Items) ==
      nrow(northwind_clean),
    
    nrow(category_discount_wide) == 8,
    
    isTRUE(
      all.equal(
        sum(category_final_summary$Category_Revenue_Share),
        100
      )
    ),
    
    sum(order_delivery_summary$Total_Orders) ==
      n_distinct(northwind_clean$OrderID)
  )
  
) %>%
  mutate(
    Status = if_else(Passed, "PASS", "FAIL")
  )

print(
  final_validation,
  n = Inf,
  width = Inf
)

# Stop execution if any validation check fails
stopifnot(all(final_validation$Passed))

# ------------------------------------------------------------
# 8.3 Summarize final validation results
# ------------------------------------------------------------

validation_summary <- final_validation %>%
  summarise(
    Total_Checks = n(),
    Passed_Checks = sum(Passed),
    Failed_Checks = sum(!Passed),
    Success_Rate = mean(Passed) * 100
  )

print(validation_summary, width = Inf)

# ------------------------------------------------------------
# 8.4 Create final dataset overview
# ------------------------------------------------------------

final_dataset_overview <- tibble(
  
  Original_Rows = nrow(northwind_raw),
  
  Original_Columns = ncol(northwind_raw),
  
  Cleaned_Rows = nrow(northwind_clean),
  
  Cleaned_Columns = ncol(northwind_clean),
  
  Records_Removed =
    nrow(northwind_raw) - nrow(northwind_clean),
  
  Variables_Added =
    ncol(northwind_clean) - ncol(northwind_raw),
  
  Unique_Orders =
    n_distinct(northwind_clean$OrderID),
  
  Unique_Customers =
    n_distinct(northwind_clean$CustomerID),
  
  Unique_Products =
    n_distinct(northwind_clean$ProductID),
  
  Product_Categories =
    n_distinct(northwind_clean$CategoryName),
  
  Shipping_Carriers =
    n_distinct(northwind_clean$ShipperName),
  
  Earliest_Order_Date =
    min(northwind_clean$OrderDate),
  
  Latest_Order_Date =
    max(northwind_clean$OrderDate)
)

print(final_dataset_overview, width = Inf)

# ------------------------------------------------------------
# 8.5 Export the final cleaned dataset
# ------------------------------------------------------------

# CSV format for portability and external analysis
write_csv(
  northwind_clean,
  "outputs/northwind_cleaned.csv"
)

# RDS format preserves R-specific data types,
# including Date objects and ordered factors
saveRDS(
  northwind_clean,
  "outputs/northwind_cleaned.rds"
)

# ------------------------------------------------------------
# 8.6 Export final validation documentation
# ------------------------------------------------------------

write_csv(
  final_validation,
  "outputs/final_validation.csv"
)

write_csv(
  validation_summary,
  "outputs/validation_summary.csv"
)

write_csv(
  final_dataset_overview,
  "outputs/final_dataset_overview.csv"
)

# ------------------------------------------------------------
# 8.7 Verify exported files
# ------------------------------------------------------------

required_output_files <- c(
  "outputs/northwind_cleaned.csv",
  "outputs/northwind_cleaned.rds",
  "outputs/final_validation.csv",
  "outputs/validation_summary.csv",
  "outputs/final_dataset_overview.csv"
)

stopifnot(
  all(file.exists(required_output_files))
)

# Confirm that the saved RDS dataset matches
# the original cleaned R dataset

stopifnot(
  identical(
    readRDS("outputs/northwind_cleaned.rds"),
    northwind_clean
  )
)

# ------------------------------------------------------------
# 8.8 Display final completion message
# ------------------------------------------------------------

cat("\n========================================\n")
cat("PHASE 2: DATA PREPARATION COMPLETE\n")
cat("========================================\n")

cat(
  "Validation checks passed:",
  sum(final_validation$Passed),
  "out of",
  nrow(final_validation),
  "\n"
)

cat(
  "Final dataset:",
  nrow(northwind_clean),
  "rows and",
  ncol(northwind_clean),
  "columns\n"
)

cat(
  "Total net revenue:",
  scales::dollar(sum(northwind_clean$Net_Revenue)),
  "\n"
)

cat("All required output files saved successfully.\n")
cat("Dataset ready for executive visualizations.\n")
cat("========================================\n")


# ============================================================
# PHASE 3: EXECUTIVE VISUALIZATIONS
# ============================================================

# ============================================================
# SECTION 9: Professional Executive Summary Table
# ============================================================

# ------------------------------------------------------------
# 9.1 Prepare executive summary table data
# ------------------------------------------------------------

executive_table_data <- category_final_summary %>%
  select(
    CategoryName,
    Total_Line_Items,
    Total_Gross_Revenue,
    Total_Net_Revenue,
    Average_Discount_Percentage,
    Average_Shipping_Days,
    No_Discount_Revenue,
    Low_Discount_Revenue,
    High_Discount_Revenue
  ) %>%
  arrange(desc(Total_Net_Revenue))

print(
  executive_table_data,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 9.2 Create a professional formatted table
# ------------------------------------------------------------

executive_summary_table <- executive_table_data %>%
  gt(rowname_col = "CategoryName") %>%
  
  tab_header(
    title = md("**Northwind Traders**"),
    subtitle = "Product Category Revenue and Shipping Performance"
  ) %>%
  
  tab_stubhead(
    label = "Product Category"
  ) %>%
  
  tab_spanner(
    label = "Revenue Performance",
    columns = c(
      Total_Gross_Revenue,
      Total_Net_Revenue
    )
  ) %>%
  
  tab_spanner(
    label = "Net Revenue by Discount Tier",
    columns = c(
      No_Discount_Revenue,
      Low_Discount_Revenue,
      High_Discount_Revenue
    )
  ) %>%
  
  cols_label(
    Total_Line_Items = "Line Items",
    Total_Gross_Revenue = "Gross Revenue",
    Total_Net_Revenue = "Net Revenue",
    Average_Discount_Percentage = "Avg. Discount",
    Average_Shipping_Days = "Avg. Ship Days",
    No_Discount_Revenue = "No Discount",
    Low_Discount_Revenue = "Low Discount",
    High_Discount_Revenue = "High Discount"
  ) %>%
  
  fmt_number(
    columns = Total_Line_Items,
    decimals = 0,
    use_seps = TRUE
  ) %>%
  
  fmt_currency(
    columns = c(
      Total_Gross_Revenue,
      Total_Net_Revenue,
      No_Discount_Revenue,
      Low_Discount_Revenue,
      High_Discount_Revenue
    ),
    currency = "USD",
    decimals = 0
  ) %>%
  
  fmt_percent(
    columns = Average_Discount_Percentage,
    decimals = 3,
    scale_values = FALSE
  ) %>%
  
  fmt_number(
    columns = Average_Shipping_Days,
    decimals = 2
  ) %>%
  
  # Highlight the highest-revenue category
  tab_style(
    style = list(
      cell_fill(color = "#E8F1F8"),
      cell_text(weight = "bold")
    ),
    locations = list(
      cells_body(rows = 1),
      cells_stub(rows = 1)
    )
  ) %>%
  
  # Format column headings
  tab_style(
    style = list(
      cell_fill(color = "#17365D"),
      cell_text(
        color = "white",
        weight = "bold"
      )
    ),
    locations = cells_column_labels()
  ) %>%
  
  tab_style(
    style = list(
      cell_fill(color = "#17365D"),
      cell_text(
        color = "white",
        weight = "bold"
      )
    ),
    locations = cells_column_spanners()
  ) %>%
  
  opt_row_striping() %>%
  
  tab_options(
    table.font.names = "Arial",
    table.font.size = px(12),
    heading.title.font.size = px(22),
    heading.subtitle.font.size = px(14),
    data_row.padding = px(8),
    table.width = pct(100),
    heading.align = "left"
  ) %>%
  
  tab_source_note(
    source_note = paste(
      "Source: Northwind Traders SQL database.",
      "Analysis period: July 10, 2012 - October 28, 2023."
    )
  ) %>%
  
  tab_source_note(
    source_note = paste(
      "Notes: Revenue is calculated at the line-item level.",
      "Net revenue is gross revenue less discounts and includes unshipped orders.",
      "Average shipping days excludes unshipped records."
    )
  ) %>%
  
  tab_source_note(
    source_note = paste(
      "Discount tiers: No Discount = 0%;",
      "Low Discount = greater than 0% through 10%;",
      "High Discount = greater than 10%."
    )
  )

# Display the executive summary table
executive_summary_table

# ------------------------------------------------------------
# 9.3 Prepare supporting category-tier metrics
# ------------------------------------------------------------

supporting_table_data <- category_discount_long %>%
  select(
    CategoryName,
    Discount_Tier,
    Unique_Orders,
    Average_Line_Revenue,
    Average_Discount_Percentage,
    Average_Shipping_Days,
    Late_Rate_Percentage
  )

supporting_summary_table <- supporting_table_data %>%
  gt(groupname_col = "CategoryName") %>%
  
  tab_header(
    title = md("**Category and Discount Tier Performance**"),
    subtitle = "Supporting operational and promotional metrics"
  ) %>%
  
  cols_label(
    Discount_Tier = "Discount Tier",
    Unique_Orders = "Unique Orders",
    Average_Line_Revenue = "Avg. Line Revenue",
    Average_Discount_Percentage = "Avg. Discount",
    Average_Shipping_Days = "Avg. Ship Days",
    Late_Rate_Percentage = "Late Rate"
  ) %>%
  
  fmt_number(
    columns = Unique_Orders,
    decimals = 0
  ) %>%
  
  fmt_currency(
    columns = Average_Line_Revenue,
    currency = "USD",
    decimals = 2
  ) %>%
  
  fmt_percent(
    columns = c(
      Average_Discount_Percentage,
      Late_Rate_Percentage
    ),
    decimals = 2,
    scale_values = FALSE
  ) %>%
  
  fmt_number(
    columns = Average_Shipping_Days,
    decimals = 2
  ) %>%
  
  opt_row_striping() %>%
  
  tab_options(
    table.font.names = "Arial",
    table.font.size = px(12),
    heading.align = "left",
    data_row.padding = px(6)
  ) %>%
  
  tab_source_note(
    source_note = paste(
      "Late rate is calculated using unique shipped orders.",
      "Orders may appear in multiple categories or discount tiers.",
      "Shipping duration is line-item weighted."
    )
  )

# Display the supporting summary table
supporting_summary_table

# ------------------------------------------------------------
# 9.4 Export professional summary tables
# ------------------------------------------------------------

gtsave(
  executive_summary_table,
  filename = "executive_summary_table.html",
  path = "outputs"
)

gtsave(
  supporting_summary_table,
  filename = "supporting_summary_table.html",
  path = "outputs"
)

write_csv(
  executive_table_data,
  "outputs/executive_table_data.csv"
)

write_csv(
  supporting_table_data,
  "outputs/supporting_table_data.csv"
)

# ------------------------------------------------------------
# 9.5 Validate executive summary table data
# ------------------------------------------------------------

stopifnot(
  nrow(executive_table_data) == 8,
  
  nrow(supporting_table_data) == 24,
  
  sum(executive_table_data$Total_Line_Items) ==
    nrow(northwind_clean),
  
  isTRUE(
    all.equal(
      sum(executive_table_data$Total_Net_Revenue),
      sum(northwind_clean$Net_Revenue)
    )
  ),
  
  all(
    file.exists(
      c(
        "outputs/executive_summary_table.html",
        "outputs/supporting_summary_table.html",
        "outputs/executive_table_data.csv",
        "outputs/supporting_table_data.csv"
      )
    )
  )
)

cat("Executive summary tables created successfully.\n")
cat("All executive table validation checks passed.\n")

# ============================================================
# SECTION 10: Net Revenue by Category and Discount Tier
# ============================================================

# ------------------------------------------------------------
# 10.1 Prepare chart data
# ------------------------------------------------------------

category_chart_data <- category_discount_long %>%
  mutate(
    CategoryName = factor(
      CategoryName,
      levels = rev(
        executive_table_data$CategoryName
      )
    )
  )

# Calculate category totals and high-discount revenue share
# Calculate category totals using validated Section 7 results

category_chart_totals <- category_final_summary %>%
  select(
    CategoryName,
    Total_Net_Revenue,
    High_Discount_Revenue
  ) %>%
  mutate(
    CategoryName = factor(
      CategoryName,
      levels = rev(executive_table_data$CategoryName)
    ),
    
    High_Discount_Share_Percentage =
      High_Discount_Revenue /
      Total_Net_Revenue * 100
  )

print(
  category_chart_totals,
  n = Inf,
  width = Inf
)

# Validate revenue calculations

stopifnot(
  nrow(category_chart_totals) == 8,
  
  !anyNA(category_chart_totals),
  
  isTRUE(
    all.equal(
      sum(category_chart_totals$Total_Net_Revenue),
      sum(northwind_clean$Net_Revenue)
    )
  ),
  
  isTRUE(
    all.equal(
      sum(category_chart_totals$High_Discount_Revenue),
      sum(
        northwind_clean$Net_Revenue[
          northwind_clean$Discount > 0.10
        ]
      )
    )
  )
)

cat("Section 10.1: All chart data validation checks passed.\n")

# ------------------------------------------------------------
# 10.2 Define consistent chart colors
# ------------------------------------------------------------

discount_colors <- c(
  "No Discount" = "#17365D",
  "Low Discount (1%-10%)" = "#4E9FAD",
  "High Discount (>10%)" = "#E69F00"
)

# ------------------------------------------------------------
# 10.3 Create the executive revenue chart
# ------------------------------------------------------------

category_revenue_chart <- ggplot(
  category_chart_data,
  aes(
    x = CategoryName,
    y = Total_Net_Revenue,
    fill = Discount_Tier
  )
) +
  
  geom_col(
    width = 0.70,
    position = position_stack(reverse = TRUE)
  ) +
  
  geom_text(
    data = category_chart_totals,
    aes(
      x = CategoryName,
      y = Total_Net_Revenue,
      label = sprintf(
        "$%.2fM",
        Total_Net_Revenue / 1e6
      )
    ),
    inherit.aes = FALSE,
    hjust = -0.15,
    size = 3.8,
    fontface = "bold",
    color = "#17365D"
  ) +
  
  coord_flip(clip = "off") +
  
  scale_fill_manual(
    values = discount_colors,
    drop = FALSE
  ) +
  
  scale_y_continuous(
    labels = scales::label_dollar(
      scale = 1e-6,
      suffix = "M"
    ),
    expand = expansion(mult = c(0, 0.20))
  ) +
  
  labs(
    title = "Net Revenue by Product Category",
    subtitle = "Revenue composition across promotional discount tiers",
    x = NULL,
    y = "Net Revenue (USD)",
    fill = "Discount Tier",
    caption = paste(
      "Source: Northwind Traders SQL database.",
      "Revenue is calculated after discounts."
    )
  ) +
  
  theme_minimal(
    base_size = 12,
    base_family = "sans"
  ) +
  
  theme(
    plot.title = element_text(
      size = 20,
      face = "bold",
      color = "#17365D"
    ),
    
    plot.subtitle = element_text(
      size = 12,
      color = "#555555"
    ),
    
    axis.text.y = element_text(
      size = 11,
      face = "bold",
      color = "#333333"
    ),
    
    legend.position = "bottom",
    
    legend.title = element_text(
      face = "bold"
    ),
    
    panel.grid.major.y = element_blank(),
    
    panel.grid.minor = element_blank(),
    
    plot.caption = element_text(
      size = 9,
      color = "#666666",
      hjust = 0
    ),
    
    plot.margin = margin(15, 30, 15, 15)
  )

# Display the chart
print(category_revenue_chart)

# ------------------------------------------------------------
# 10.4 Create supporting promotional revenue chart
# ------------------------------------------------------------

# Exclude non-discounted transactions to make promotional
# revenue differences easier to compare visually.

promotional_chart_data <- category_chart_data %>%
  filter(Discount_Tier != "No Discount") %>%
  mutate(
    Discount_Tier = droplevels(Discount_Tier)
  )

print(
  promotional_chart_data,
  n = Inf,
  width = Inf
)

# Create grouped bar chart for promotional transactions

promotional_revenue_chart <- ggplot(
  promotional_chart_data,
  aes(
    x = CategoryName,
    y = Total_Net_Revenue,
    fill = Discount_Tier
  )
) +
  
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  
  geom_text(
    aes(
      label = sprintf(
        "$%.1fK",
        Total_Net_Revenue / 1000
      )
    ),
    position = position_dodge(width = 0.8),
    hjust = -0.15,
    size = 3.3,
    color = "#333333"
  ) +
  
  coord_flip(clip = "off") +
  
  scale_fill_manual(
    values = discount_colors
  ) +
  
  scale_y_continuous(
    labels = scales::label_dollar(
      scale = 0.001,
      suffix = "K"
    ),
    expand = expansion(
      mult = c(0, 0.25)
    )
  ) +
  
  labs(
    title = "Promotional Revenue by Product Category",
    subtitle = paste(
      "Comparison of low-discount and",
      "high-discount transactions"
    ),
    x = NULL,
    y = "Net Revenue (USD)",
    fill = "Discount Tier",
    caption = paste(
      "Source: Northwind Traders SQL database.",
      "Non-discounted transactions are excluded."
    )
  ) +
  
  theme_minimal(
    base_size = 12,
    base_family = "sans"
  ) +
  
  theme(
    plot.title = element_text(
      size = 20,
      face = "bold",
      color = "#17365D"
    ),
    
    plot.subtitle = element_text(
      size = 12,
      color = "#555555"
    ),
    
    axis.text.y = element_text(
      size = 11,
      face = "bold"
    ),
    
    legend.position = "bottom",
    
    legend.title = element_text(
      face = "bold"
    ),
    
    panel.grid.major.y = element_blank(),
    
    panel.grid.minor = element_blank(),
    
    plot.caption = element_text(
      size = 9,
      color = "#666666",
      hjust = 0
    ),
    
    plot.margin = margin(15, 30, 15, 15)
  )

# Display promotional revenue chart

print(promotional_revenue_chart)
print(category_revenue_chart)

# ------------------------------------------------------------
# 10.5 Export executive revenue charts
# ------------------------------------------------------------

# Export main revenue chart as high-resolution PNG

ggsave(
  filename = "outputs/category_revenue_chart.png",
  plot = category_revenue_chart,
  width = 12,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

# Export supporting promotional chart as PNG

ggsave(
  filename = "outputs/promotional_revenue_chart.png",
  plot = promotional_revenue_chart,
  width = 12,
  height = 8,
  units = "in",
  dpi = 300,
  bg = "white"
)

# Export main revenue chart using standard R PDF device

ggsave(
  filename = "outputs/category_revenue_chart.pdf",
  plot = category_revenue_chart,
  width = 12,
  height = 7,
  units = "in",
  device = grDevices::pdf,
  family = "Helvetica",
  bg = "white"
)

# Export promotional revenue chart as PDF

ggsave(
  filename = "outputs/promotional_revenue_chart.pdf",
  plot = promotional_revenue_chart,
  width = 12,
  height = 8,
  units = "in",
  device = grDevices::pdf,
  family = "Helvetica",
  bg = "white"
)

# Export chart data for reproducibility

write_csv(
  category_chart_data,
  "outputs/category_chart_data.csv"
)

write_csv(
  promotional_chart_data,
  "outputs/promotional_chart_data.csv"
)

write_csv(
  category_chart_totals,
  "outputs/category_chart_totals.csv"
)


# ------------------------------------------------------------
# 10.6 Validate revenue charts and exported files
# ------------------------------------------------------------

chart_output_files <- c(
  "outputs/category_revenue_chart.png",
  "outputs/promotional_revenue_chart.png",
  "outputs/category_revenue_chart.pdf",
  "outputs/promotional_revenue_chart.pdf",
  "outputs/category_chart_data.csv",
  "outputs/promotional_chart_data.csv",
  "outputs/category_chart_totals.csv"
)

stopifnot(
  
  # Confirm all category-discount combinations
  nrow(category_chart_data) == 24,
  
  # Confirm all promotional combinations
  nrow(promotional_chart_data) == 16,
  
  # Confirm eight product categories
  nrow(category_chart_totals) == 8,
  
  # Reconcile total chart revenue
  isTRUE(
    all.equal(
      sum(category_chart_data$Total_Net_Revenue),
      sum(northwind_clean$Net_Revenue)
    )
  ),
  
  # Reconcile promotional revenue
  isTRUE(
    all.equal(
      sum(
        promotional_chart_data$Total_Net_Revenue
      ),
      sum(
        northwind_clean$Net_Revenue[
          northwind_clean$Discount > 0
        ]
      )
    )
  ),
  
  # Confirm valid chart objects
  inherits(category_revenue_chart, "ggplot"),
  inherits(promotional_revenue_chart, "ggplot"),
  
  # Confirm all output files exist
  all(file.exists(chart_output_files)),
  
  # Confirm exported files are not empty
  all(file.info(chart_output_files)$size > 0)
)

cat("\n")
cat("========================================\n")
cat("SECTION 10: REVENUE VISUALIZATION COMPLETE\n")
cat("========================================\n")

cat(
  "Total category-discount combinations:",
  nrow(category_chart_data),
  "\n"
)

cat(
  "Promotional combinations:",
  nrow(promotional_chart_data),
  "\n"
)

cat(
  "Total net revenue:",
  scales::dollar(
    sum(category_chart_data$Total_Net_Revenue)
  ),
  "\n"
)

cat(
  "Total promotional revenue:",
  scales::dollar(
    sum(promotional_chart_data$Total_Net_Revenue)
  ),
  "\n"
)

cat(
  "Files successfully exported:",
  length(chart_output_files),
  "\n"
)

cat("All revenue chart validation checks passed.\n")


# ============================================================
# SECTION 11: Order-Level Shipping and Freight Analysis
# ============================================================

# ------------------------------------------------------------
# 11.1 Validate order-level consistency
# ------------------------------------------------------------

# Confirm that shipping information is consistent
# across product line items belonging to the same order.

stopifnot(
  nrow(inconsistent_orders) == 0
)

cat("Order-level consistency validation passed.\n")


# ------------------------------------------------------------
# 11.2 Create one record per order
# ------------------------------------------------------------

order_level_data <- northwind_clean %>%
  
  group_by(OrderID) %>%
  
  summarise(
    
    # Order dates
    OrderDate = first(OrderDate),
    
    RequiredDate = first(RequiredDate),
    
    ShippedDate = first(ShippedDate),
    
    # Shipping carrier
    ShipperName = first(ShipperName),
    
    # Retain freight only once per order
    Freight = first(Freight),
    
    # Order-level shipment status
    Delivery_Status = first(Delivery_Status),
    
    Shipping_Days = first(Shipping_Days),
    
    # Number of product line items
    Total_Line_Items = n(),
    
    # Total quantity purchased
    Total_Quantity = sum(Quantity),
    
    # Number of unique products
    Unique_Products = n_distinct(ProductID),
    
    # Revenue before discounts
    Order_Gross_Revenue = sum(Gross_Revenue),
    
    # Revenue after discounts
    Order_Net_Revenue = sum(Net_Revenue),
    
    # Total promotional discount amount
    Order_Discount_Amount = sum(Discount_Amount),
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    # Number of days shipped after the required date
    # On-time orders receive zero.
    # Unshipped orders retain missing values.
    
    Days_Late = if_else(
      is.na(ShippedDate),
      NA_real_,
      pmax(
        as.numeric(ShippedDate - RequiredDate),
        0
      )
    )
    
  ) %>%
  
  arrange(OrderID)


# Inspect the new dataset

dim(order_level_data)

glimpse(order_level_data)

print(
  head(order_level_data, 10),
  width = Inf
)


# ------------------------------------------------------------
# 11.3 Validate order-level dataset
# ------------------------------------------------------------

stopifnot(
  
  # Confirm one row per unique order
  nrow(order_level_data) ==
    n_distinct(northwind_clean$OrderID),
  
  # Confirm no duplicated order IDs
  anyDuplicated(order_level_data$OrderID) == 0,
  
  # Reconcile original line-item counts
  sum(order_level_data$Total_Line_Items) ==
    nrow(northwind_clean),
  
  # Reconcile total quantity
  sum(order_level_data$Total_Quantity) ==
    sum(northwind_clean$Quantity),
  
  # Reconcile gross revenue
  isTRUE(
    all.equal(
      sum(order_level_data$Order_Gross_Revenue),
      sum(northwind_clean$Gross_Revenue)
    )
  ),
  
  # Reconcile net revenue
  isTRUE(
    all.equal(
      sum(order_level_data$Order_Net_Revenue),
      sum(northwind_clean$Net_Revenue)
    )
  ),
  
  # Reconcile promotional discounts
  isTRUE(
    all.equal(
      sum(order_level_data$Order_Discount_Amount),
      sum(northwind_clean$Discount_Amount)
    )
  ),
  
  # Verify freight is counted once per order
  isTRUE(
    all.equal(
      sum(order_level_data$Freight),
      sum(
        northwind_clean %>%
          distinct(OrderID, Freight) %>%
          pull(Freight)
      )
    )
  ),
  
  # Confirm valid freight values
  all(is.finite(order_level_data$Freight)),
  
  all(order_level_data$Freight >= 0),
  
  # Confirm all orders have a shipping carrier
  !anyNA(order_level_data$ShipperName),
  
  # Confirm valid shipment classifications
  !anyNA(order_level_data$Delivery_Status),
  
  # Confirm missing durations match unshipped orders
  all(
    is.na(order_level_data$Shipping_Days) ==
      (order_level_data$Delivery_Status == "Unshipped")
  ),
  
  # Confirm days late are nonnegative
  all(
    order_level_data$Days_Late >= 0,
    na.rm = TRUE
  ),
  
  # Confirm late orders have positive days late
  all(
    order_level_data$Days_Late[
      order_level_data$Delivery_Status == "Late"
    ] > 0
  )
)

cat("All order-level dataset validation checks passed.\n")


# ------------------------------------------------------------
# 11.4 Calculate overall order-level business metrics
# ------------------------------------------------------------

order_business_metrics <- order_level_data %>%
  
  summarise(
    
    Total_Orders = n(),
    
    Total_Line_Items = sum(Total_Line_Items),
    
    Total_Net_Revenue = sum(Order_Net_Revenue),
    
    Average_Order_Value = mean(Order_Net_Revenue),
    
    Median_Order_Value = median(Order_Net_Revenue),
    
    Total_Freight = sum(Freight),
    
    Average_Freight_Per_Order = mean(Freight),
    
    Median_Freight_Per_Order = median(Freight),
    
    Minimum_Freight = min(Freight),
    
    Maximum_Freight = max(Freight),
    
    Freight_to_Revenue_Percentage =
      sum(Freight) / sum(Order_Net_Revenue) * 100,
    
    Average_Shipping_Days =
      mean(Shipping_Days, na.rm = TRUE),
    
    Shipped_Orders =
      sum(Delivery_Status != "Unshipped"),
    
    On_Time_Orders =
      sum(Delivery_Status == "On Time"),
    
    Late_Orders =
      sum(Delivery_Status == "Late"),
    
    Unshipped_Orders =
      sum(Delivery_Status == "Unshipped"),
    
    Late_Rate_Percentage =
      Late_Orders / Shipped_Orders * 100,
    
    Average_Days_Late =
      mean(Days_Late[Delivery_Status == "Late"])
    
  )

print(
  order_business_metrics,
  width = Inf
)


# ------------------------------------------------------------
# 11.5 Export order-level analysis datasets
# ------------------------------------------------------------

write_csv(
  order_level_data,
  "outputs/order_level_data.csv"
)

write_csv(
  order_business_metrics,
  "outputs/order_business_metrics.csv"
)

stopifnot(
  all(
    file.exists(
      c(
        "outputs/order_level_data.csv",
        "outputs/order_business_metrics.csv"
      )
    )
  )
)

cat("\n")
cat("========================================\n")
cat("SECTION 11: ORDER-LEVEL ANALYSIS COMPLETE\n")
cat("========================================\n")

cat(
  "Unique orders:",
  nrow(order_level_data),
  "\n"
)

cat(
  "Total net revenue:",
  scales::dollar(
    sum(order_level_data$Order_Net_Revenue)
  ),
  "\n"
)

cat(
  "Total freight:",
  scales::dollar(
    sum(order_level_data$Freight)
  ),
  "\n"
)

cat(
  "Average order value:",
  scales::dollar(
    mean(order_level_data$Order_Net_Revenue),
    accuracy = 0.01
  ),
  "\n"
)

cat("All order-level validation checks passed.\n")


# ============================================================
# SECTION 12: Freight vs. Net Revenue Scatter Plot
# ============================================================

# ------------------------------------------------------------
# 12.1 Prepare scatter plot data
# ------------------------------------------------------------

# Include shipped orders only.
# Each observation represents one unique order.

freight_plot_data <- order_level_data %>%
  
  filter(
    Delivery_Status != "Unshipped"
  ) %>%
  
  select(
    OrderID,
    ShipperName,
    Freight,
    Order_Net_Revenue,
    Shipping_Days,
    Delivery_Status
  )

# Inspect the dataset

dim(freight_plot_data)

glimpse(freight_plot_data)

print(
  head(freight_plot_data, 10),
  width = Inf
)

# Validate scatter plot data

stopifnot(
  
  nrow(freight_plot_data) ==
    order_business_metrics$Shipped_Orders,
  
  anyDuplicated(freight_plot_data$OrderID) == 0,
  
  !anyNA(freight_plot_data),
  
  all(is.finite(freight_plot_data$Freight)),
  
  all(is.finite(freight_plot_data$Order_Net_Revenue)),
  
  all(freight_plot_data$Freight >= 0),
  
  all(freight_plot_data$Order_Net_Revenue >= 0),
  
  n_distinct(freight_plot_data$ShipperName) == 3
)

cat("Scatter plot data validation passed.\n")


# ------------------------------------------------------------
# 12.2 Calculate correlation and regression statistics
# ------------------------------------------------------------

# Pearson correlation

freight_correlation <- cor(
  freight_plot_data$Freight,
  freight_plot_data$Order_Net_Revenue,
  method = "pearson"
)

# Fit a simple linear regression model

freight_model <- lm(
  Order_Net_Revenue ~ Freight,
  data = freight_plot_data
)

# Display regression results

summary(freight_model)

# Create a statistical summary table

freight_relationship_summary <- tibble(
  
  Total_Shipped_Orders = nrow(freight_plot_data),
  
  Pearson_Correlation = freight_correlation,
  
  Regression_Intercept =
    unname(coef(freight_model)[1]),
  
  Regression_Slope =
    unname(coef(freight_model)[2]),
  
  R_Squared =
    summary(freight_model)$r.squared,
  
  P_Value =
    summary(freight_model)$coefficients[
      "Freight", "Pr(>|t|)"
    ]
)

print(
  freight_relationship_summary,
  width = Inf
)

cat(
  "Pearson correlation:",
  round(freight_correlation, 4),
  "\n"
)

cat(
  "R-squared:",
  round(summary(freight_model)$r.squared, 4),
  "\n"
)


# ------------------------------------------------------------
# 12.3 Define shipping carrier colors
# ------------------------------------------------------------

shipper_colors <- c(
  "Federal Shipping" = "#17365D",
  "Speedy Express" = "#4E9FAD",
  "United Package" = "#E69F00"
)


# ------------------------------------------------------------
# 12.4 Create freight vs. net revenue scatter plot
# ------------------------------------------------------------

freight_revenue_plot <- ggplot(
  
  freight_plot_data,
  
  aes(
    x = Freight,
    y = Order_Net_Revenue
  )
  
) +
  
  # Plot individual shipped orders
  
  geom_point(
    aes(color = ShipperName),
    alpha = 0.25,
    size = 1.3
  ) +
  
  # Add one overall linear regression trend line
  
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    color = "#222222",
    linewidth = 1.1,
    linetype = "dashed"
  ) +
  
  # Apply consistent carrier colors
  
  scale_color_manual(
    values = shipper_colors
  ) +
  
  # Format freight values as currency
  
  scale_x_continuous(
    labels = scales::label_dollar()
  ) +
  
  # Format revenue values in thousands
  
  scale_y_continuous(
    labels = scales::label_dollar(
      scale = 1e-3,
      suffix = "K"
    )
  ) +
  
  # Add titles and source documentation
  
  labs(
    
    title = "Freight vs. Order Net Revenue",
    
    subtitle = paste0(
      "Shipped orders by carrier | ",
      "Pearson r = ",
      round(freight_correlation, 3),
      " | R-squared = ",
      round(
        summary(freight_model)$r.squared,
        3
      )
    ),
    
    x = "Freight (USD)",
    
    y = "Order Net Revenue (USD)",
    
    color = "Shipping Carrier",
    
    caption = paste(
      "Source: Northwind Traders SQL database.",
      "Each point represents one shipped order.\n",
      "Dashed line represents the overall linear trend.",
      "Unshipped orders are excluded."
    )
    
  ) +
  
  # Apply executive presentation theme
  
  theme_minimal(
    base_size = 12,
    base_family = "sans"
  ) +
  
  theme(
    
    plot.title = element_text(
      size = 20,
      face = "bold",
      color = "#17365D"
    ),
    
    plot.subtitle = element_text(
      size = 12,
      color = "#555555"
    ),
    
    axis.title = element_text(
      face = "bold"
    ),
    
    legend.position = "bottom",
    
    legend.title = element_text(
      face = "bold"
    ),
    
    panel.grid.minor = element_blank(),
    
    plot.caption = element_text(
      size = 9,
      color = "#666666",
      hjust = 0
    ),
    
    plot.margin = margin(
      15, 20, 15, 15
    )
    
  ) +
  
  guides(
    color = guide_legend(
      override.aes = list(
        alpha = 1,
        size = 4
      )
    )
  )

# Display the scatter plot

print(freight_revenue_plot)


# ------------------------------------------------------------
# 12.5 Export scatter plot and statistical results
# ------------------------------------------------------------

# Export high-resolution PNG

ggsave(
  filename = "outputs/freight_revenue_plot.png",
  plot = freight_revenue_plot,
  width = 12,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

# Export PDF using the standard R graphics device

ggsave(
  filename = "outputs/freight_revenue_plot.pdf",
  plot = freight_revenue_plot,
  width = 12,
  height = 7,
  units = "in",
  device = grDevices::pdf,
  family = "Helvetica",
  bg = "white"
)

# Export scatter plot data

write_csv(
  freight_plot_data,
  "outputs/freight_plot_data.csv"
)

# Export statistical summary

write_csv(
  freight_relationship_summary,
  "outputs/freight_relationship_summary.csv"
)


# ------------------------------------------------------------
# 12.6 Final scatter plot validation
# ------------------------------------------------------------

freight_output_files <- c(
  "outputs/freight_revenue_plot.png",
  "outputs/freight_revenue_plot.pdf",
  "outputs/freight_plot_data.csv",
  "outputs/freight_relationship_summary.csv"
)

stopifnot(
  
  nrow(freight_plot_data) ==
    order_business_metrics$Shipped_Orders,
  
  nobs(freight_model) ==
    nrow(freight_plot_data),
  
  is.finite(freight_correlation),
  
  abs(freight_correlation) <= 1,
  
  summary(freight_model)$r.squared >= 0,
  
  summary(freight_model)$r.squared <= 1,
  
  isTRUE(
    all.equal(
      freight_correlation^2,
      summary(freight_model)$r.squared
    )
  ),
  
  all(file.exists(freight_output_files)),
  
  all(file.info(freight_output_files)$size > 0)
)

# Display exported file information

print(
  tibble(
    File = freight_output_files,
    Exists = file.exists(freight_output_files),
    Size_KB = round(
      file.info(freight_output_files)$size / 1024,
      2
    )
  ),
  width = Inf
)

cat("\n")
cat("========================================\n")
cat("SECTION 12: FREIGHT SCATTER PLOT COMPLETE\n")
cat("========================================\n")

cat(
  "Shipped orders analyzed:",
  nrow(freight_plot_data),
  "\n"
)

cat(
  "Shipping carriers:",
  n_distinct(freight_plot_data$ShipperName),
  "\n"
)

cat(
  "Pearson correlation:",
  round(freight_correlation, 4),
  "\n"
)

cat(
  "R-squared:",
  round(summary(freight_model)$r.squared, 4),
  "\n"
)

cat(
  "Files successfully exported:",
  length(freight_output_files),
  "\n"
)

cat("All scatter plot validation checks passed.\n")


# ============================================================
# SECTION 13: Shipping Carrier Performance Analysis
# ============================================================

# ------------------------------------------------------------
# 13.1 Calculate carrier-level business metrics
# ------------------------------------------------------------

# Use one record per order to prevent duplicate counting.
# Shipment rates exclude unshipped orders.
# Average freight comparisons use shipped orders only.

carrier_performance <- order_level_data %>%
  
  group_by(ShipperName) %>%
  
  summarise(
    
    Total_Orders = n(),
    
    Shipped_Orders =
      sum(Delivery_Status != "Unshipped"),
    
    On_Time_Orders =
      sum(Delivery_Status == "On Time"),
    
    Late_Orders =
      sum(Delivery_Status == "Late"),
    
    Unshipped_Orders =
      sum(Delivery_Status == "Unshipped"),
    
    Total_Net_Revenue =
      sum(Order_Net_Revenue),
    
    Average_Order_Revenue =
      mean(Order_Net_Revenue),
    
    Total_Freight =
      sum(Freight),
    
    Average_Freight_Per_Shipped_Order =
      mean(
        Freight[Delivery_Status != "Unshipped"]
      ),
    
    Average_Shipping_Days =
      mean(Shipping_Days, na.rm = TRUE),
    
    Average_Days_Late =
      mean(
        Days_Late[Delivery_Status == "Late"]
      ),
    
    Late_Order_Net_Revenue =
      sum(
        Order_Net_Revenue[
          Delivery_Status == "Late"
        ]
      ),
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    On_Time_Rate_Percentage =
      On_Time_Orders / Shipped_Orders * 100,
    
    Late_Rate_Percentage =
      Late_Orders / Shipped_Orders * 100,
    
    Unshipped_Rate_Percentage =
      Unshipped_Orders / Total_Orders * 100,
    
    Freight_to_Revenue_Percentage =
      Total_Freight / Total_Net_Revenue * 100,
    
    Order_Share_Percentage =
      Total_Orders / sum(Total_Orders) * 100,
    
    Revenue_Share_Percentage =
      Total_Net_Revenue /
      sum(Total_Net_Revenue) * 100
    
  ) %>%
  
  arrange(Late_Rate_Percentage)

print(
  carrier_performance,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 13.2 Rank shipping carrier performance
# ------------------------------------------------------------

carrier_rankings <- carrier_performance %>%
  
  mutate(
    
    On_Time_Performance_Rank =
      min_rank(desc(On_Time_Rate_Percentage)),
    
    Freight_Rank =
      min_rank(Average_Freight_Per_Shipped_Order),
    
    Shipping_Speed_Rank =
      min_rank(Average_Shipping_Days),
    
    Revenue_Rank =
      min_rank(desc(Total_Net_Revenue)),
    
    Order_Volume_Rank =
      min_rank(desc(Total_Orders))
    
  ) %>%
  
  select(
    ShipperName,
    On_Time_Performance_Rank,
    Freight_Rank,
    Shipping_Speed_Rank,
    Revenue_Rank,
    Order_Volume_Rank
  )

print(
  carrier_rankings,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 13.3 Validate carrier performance calculations
# ------------------------------------------------------------

stopifnot(
  
  # Confirm all three carriers are included
  
  nrow(carrier_performance) == 3,
  
  # Reconcile total orders
  
  sum(carrier_performance$Total_Orders) ==
    nrow(order_level_data),
  
  # Reconcile shipped orders
  
  sum(carrier_performance$Shipped_Orders) ==
    shipment_metrics$Shipped_Orders,
  
  # Reconcile on-time orders
  
  sum(carrier_performance$On_Time_Orders) ==
    shipment_metrics$On_Time_Orders,
  
  # Reconcile late orders
  
  sum(carrier_performance$Late_Orders) ==
    shipment_metrics$Late_Orders,
  
  # Reconcile unshipped orders
  
  sum(carrier_performance$Unshipped_Orders) ==
    shipment_metrics$Unshipped_Orders,
  
  # Reconcile total net revenue
  
  isTRUE(
    all.equal(
      sum(carrier_performance$Total_Net_Revenue),
      sum(order_level_data$Order_Net_Revenue)
    )
  ),
  
  # Reconcile total freight
  
  isTRUE(
    all.equal(
      sum(carrier_performance$Total_Freight),
      sum(order_level_data$Freight)
    )
  ),
  
  # Validate shipment status counts
  
  all(
    carrier_performance$On_Time_Orders +
      carrier_performance$Late_Orders ==
      carrier_performance$Shipped_Orders
  ),
  
  # Validate shipment rate percentages
  
  all(
    abs(
      carrier_performance$On_Time_Rate_Percentage +
        carrier_performance$Late_Rate_Percentage -
        100
    ) < 0.000001
  ),
  
  # Validate order share
  
  isTRUE(
    all.equal(
      sum(carrier_performance$Order_Share_Percentage),
      100
    )
  ),
  
  # Validate revenue share
  
  isTRUE(
    all.equal(
      sum(carrier_performance$Revenue_Share_Percentage),
      100
    )
  )
)

cat("All carrier performance validation checks passed.\n")


# ------------------------------------------------------------
# 13.4 Export carrier performance results
# ------------------------------------------------------------

write_csv(
  carrier_performance,
  "outputs/carrier_performance.csv"
)

write_csv(
  carrier_rankings,
  "outputs/carrier_rankings.csv"
)

carrier_output_files <- c(
  "outputs/carrier_performance.csv",
  "outputs/carrier_rankings.csv"
)

stopifnot(
  all(file.exists(carrier_output_files)),
  all(file.info(carrier_output_files)$size > 0)
)

cat("Carrier performance files successfully exported.\n")


# ============================================================
# SECTION 14: Shipping Carrier Performance Visualization
# ============================================================

# ------------------------------------------------------------
# 14.1 Prepare carrier visualization data
# ------------------------------------------------------------

carrier_chart_data <- carrier_performance %>%
  mutate(
    ShipperName = factor(
      ShipperName,
      levels = names(shipper_colors)
    )
  )

# Calculate the overall company late shipment rate

overall_late_rate <-
  shipment_metrics$Late_Rate_Percentage

# Calculate average freight across all shipped orders

overall_average_freight <- mean(
  order_level_data$Freight[
    order_level_data$Delivery_Status != "Unshipped"
  ]
)

print(
  carrier_chart_data,
  n = Inf,
  width = Inf
)

cat(
  "Overall late shipment rate:",
  round(overall_late_rate, 2),
  "%\n"
)

cat(
  "Overall average freight:",
  scales::dollar(
    overall_average_freight,
    accuracy = 0.01
  ),
  "\n"
)

# Validate visualization data

stopifnot(
  nrow(carrier_chart_data) == 3,
  !anyNA(carrier_chart_data$ShipperName),
  is.finite(overall_late_rate),
  is.finite(overall_average_freight)
)

cat("Carrier visualization data validation passed.\n")


# ------------------------------------------------------------
# 14.2 Define executive visualization theme
# ------------------------------------------------------------

carrier_chart_theme <- theme_minimal(
  base_size = 12,
  base_family = "sans"
) +
  theme(
    plot.title = element_text(
      size = 20,
      face = "bold",
      color = "#17365D"
    ),
    
    plot.subtitle = element_text(
      size = 12,
      color = "#555555"
    ),
    
    axis.text.y = element_text(
      size = 11,
      face = "bold",
      color = "#333333"
    ),
    
    axis.title = element_text(
      face = "bold"
    ),
    
    legend.position = "none",
    
    panel.grid.major.y = element_blank(),
    
    panel.grid.minor = element_blank(),
    
    plot.caption = element_text(
      size = 9,
      color = "#666666",
      hjust = 0
    ),
    
    plot.margin = margin(
      15, 30, 15, 15
    )
  )


# ------------------------------------------------------------
# 14.3 Create late shipment rate chart
# ------------------------------------------------------------

carrier_late_rate_chart <- ggplot(
  carrier_chart_data,
  
  aes(
    x = reorder(
      ShipperName,
      -Late_Rate_Percentage
    ),
    y = Late_Rate_Percentage,
    fill = ShipperName
  )
  
) +
  
  geom_col(
    width = 0.60
  ) +
  
  geom_hline(
    yintercept = overall_late_rate,
    linetype = "dashed",
    color = "#333333",
    linewidth = 0.8
  ) +
  
  geom_text(
    aes(
      label = sprintf(
        "%.2f%%",
        Late_Rate_Percentage
      )
    ),
    hjust = -0.15,
    size = 4.2,
    fontface = "bold"
  ) +
  
  coord_flip(clip = "off") +
  
  scale_fill_manual(
    values = shipper_colors
  ) +
  
  scale_y_continuous(
    labels = scales::label_percent(
      scale = 1
    ),
    expand = expansion(
      mult = c(0, 0.20)
    )
  ) +
  
  labs(
    title = "Late Shipment Rate by Carrier",
    
    subtitle = paste0(
      "Overall company late shipment rate: ",
      round(overall_late_rate, 2),
      "%"
    ),
    
    x = NULL,
    
    y = "Late Shipment Rate",
    
    caption = paste(
      "Source: Northwind Traders SQL database.",
      "Dashed line represents the overall company rate.\n",
      "Rates are based on unique shipped orders.",
      "Unshipped orders are excluded."
    )
  ) +
  
  carrier_chart_theme

# Display the visualization

print(carrier_late_rate_chart)


# ------------------------------------------------------------
# 14.4 Create average freight chart
# ------------------------------------------------------------

carrier_freight_chart <- ggplot(
  carrier_chart_data,
  
  aes(
    x = reorder(
      ShipperName,
      -Average_Freight_Per_Shipped_Order
    ),
    
    y = Average_Freight_Per_Shipped_Order,
    
    fill = ShipperName
  )
  
) +
  
  geom_col(
    width = 0.60
  ) +
  
  geom_hline(
    yintercept = overall_average_freight,
    linetype = "dashed",
    color = "#333333",
    linewidth = 0.8
  ) +
  
  geom_text(
    aes(
      label = scales::dollar(
        Average_Freight_Per_Shipped_Order,
        accuracy = 0.01
      )
    ),
    hjust = -0.15,
    size = 4.2,
    fontface = "bold"
  ) +
  
  coord_flip(clip = "off") +
  
  scale_fill_manual(
    values = shipper_colors
  ) +
  
  scale_y_continuous(
    labels = scales::label_dollar(),
    expand = expansion(
      mult = c(0, 0.20)
    )
  ) +
  
  labs(
    title = "Average Freight by Shipping Carrier",
    
    subtitle = paste0(
      "Overall average freight per shipped order: ",
      scales::dollar(
        overall_average_freight,
        accuracy = 0.01
      )
    ),
    
    x = NULL,
    
    y = "Average Freight per Shipped Order (USD)",
    
    caption = paste(
      "Source: Northwind Traders SQL database.",
      "Dashed line represents the overall average.\n",
      "Freight comparisons are not adjusted for",
      "order size or shipping destination."
    )
  ) +
  
  carrier_chart_theme

# Display the visualization

print(carrier_freight_chart)


# ------------------------------------------------------------
# 14.5 Export carrier visualizations
# ------------------------------------------------------------

# Export late shipment rate chart as PNG

ggsave(
  filename = "outputs/carrier_late_rate_chart.png",
  plot = carrier_late_rate_chart,
  width = 12,
  height = 6,
  units = "in",
  dpi = 300,
  bg = "white"
)

# Export average freight chart as PNG

ggsave(
  filename = "outputs/carrier_freight_chart.png",
  plot = carrier_freight_chart,
  width = 12,
  height = 6,
  units = "in",
  dpi = 300,
  bg = "white"
)

# Export late shipment rate chart as PDF

ggsave(
  filename = "outputs/carrier_late_rate_chart.pdf",
  plot = carrier_late_rate_chart,
  width = 12,
  height = 6,
  units = "in",
  device = grDevices::pdf,
  family = "Helvetica",
  bg = "white"
)

# Export average freight chart as PDF

ggsave(
  filename = "outputs/carrier_freight_chart.pdf",
  plot = carrier_freight_chart,
  width = 12,
  height = 6,
  units = "in",
  device = grDevices::pdf,
  family = "Helvetica",
  bg = "white"
)

# Export supporting visualization data

write_csv(
  carrier_chart_data,
  "outputs/carrier_chart_data.csv"
)


# ------------------------------------------------------------
# 14.6 Validate carrier visualizations and exported files
# ------------------------------------------------------------

carrier_chart_files <- c(
  "outputs/carrier_late_rate_chart.png",
  "outputs/carrier_freight_chart.png",
  "outputs/carrier_late_rate_chart.pdf",
  "outputs/carrier_freight_chart.pdf",
  "outputs/carrier_chart_data.csv"
)

stopifnot(
  
  nrow(carrier_chart_data) == 3,
  
  inherits(
    carrier_late_rate_chart,
    "ggplot"
  ),
  
  inherits(
    carrier_freight_chart,
    "ggplot"
  ),
  
  isTRUE(
    all.equal(
      weighted.mean(
        carrier_chart_data$Late_Rate_Percentage,
        carrier_chart_data$Shipped_Orders
      ),
      overall_late_rate
    )
  ),
  
  isTRUE(
    all.equal(
      weighted.mean(
        carrier_chart_data$
          Average_Freight_Per_Shipped_Order,
        carrier_chart_data$Shipped_Orders
      ),
      overall_average_freight
    )
  ),
  
  all(file.exists(carrier_chart_files)),
  
  all(file.info(carrier_chart_files)$size > 0)
)

# Display exported file information

print(
  tibble(
    File = carrier_chart_files,
    Exists = file.exists(carrier_chart_files),
    Size_KB = round(
      file.info(carrier_chart_files)$size / 1024,
      2
    )
  ),
  width = Inf
)

cat("\n")
cat("========================================\n")
cat("SECTION 14: CARRIER VISUALIZATION COMPLETE\n")
cat("========================================\n")

cat(
  "Shipping carriers analyzed:",
  nrow(carrier_chart_data),
  "\n"
)

cat(
  "Overall late shipment rate:",
  round(overall_late_rate, 2),
  "%\n"
)

cat(
  "Files successfully exported:",
  length(carrier_chart_files),
  "\n"
)

cat("All carrier visualization validation checks passed.\n")


# ============================================================
# SECTION 15: Final Project Validation and Reproducibility
# ============================================================

# ------------------------------------------------------------
# 15.1 Validate the complete analytical workflow
# ------------------------------------------------------------

project_validation <- tibble(
  
  Validation_Check = c(
    "Raw dataset row count",
    "Raw dataset column count",
    "Cleaned dataset row count",
    "Cleaned dataset column count",
    "No records removed",
    "No duplicate order-product combinations",
    "Unique order count",
    "Product category count",
    "Shipping carrier count",
    "Valid discount classifications",
    "Valid shipment classifications",
    "Gross and net revenue reconciliation",
    "Category revenue reconciliation",
    "Order-level revenue reconciliation",
    "Carrier revenue reconciliation",
    "Shipment status reconciliation",
    "Unique order-level records",
    "Scatter plot observation count",
    "Executive summary table created",
    "Category revenue chart created",
    "Promotional revenue chart created",
    "Freight scatter plot created",
    "Carrier late rate chart created",
    "Carrier freight chart created"
  ),
  
  Passed = c(
    
    nrow(northwind_raw) == 609283,
    
    ncol(northwind_raw) == 17,
    
    nrow(northwind_clean) == 609283,
    
    ncol(northwind_clean) == 23,
    
    nrow(northwind_clean) == nrow(northwind_raw),
    
    duplicate_order_products == 0,
    
    n_distinct(northwind_clean$OrderID) == 16282,
    
    n_distinct(northwind_clean$CategoryName) == 8,
    
    n_distinct(northwind_clean$ShipperName) == 3,
    
    !anyNA(northwind_clean$Discount_Tier),
    
    !anyNA(northwind_clean$Delivery_Status),
    
    isTRUE(
      all.equal(
        sum(northwind_clean$Gross_Revenue),
        sum(northwind_clean$Net_Revenue) +
          sum(northwind_clean$Discount_Amount)
      )
    ),
    
    isTRUE(
      all.equal(
        sum(category_final_summary$Total_Net_Revenue),
        sum(northwind_clean$Net_Revenue)
      )
    ),
    
    isTRUE(
      all.equal(
        sum(order_level_data$Order_Net_Revenue),
        sum(northwind_clean$Net_Revenue)
      )
    ),
    
    isTRUE(
      all.equal(
        sum(carrier_performance$Total_Net_Revenue),
        sum(northwind_clean$Net_Revenue)
      )
    ),
    
    shipment_metrics$On_Time_Orders +
      shipment_metrics$Late_Orders +
      shipment_metrics$Unshipped_Orders ==
      shipment_metrics$Total_Orders,
    
    anyDuplicated(order_level_data$OrderID) == 0,
    
    nrow(freight_plot_data) ==
      shipment_metrics$Shipped_Orders,
    
    inherits(executive_summary_table, "gt_tbl"),
    
    inherits(category_revenue_chart, "ggplot"),
    
    inherits(promotional_revenue_chart, "ggplot"),
    
    inherits(freight_revenue_plot, "ggplot"),
    
    inherits(carrier_late_rate_chart, "ggplot"),
    
    inherits(carrier_freight_chart, "ggplot")
  )
)

project_validation <- project_validation %>%
  mutate(
    Status = if_else(Passed, "PASS", "FAIL")
  )

print(
  project_validation,
  n = Inf,
  width = Inf
)

stopifnot(all(project_validation$Passed))

cat("All final analytical validation checks passed.\n")


# ------------------------------------------------------------
# 15.2 Validate all analytical output files
# ------------------------------------------------------------

expected_output_files <- file.path(
  "outputs",
  c(
    "missing_values_summary.csv",
    "dataset_summary.csv",
    "data_quality_checks.csv",
    "overall_business_metrics.csv",
    "discount_value_distribution.csv",
    "discount_tier_summary.csv",
    "delivery_status_summary.csv",
    "order_delivery_summary.csv",
    "shipment_metrics.csv",
    "category_discount_long.csv",
    "category_discount_wide.csv",
    "category_final_summary.csv",
    "top_revenue_categories.csv",
    "top_high_discount_categories.csv",
    "high_discount_reliance.csv",
    "category_shipping_performance.csv",
    "northwind_cleaned.csv",
    "northwind_cleaned.rds",
    "final_validation.csv",
    "validation_summary.csv",
    "final_dataset_overview.csv",
    "executive_summary_table.html",
    "supporting_summary_table.html",
    "executive_table_data.csv",
    "supporting_table_data.csv",
    "category_revenue_chart.png",
    "category_revenue_chart.pdf",
    "promotional_revenue_chart.png",
    "promotional_revenue_chart.pdf",
    "category_chart_data.csv",
    "promotional_chart_data.csv",
    "category_chart_totals.csv",
    "order_level_data.csv",
    "order_business_metrics.csv",
    "freight_revenue_plot.png",
    "freight_revenue_plot.pdf",
    "freight_plot_data.csv",
    "freight_relationship_summary.csv",
    "carrier_performance.csv",
    "carrier_rankings.csv",
    "carrier_late_rate_chart.png",
    "carrier_late_rate_chart.pdf",
    "carrier_freight_chart.png",
    "carrier_freight_chart.pdf",
    "carrier_chart_data.csv"
  )
)

output_inventory <- tibble(
  File = expected_output_files,
  
  File_Type = toupper(
    tools::file_ext(expected_output_files)
  ),
  
  Exists = file.exists(expected_output_files),
  
  Size_KB = round(
    file.info(expected_output_files)$size / 1024,
    2
  )
)

print(
  output_inventory,
  n = Inf,
  width = Inf
)

stopifnot(
  nrow(output_inventory) == 45,
  all(output_inventory$Exists),
  all(file.info(expected_output_files)$size > 0)
)

output_type_summary <- output_inventory %>%
  count(
    File_Type,
    name = "Total_Files"
  )

print(output_type_summary)

cat("All expected analytical output files verified.\n")


# ------------------------------------------------------------
# 15.3 Create final executive KPI summary
# ------------------------------------------------------------

executive_kpis <- tibble(
  
  Total_Line_Items = nrow(northwind_clean),
  
  Total_Orders = nrow(order_level_data),
  
  Total_Customers =
    n_distinct(northwind_clean$CustomerID),
  
  Total_Products =
    n_distinct(northwind_clean$ProductID),
  
  Total_Categories =
    n_distinct(northwind_clean$CategoryName),
  
  Total_Carriers =
    n_distinct(northwind_clean$ShipperName),
  
  Gross_Revenue =
    sum(northwind_clean$Gross_Revenue),
  
  Net_Revenue =
    sum(northwind_clean$Net_Revenue),
  
  Total_Discounts =
    sum(northwind_clean$Discount_Amount),
  
  Promotional_Revenue =
    sum(
      northwind_clean$Net_Revenue[
        northwind_clean$Discount > 0
      ]
    ),
  
  Promotional_Revenue_Share_Percentage =
    Promotional_Revenue / Net_Revenue * 100,
  
  Total_Freight =
    sum(order_level_data$Freight),
  
  Average_Order_Value =
    mean(order_level_data$Order_Net_Revenue),
  
  Shipped_Orders =
    shipment_metrics$Shipped_Orders,
  
  On_Time_Orders =
    shipment_metrics$On_Time_Orders,
  
  Late_Orders =
    shipment_metrics$Late_Orders,
  
  Unshipped_Orders =
    shipment_metrics$Unshipped_Orders,
  
  On_Time_Rate_Percentage =
    shipment_metrics$On_Time_Rate_Percentage,
  
  Late_Rate_Percentage =
    shipment_metrics$Late_Rate_Percentage,
  
  Average_Shipping_Days =
    shipment_metrics$Average_Shipping_Days_Order_Level,
  
  Late_Order_Net_Revenue =
    sum(
      order_level_data$Order_Net_Revenue[
        order_level_data$Delivery_Status == "Late"
      ]
    ),
  
  Freight_Revenue_Correlation =
    freight_correlation,
  
  Regression_R_Squared =
    summary(freight_model)$r.squared
)

print(
  executive_kpis,
  width = Inf
)


# ------------------------------------------------------------
# 15.4 Export final project documentation
# ------------------------------------------------------------

project_validation_summary <- tibble(
  
  Total_Checks = nrow(project_validation),
  
  Passed_Checks = sum(project_validation$Passed),
  
  Failed_Checks = sum(!project_validation$Passed),
  
  Pass_Percentage =
    mean(project_validation$Passed) * 100
)

print(
  project_validation_summary,
  width = Inf
)

write_csv(
  project_validation,
  "outputs/project_validation.csv"
)

write_csv(
  project_validation_summary,
  "outputs/project_validation_summary.csv"
)

write_csv(
  output_inventory,
  "outputs/output_inventory.csv"
)

write_csv(
  executive_kpis,
  "outputs/executive_kpis.csv"
)

# Save R version and package information
# for reproducibility documentation.

writeLines(
  capture.output(sessionInfo()),
  "outputs/session_info.txt"
)

final_documentation_files <- c(
  "outputs/project_validation.csv",
  "outputs/project_validation_summary.csv",
  "outputs/output_inventory.csv",
  "outputs/executive_kpis.csv",
  "outputs/session_info.txt"
)

stopifnot(
  all(file.exists(final_documentation_files)),
  all(file.info(final_documentation_files)$size > 0)
)

cat("Final project documentation exported successfully.\n")


# ------------------------------------------------------------
# 15.5 Final project completion summary
# ------------------------------------------------------------

cat("\n")
cat("==================================================\n")
cat(" NORTHWIND TRADERS: SQL + R ANALYSIS COMPLETE\n")
cat("==================================================\n")

cat("Author: Krishita Patel\n")
cat("Course: BAN 3083 - Programming for Analytics\n")

cat(
  "Total line items:",
  nrow(northwind_clean),
  "\n"
)

cat(
  "Unique orders:",
  nrow(order_level_data),
  "\n"
)

cat(
  "Total net revenue:",
  scales::dollar(
    sum(northwind_clean$Net_Revenue)
  ),
  "\n"
)

cat(
  "Late shipment rate:",
  round(shipment_metrics$Late_Rate_Percentage, 2),
  "%\n"
)

cat(
  "Validation checks passed:",
  sum(project_validation$Passed),
  "out of",
  nrow(project_validation),
  "\n"
)

cat(
  "Total verified output files:",
  length(
    unique(
      c(
        expected_output_files,
        final_documentation_files
      )
    )
  ),
  "\n"
)

cat("SQL extraction: COMPLETE\n")
cat("R data preparation: COMPLETE\n")
cat("Executive visualizations: COMPLETE\n")
cat("Executive report: PENDING\n")

cat("All final project validation checks passed.\n")
cat("Analysis ready for executive reporting.\n")
cat("==================================================\n")