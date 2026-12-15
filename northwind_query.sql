-- =====================================================
-- BAN 3083: Programming for Analytics
-- Term Project: Northwind Traders
-- Author: Krishita Patel
-- Phase 1: SQL Data Extraction
-- =====================================================

-- Objective:
-- Combine six relational tables into a unified dataset
-- for revenue, discount, and shipping analysis.

-- Data validation:
-- Total line items: 609283
-- Unique orders: 16282
-- Product categories: 8
-- Duplicate line items: 0
-- Unshipped orders: 21
-- Missing customers: 0
-- Missing shippers: 0

SELECT
    -- Order and customer information
    o.OrderID AS OrderID,
    c.CustomerID AS CustomerID,
    c.CompanyName AS CustomerName,
    c.Country AS Country,

    -- Order and shipping dates
    o.OrderDate AS OrderDate,
    o.RequiredDate AS RequiredDate,
    o.ShippedDate AS ShippedDate,

    -- Shipping information
    s.CompanyName AS ShipperName,
    o.Freight AS Freight,
    o.ShipCountry AS ShipCountry,

    -- Product and category information
    p.ProductID AS ProductID,
    p.ProductName AS ProductName,
    cat.CategoryName AS CategoryName,
    p.Discontinued AS Discontinued,

    -- Line-item transaction information
    od.UnitPrice AS UnitPrice,
    od.Quantity AS Quantity,
    od.Discount AS Discount

FROM Orders AS o

-- Combine order headers with line-item transactions
INNER JOIN "Order Details" AS od
    ON o.OrderID = od.OrderID

-- Retrieve product information
INNER JOIN Products AS p
    ON od.ProductID = p.ProductID

-- Retrieve product category information
INNER JOIN Categories AS cat
    ON p.CategoryID = cat.CategoryID

-- Retrieve customer information
LEFT JOIN Customers AS c
    ON o.CustomerID = c.CustomerID

-- Retrieve shipping carrier information
LEFT JOIN Shippers AS s
    ON o.ShipVia = s.ShipperID

-- No shipping-date filter is applied.
-- This preserves orders that have not yet shipped.

-- Sort records for consistent and reproducible output
ORDER BY o.OrderID, od.ProductID;