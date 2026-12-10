# E-commerce Order Data: Cleaning and Reporting (R)

A sample project: cleaning a messy table of 500 orders and summarising it with R (tidyverse, lubridate).
The raw data is in Turkish; the cleaned output is in English.

## What it does
- Unifies spelling variants in city, category, payment method and order status
- Fixes capitalisation of Turkish names
- Converts several date formats into one
- Converts price and quantity to numbers and blanks out-of-range values
- Flags invalid and missing e-mail addresses
- Summarises results by city, category, status and month

## Key results
| Measure | Value |
|---|---|
| Revenue (excluding cancelled and returned orders) | 326,658 TRY |
| Top city by revenue | Istanbul (60,988 TRY) |
| Top category by revenue | Home (164,008 TRY, about half of the total) |
| Cancellation rate | 24.2% |
| Return rate | 11.2% |

Cancellation and return rates are based on the 472 orders with a known status.

## Data quality notes
- Of 333 orders that were not cancelled or returned, 269 have both quantity and price. Revenue covers only those, so the real total may be higher.
- Missing values were not guessed: quantity 49, price 47, e-mail 47, status 28, date 15, name 14, order ID 8.
- 37 e-mail addresses are badly formed.

## Files
- `clean_orders.R`: cleaning and reporting script (input: `orders_raw.csv`)
- `orders_clean.csv`: cleaned data
