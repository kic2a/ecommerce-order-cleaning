# E-commerce order data: cleaning and reporting
# The raw data is in Turkish; the cleaned output is in English.
library(tidyverse)
library(lubridate)

Sys.setlocale("LC_TIME", "C")   # English month names in the chart

# ---------- 1. READ ----------
raw <- read_csv("orders_raw.csv", col_types = cols(.default = "c"))

# Lowercase and drop Turkish accents, so that spelling variants match
normalize_key <- function(x) x |>
  str_to_lower(locale = "tr") |>
  str_replace_all(c("ı"="i","ö"="o","ü"="u","ş"="s","ç"="c","ğ"="g"))

df <- raw |>
  mutate(across(everything(), str_squish)) |>
  distinct() |>
  rename(order_id = siparis_id, customer_name = musteri_adi, city = sehir,
         order_date = tarih, product = urun, category = kategori, quantity = adet,
         unit_price = birim_fiyat, payment_method = odeme_yontemi, status = durum)

# Capitalise names using Turkish letter rules
upper <- setNames(LETTERS, letters)
upper[c("i", "ç", "ğ", "ı", "ö", "ş", "ü")] <- c("İ", "Ç", "Ğ", "I", "Ö", "Ş", "Ü")

title_case_tr <- function(x) {
  x <- str_to_lower(x, locale = "tr")
  sapply(str_split(x, " "), function(w) {
    first <- str_sub(w, 1, 1)
    str_c(str_c(ifelse(first %in% names(upper), upper[first], first), str_sub(w, 2)), collapse = " ")
  })
}

# Names typed with a plain capital I (e.g. "ALI") come out with a dotless "ı"
name_fixes <- c("\\bAlı\\b" = "Ali", "\\bElıf\\b" = "Elif", "\\bDenız\\b" = "Deniz",
                "\\bÇelık\\b" = "Çelik", "\\bDemır\\b" = "Demir", "\\bŞahın\\b" = "Şahin")

# ---------- 2. TEXT COLUMNS ----------
df <- df |> mutate(
  customer_name = title_case_tr(customer_name) |> str_replace_all(name_fixes),

  city = case_match(normalize_key(city),
                    c("istanbul","ist.")     ~ "Istanbul",
                    c("ankara","ankra")      ~ "Ankara",
                    c("izmir","izmr")        ~ "Izmir",
                    c("antalya","antalaya")  ~ "Antalya",
                    "bursa" ~ "Bursa", "adana" ~ "Adana", "konya" ~ "Konya"),

  payment_method = case_when(
    normalize_key(payment_method) %in% c("kk", "kredi karti") ~ "Credit Card",
    str_starts(normalize_key(payment_method), "havale")       ~ "Bank Transfer",
    str_starts(normalize_key(payment_method), "kapida")       ~ "Cash on Delivery"),

  category = case_match(normalize_key(category),
                        c("elektronik", "elektronk")  ~ "Electronics",
                        c("aksesuar", "aksesuvar")    ~ "Accessories",
                        "spor"                        ~ "Sports",
                        c("kitap", "kitab")           ~ "Books",
                        "ev"                          ~ "Home"),

  status = case_match(normalize_key(status),
                      "teslim edildi" ~ "Delivered",
                      "iptal"         ~ "Cancelled",
                      "iade"          ~ "Returned",
                      "kargoda"       ~ "Shipped"),

  product = case_match(normalize_key(product),
                       "kahve makinesi"       ~ "Coffee Machine",
                       "tost makinesi"        ~ "Sandwich Press",
                       "powerbank 10000mah"   ~ "Power Bank 10000mAh",
                       "kablosuz kulaklik"    ~ "Wireless Headphones",
                       "telefon kilifi"       ~ "Phone Case",
                       "laptop cantasi"       ~ "Laptop Bag",
                       "yoga mati"            ~ "Yoga Mat",
                       "dumbell seti"         ~ "Dumbbell Set",
                       "roman kitap"          ~ "Novel",
                       "python egitim kitabi" ~ "Python Textbook",
                       .default = product)
)

# ---------- 3. DATE, PRICE, QUANTITY ----------
# Handles prices with a thousands separator, such as "1.250,50"
clean_price <- function(x) {
  x <- str_remove_all(x, "[^0-9,.-]")
  thousands <- str_detect(x, "^\\d{1,3}(\\.\\d{3})+(,\\d+)?$")
  x <- if_else(thousands, str_remove_all(x, "\\."), x)
  suppressWarnings(as.numeric(str_replace(x, ",", ".")))
}

clean_date <- function(x) {
  p <- str_match(x, "^([A-Za-z]+) (\\d{1,2}), (\\d{4})$")
  written <- make_date(as.integer(p[, 4]), match(p[, 2], month.name), as.integer(p[, 3]))
  case_when(
    str_detect(x, "^\\d{4}-\\d{2}-\\d{2}$")       ~ ymd(x, quiet = TRUE),   # 2026-04-22
    str_detect(x, "^\\d{2}[/.]\\d{2}[/.]\\d{4}$") ~ dmy(x, quiet = TRUE),   # 06/07/2026, 06.07.2026
    str_detect(x, "^\\d{2}-\\d{2}-\\d{2}$")       ~ dmy(x, quiet = TRUE),   # 22-04-26
    str_detect(x, "^[A-Za-z]+ \\d{1,2}, \\d{4}$") ~ written                 # May 5, 2026
  )
}

df <- df |> mutate(
  order_date = clean_date(order_date),

  unit_price = clean_price(unit_price),
  unit_price = if_else(unit_price > 0 & unit_price <= 5000, unit_price, NA_real_),

  # quantities written as Turkish words: one, two, three
  quantity = case_match(quantity, "bir" ~ "1", "iki" ~ "2", "üç" ~ "3", .default = quantity) |>
    as.numeric() |> suppressWarnings(),
  quantity = if_else(quantity >= 1 & quantity <= 10, quantity, NA_real_)
)

# ---------- 4. E-MAIL FLAG ----------
df <- df |> mutate(
  email_valid = str_detect(str_to_lower(email), "^[^@\\s]+@[^@\\s]+\\.(com|net|org|tr)$") |> replace_na(FALSE)
)

# ---------- 5. SAVE CLEAN DATA ----------
df <- df |> distinct()
write_csv(df, "orders_clean.csv")

# ---------- 6. REPORTING ----------
# Revenue excludes cancelled and returned orders
sales <- df |>
  filter(is.na(status) | !status %in% c("Cancelled", "Returned")) |>
  mutate(revenue = quantity * unit_price)

# By city
sales |> group_by(city) |>
  summarise(orders = n(), priced_orders = sum(!is.na(revenue)), revenue = sum(revenue, na.rm = TRUE)) |>
  arrange(desc(revenue))

# By category
sales |> group_by(category) |>
  summarise(orders = n(), priced_orders = sum(!is.na(revenue)), revenue = sum(revenue, na.rm = TRUE)) |>
  arrange(desc(revenue))

# Order status breakdown (cancellation and return rates)
df |> filter(!is.na(status)) |> count(status) |>
  mutate(share = round(100 * n / sum(n), 1))

# Monthly order trend
monthly <- sales |> filter(!is.na(order_date)) |>
  mutate(month = floor_date(order_date, "month")) |> count(month) |>
  ggplot(aes(month, n)) + geom_line() + geom_point() +
  labs(title = "Monthly orders (excluding cancellations and returns)", x = NULL, y = "Orders")
monthly
ggsave("monthly_orders.png", monthly, width = 7, height = 4)
