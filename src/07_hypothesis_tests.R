# ==========================================
# Program: 07_hypothesis_tests.R
# Author: Shreeyut Karmacharya
# Purpose: Q3 - formal hypothesis tests (Ch. 10)
# ==========================================

library(tidyverse)
library(rprojroot)
setwd(find_root(is_git_root))

# ---- Daily data (tests 1 and 2) ----
files <- c(msft = "data/msft.us.txt",
           jnj  = "data/jnj.us.txt",
           xom  = "data/xom.us.txt")

daily <- map_dfr(names(files), function(s)
  read_csv(files[[s]], show_col_types = FALSE) |> mutate(name = s)) |>
  arrange(name, Date) |>
  group_by(name) |>
  mutate(ret = Close / lag(Close) - 1) |>
  ungroup() |>
  filter(Date >= as.Date("2007-01-01"), Date <= as.Date("2016-12-31")) |>
  mutate(year     = year(Date),
         half     = if_else(month(Date) <= 6, "Jan-Jun", "Jul-Dec"),
         big_loss = ret <= -0.02)

daily |> count(name)

daily |>
  group_by(name, half) |>
  summarize(k = sum(big_loss), n = n(), p_hat = k / n)

# ---- Monthly data (test 3) ----
monthly <- read_csv("data/all_returns_coll.csv") |>
  filter(cat == "energy")

monthly |> count(name)

# ---- Test 1: two-proportion z-test (Jan-Jun vs Jul-Dec big-loss rate) ----
# H0: p1 = p2    Ha: p1 != p2    (p = probability of a daily loss of 2% or more)
test1 <- daily |>
  group_by(name, half) |>
  summarize(k = sum(big_loss), n = n(), .groups = "drop") |>
  pivot_wider(names_from = half, values_from = c(k, n)) |>
  mutate(p1 = `k_Jan-Jun` / `n_Jan-Jun`,                   # estimated p, Jan-Jun
         p2 = `k_Jul-Dec` / `n_Jul-Dec`,                   # estimated p, Jul-Dec
         se = sqrt(p1 * (1 - p1) / `n_Jan-Jun` +
                     p2 * (1 - p2) / `n_Jul-Dec`),           # standard error (textbook 10.3)
         z  = (p1 - p2) / se,                              # test statistic
         p_value = 2 * pnorm(-abs(z)))                     # two-tailed p-value

test1 |> select(name, p1, p2, z, p_value)
# ---- Test 1 robustness check: same test without the 2008 crisis ----
test1_no2008 <- daily |>
  filter(year != 2008) |>
  group_by(name, half) |>
  summarize(k = sum(big_loss), n = n(), .groups = "drop") |>
  pivot_wider(names_from = half, values_from = c(k, n)) |>
  mutate(p1 = `k_Jan-Jun` / `n_Jan-Jun`,
         p2 = `k_Jul-Dec` / `n_Jul-Dec`,
         se = sqrt(p1 * (1 - p1) / `n_Jan-Jun` +
                     p2 * (1 - p2) / `n_Jul-Dec`),
         z  = (p1 - p2) / se,
         p_value = 2 * pnorm(-abs(z)))

test1_no2008 |> select(name, p1, p2, z, p_value)