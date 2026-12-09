# ==========================================
# Program: 07_hypothesis_tests.R
# Author: Shreeyut Karmacharya
# Purpose: Q3 and Q5 - formal hypothesis tests (Ch. 10)
# ==========================================

library(tidyverse)
library(rprojroot)
setwd(find_root(is_git_root))

# ---- Daily data: MSFT, JNJ, XOM, 2007-2016 ----
files <- c(msft = "data/msft.us.txt",
           jnj  = "data/jnj.us.txt",
           xom  = "data/xom.us.txt")

daily <- map_dfr(names(files), function(s)
  read_csv(files[[s]], show_col_types = FALSE) |> mutate(name = s)) |>
  arrange(name, Date) |>
  group_by(name) |>
  mutate(ret = Close / lag(Close) - 1) |>              # daily return
  ungroup() |>
  filter(Date >= as.Date("2007-01-01"), Date <= as.Date("2016-12-31")) |>
  mutate(year     = year(Date),
         half     = if_else(month(Date) <= 6, "Jan-Jun", "Jul-Dec"),
         big_loss = ret <= -0.02)                      # loss of 2% or more

daily |> count(name)                                   # check: 2,518 days each

# ==== Q3: Are large daily losses more likely in one half of the year? ====
# H0: p1 = p2   Ha: p1 != p2   (two-proportion z-test, Wackerly 10.3)
z_test_halves <- function(data) {
  data |>
    group_by(name, half) |>
    summarize(k = sum(big_loss), n = n(), .groups = "drop") |>
    pivot_wider(names_from = half, values_from = c(k, n)) |>
    mutate(p1 = `k_Jan-Jun` / `n_Jan-Jun`,
           p2 = `k_Jul-Dec` / `n_Jul-Dec`,
           se = sqrt(p1 * (1 - p1) / `n_Jan-Jun` + p2 * (1 - p2) / `n_Jul-Dec`),
           z  = (p1 - p2) / se,
           p_value = 2 * pnorm(-abs(z))) |>
    select(name, p1, p2, z, p_value)
}

z_test_halves(daily)                                   # all years
z_test_halves(daily |> filter(year != 2008))           # robustness: without 2008

# ==== Q5: Do stocks bounce back after a large daily loss? ====
bounce <- daily |>
  arrange(name, Date) |>
  group_by(name) |>
  mutate(next_ret = lead(ret)) |>                      # tomorrow's return
  ungroup() |>
  filter(!is.na(next_ret)) |>                          # last day has no "tomorrow"
  mutate(next_up = next_ret > 0)                       # TRUE if up the next day

# Step 2: P(up tomorrow | big loss today) vs P(up tomorrow | no big loss today)
bounce |>
  group_by(name, big_loss) |>
  summarize(k = sum(next_up), n = n(), p_hat = k / n, .groups = "drop")
# Step 3: two-proportion z-test
# p1 = P(up tomorrow | big loss today), p2 = P(up tomorrow | no big loss today)
# H0: p1 = p2   Ha: p1 != p2
q5_test <- bounce |>
  group_by(name, big_loss) |>
  summarize(k = sum(next_up), n = n(), .groups = "drop") |>
  pivot_wider(names_from = big_loss, values_from = c(k, n)) |>
  mutate(p1 = k_TRUE / n_TRUE,
         p2 = k_FALSE / n_FALSE,
         se = sqrt(p1 * (1 - p1) / n_TRUE + p2 * (1 - p2) / n_FALSE),
         z  = (p1 - p2) / se,
         p_value = 2 * pnorm(-abs(z)))

q5_test |> select(name, p1, p2, z, p_value)

# Step 4: after a big loss, is tomorrow more likely to be a BIG move (either direction)?
bounce <- bounce |> mutate(next_big_move = abs(next_ret) >= 0.02)

q5_size <- bounce |>
  group_by(name, big_loss) |>
  summarize(k = sum(next_big_move), n = n(), .groups = "drop") |>
  pivot_wider(names_from = big_loss, values_from = c(k, n)) |>
  mutate(p1 = k_TRUE / n_TRUE,
         p2 = k_FALSE / n_FALSE,
         se = sqrt(p1 * (1 - p1) / n_TRUE + p2 * (1 - p2) / n_FALSE),
         z  = (p1 - p2) / se,
         p_value = 2 * pnorm(-abs(z)))

q5_size |> select(name, p1, p2, z, p_value)
# Step 5: robustness check - does the volatility result hold without 2008?
q5_size_no2008 <- bounce |>
  filter(year != 2008) |>
  group_by(name, big_loss) |>
  summarize(k = sum(next_big_move), n = n(), .groups = "drop") |>
  pivot_wider(names_from = big_loss, values_from = c(k, n)) |>
  mutate(p1 = k_TRUE / n_TRUE,
         p2 = k_FALSE / n_FALSE,
         se = sqrt(p1 * (1 - p1) / n_TRUE + p2 * (1 - p2) / n_FALSE),
         z  = (p1 - p2) / se,
         p_value = 2 * pnorm(-abs(z)))

q5_size_no2008 |> select(name, n_TRUE, p1, p2, z, p_value)