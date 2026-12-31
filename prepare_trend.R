library(tidyverse)
library(haven)

# Polarization over time: ESS Rounds 1-11 (2002-2023).
# Every round is a new sample of different people, so each round is analysed
# separately and only the results are compared.
# The input is large (1.8 GB), so this script runs once and saves small result
# tables in results/. The app only reads those tables.

out <- "results"
B   <- 1000                                      # bootstrap rounds
set.seed(2026)

# ---------- Data ----------
# Datafile.zip from the ESS Datafile Builder: all countries, all rounds
folder <- file.path(tempdir(), "ess_all")
unzip("data/all_rounds/Datafile.zip", files = "Datafile.sav", exdir = folder)

to10 <- function(x, lo, hi) (as.numeric(x) - lo) / (hi - lo) * 10

ess <- read_sav(file.path(folder, "Datafile.sav"),
                col_select = c(essround, cntry, mode, pspwght, gndr,
                               gincdif, freehms, imwbcnt, imbgeco,
                               dfincac, smdfslv, gvslvol, gvslvue, sbstrec)) %>%
  transmute(
    round   = as.integer(essround),
    country = as.character(as_factor(cntry)),
    self_completion = as.numeric(mode) %in% 3:4,  # filled in without an interviewer
    w       = as.numeric(pspwght),
    gender  = as.numeric(gndr),                   # 1 = male, 2 = female
    # Same scores as in app.R
    econ = to10(gincdif, 1, 5),
    cult = rowMeans(cbind(to10(freehms, 1, 5),
                          10 - as.numeric(imwbcnt),
                          10 - as.numeric(imbgeco)), na.rm = TRUE),
    # Five extra economic questions, asked only in Rounds 4 and 8 (high = right)
    econ6 = rowMeans(cbind(econ,
                           10 - to10(dfincac, 1, 5),
                           to10(smdfslv, 1, 5),
                           10 - as.numeric(gvslvol),
                           10 - as.numeric(gvslvue),
                           10 - to10(sbstrec, 1, 5)), na.rm = TRUE)
  )
unlink(folder, recursive = TRUE)                 # remove the large temporary file

# ---------- Functions ----------
wsd <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  x <- x[ok]; w <- w[ok]
  if (length(x) < 2) return(NA_real_)
  m <- sum(w * x) / sum(w)
  sqrt(sum(w * (x - m)^2) / sum(w))
}
spreads <- function(d) {
  e <- wsd(d$econ, d$w); c <- wsd(d$cult, d$w)
  c(index = sqrt(e^2 + c^2), econ = e, cult = c)
}
# Matrix with one row per bootstrap round; f returns a named vector
boot <- function(d, f) t(replicate(B, f(d[sample.int(nrow(d), replace = TRUE), ])))
ci   <- function(x) unname(quantile(x, c(0.025, 0.975)))

year <- function(round) 2000 + 2 * round + (round == 11)   # Round 1 = 2002, Round 11 = 2023

# ---------- 1) Index per round, Netherlands and four other countries ----------
shown <- c("Netherlands", "Belgium", "Germany", "France", "Sweden")
trend <- ess %>%
  filter(country %in% shown) %>%
  nest(data = -c(country, round)) %>%
  mutate(boots = map(data, boot, f = spreads))

trend_table <- trend %>%
  mutate(rows = map2(data, boots, function(d, b) {
    tibble(measure = colnames(b), value = spreads(d),
           lo = apply(b, 2, function(x) ci(x)[1]), hi = apply(b, 2, function(x) ci(x)[2]),
           n = nrow(d), self_completion = mean(d$self_completion) > 0.5)
  })) %>%
  select(country, round, rows) %>%
  unnest(rows) %>%
  mutate(year = year(round)) %>%
  arrange(country, measure, round)
write_csv(trend_table, file.path(out, "trend.csv"))

# ---------- 2) Is the Dutch trend up or down? Change per 10 years ----------
nl <- trend %>% filter(country == "Netherlands") %>% arrange(round)
slope <- function(y) 10 * coef(lm.fit(cbind(1, year(nl$round)), y))[[2]]
slope_table <- map_dfr(c("index", "econ", "cult"), function(m) {
  y <- map_dbl(nl$data, ~ spreads(.x)[[m]])
  b <- apply(sapply(nl$boots, function(x) x[, m]), 1, slope)
  tibble(measure = m, change_per_10_years = slope(y), lo = ci(b)[1], hi = ci(b)[2])
})
write_csv(slope_table, file.path(out, "trend_slope.csv"))

# ---------- 3) Gender difference (men - women) in every Dutch round ----------
gender_table <- map2_dfr(nl$data, nl$round, function(d, r) {
  gap <- function(x) c(gap = unname(spreads(x[x$gender == 1, ])["index"] -
                                      spreads(x[x$gender == 2, ])["index"]))
  b <- replicate(B, gap(d[sample.int(nrow(d), replace = TRUE), ]))
  tibble(round = r, year = year(r), gap = gap(d), lo = ci(b)[1], hi = ci(b)[2])
})
write_csv(gender_table, file.path(out, "trend_gender.csv"))

# ---------- 4) Place of the Netherlands per round, all countries ----------
rank_table <- ess %>%
  group_by(round, country) %>%
  summarise(index = sqrt(wsd(econ, w)^2 + wsd(cult, w)^2),
            econ = wsd(econ, w), cult = wsd(cult, w), .groups = "drop") %>%
  drop_na() %>%
  group_by(round) %>%
  mutate(countries = n(), across(c(index, econ, cult), rank)) %>%
  ungroup() %>%
  filter(country == "Netherlands") %>%
  mutate(year = year(round)) %>%
  select(round, year, countries, index, econ, cult)
write_csv(rank_table, file.path(out, "trend_rank.csv"))

# ---------- 5) Check: one economic question or six? (Rounds 4 and 8) ----------
check_table <- map_dfr(c(4, 8), function(r) {
  d <- ess %>% filter(round == r) %>% nest(data = -country) %>%
    arrange(country != "Netherlands")            # Netherlands = first column
  f <- function(x) c(one = wsd(x$econ, x$w), six = wsd(x$econ6, x$w))
  b <- map(d$data, boot, f = f)
  map_dfr(c("one", "six"), function(m) {
    v <- map_dbl(d$data, ~ f(.x)[[m]])
    ranks <- rowSums(sapply(b, function(x) x[, m] < b[[1]][, m])) + 1
    tibble(round = r, questions = m, countries = nrow(d), nl_rank = rank(v)[1],
           lo = ci(ranks)[1], hi = ci(ranks)[2])
  })
})
write_csv(check_table, file.path(out, "economic_check.csv"))

print(filter(trend_table, country == "Netherlands", measure == "index"), n = 11)
print(slope_table); print(gender_table, n = 11); print(rank_table, n = 11); print(check_table)
