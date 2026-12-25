library(tidyverse)
library(haven)

# Polarization index for every ESS Round 11 country, with the same scores as app.R.
# Used for the country comparison on the last slide (Checkpoint 4).

to10 <- function(x, lo, hi) (as.numeric(x) - lo) / (hi - lo) * 10

ess <- read_sav(list.files("data", pattern = "\\.sav$", full.names = TRUE),
                col_select = c(cntry, gincdif, freehms, imwbcnt, imbgeco, pspwght))

scores <- ess %>%
  mutate(
    country = as.character(as_factor(cntry)),
    econ = to10(gincdif, 1, 5),                       # 0 = left, 10 = right
    cult = rowMeans(cbind(
      to10(freehms, 1, 5),                            # high = TAN
      10 - as.numeric(imwbcnt),                       # reversed
      10 - as.numeric(imbgeco)                        # reversed
    ), na.rm = TRUE),
    w = as.numeric(pspwght)                           # weight within each country
  )

# Weighted standard deviation
wsd <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  x <- x[ok]; w <- w[ok]
  m <- weighted.mean(x, w)
  sqrt(sum(w * (x - m)^2) / sum(w))
}

countries <- scores %>%
  group_by(country) %>%
  summarise(n = n(),
            econ_spread = wsd(econ, w),
            cult_spread = wsd(cult, w),
            .groups = "drop") %>%
  mutate(index = sqrt(econ_spread^2 + cult_spread^2)) %>%
  arrange(index) %>%
  mutate(rank = row_number())                         # 1 = lowest polarization

print(countries, n = Inf)
