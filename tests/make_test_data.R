library(tidyverse)
library(haven)

# Makes a small, invented data set with the same columns and codes as the real
# ESS and CHES files. The real data is not in this repository, so the automatic
# tests use this one. The answers are random: the results mean nothing.

make_test_data <- function(folder) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  set.seed(1)

  countries <- c(Netherlands = "NL", Belgium = "BE", Germany = "DE")
  provinces <- c("Groningen" = "NL11", "Friesland (NL)" = "NL12", "Drenthe" = "NL13",
                 "Overijssel" = "NL21", "Gelderland" = "NL22", "Flevoland" = "NL23",
                 "Utrecht" = "NL31", "Noord-Holland" = "NL32", "Zuid-Holland" = "NL33",
                 "Zeeland" = "NL34", "Noord-Brabant" = "NL41", "Limburg (NL)" = "NL42")

  n      <- c(NL = 900, BE = 200, DE = 200)
  cntry  <- rep(names(n), n)
  total  <- length(cntry)
  is_nl  <- cntry == "NL"
  # Random answers, with some missing values like in the real data
  answer <- function(values) {
    x <- sample(values, total, replace = TRUE)
    x[sample(total, 20)] <- NA
    as.numeric(x)
  }

  ess <- tibble(
    cntry    = labelled(cntry, countries),
    prtvtinl = ifelse(is_nl, answer(1:17), NA),
    gincdif  = answer(1:5),
    freehms  = answer(1:5),
    imwbcnt  = answer(0:10),
    imbgeco  = answer(0:10),
    pspwght  = runif(total, 0.5, 1.5),
    agea     = answer(15:90),
    gndr     = as.numeric(sample(1:2, total, replace = TRUE)),
    eisced   = answer(1:7),
    # Every province gets the same number of Dutch respondents
    region   = labelled(ifelse(is_nl, rep_len(unname(provinces), total), cntry), provinces)
  )
  write_sav(ess, file.path(folder, "ess_test.sav"))

  # The 14 Dutch parties that have a CHES position, and one foreign party
  ches_ids <- c(1001:1006, 1014, 1016:1018, 1050:1052, 1054)
  ches <- tibble(
    country  = c(rep(10, length(ches_ids)), 1),
    party_id = c(ches_ids, 102),
    vote     = 5,
    lrecon   = runif(length(ches_ids) + 1, 0, 10),
    galtan   = runif(length(ches_ids) + 1, 0, 10)
  )
  write_csv(ches, file.path(folder, "ches_test.csv"))
}
