library(tidyverse)
library(haven)

# --- Load data ---
ess  <- read_sav(list.files("data", pattern = "\\.sav$", full.names = TRUE))
ches <- read_csv(list.files("data", pattern = "\\.csv$", full.names = TRUE),
                 show_col_types = FALSE)

# --- 1) Give every Dutch respondent two scores (0-10) ---
# Rescales a variable from its original range (lo-hi) to 0-10
to10 <- function(x, lo, hi) (as.numeric(x) - lo) / (hi - lo) * 10

nl <- ess %>%
  filter(cntry == "NL") %>%
  mutate(
    econ = to10(gincdif, 1, 5),                  # 0 = left, 10 = right
    cult = rowMeans(cbind(
      to10(freehms, 1, 5),                       # high = TAN
      10 - as.numeric(imwbcnt),                  # reversed: high = restrictive
      10 - as.numeric(imbgeco)                   # reversed: high = restrictive
    ), na.rm = TRUE),
    prtvtinl = as.numeric(prtvtinl)
  )

# --- 2) Map ESS party codes to CHES party ids ---
# NA = party exists in ESS but not in CHES
party_map <- tribble(
  ~prtvtinl, ~ches_id, ~short,
  1, 1003, "VVD",
  2, 1002, "PvdA",
  3, 1017, "PVV",
  4, 1014, "SP",
  5, 1001, "CDA",
  6, 1004, "D66",
  7, 1016, "CU",
  8, 1005, "GL",
  9, 1006, "SGP",
  10, 1018, "PvdD",
  11, NA_real_, "50PLUS",
  12, 1050, "DENK",
  13, 1051, "FvD",
  14, NA_real_, "Bij1",
  15, 1052, "Volt",
  16, NA_real_, "JA21",
  17, 1054, "BBB"
)

# --- 3) Weighted mean position of each party's voters ---
# pspwght = ESS post-stratification weight
voters <- nl %>%
  filter(prtvtinl %in% party_map$prtvtinl) %>%
  group_by(prtvtinl) %>%
  summarise(
    n           = n(),
    econ_voters = weighted.mean(econ, pspwght, na.rm = TRUE),
    cult_voters = weighted.mean(cult, pspwght, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(party_map, by = "prtvtinl")

# --- 4) CHES expert positions (Netherlands = country code 10) ---
ches_nl <- ches %>%
  filter(country == 10) %>%
  select(ches_id = party_id, econ_expert = lrecon,
         cult_expert = galtan, vote_share = vote)

compass <- voters %>% left_join(ches_nl, by = "ches_id")
print(compass)

# --- 5) Reliability threshold: drop parties with too few respondents ---
min_n   <- 25
plot_df <- compass %>% filter(n >= min_n)

# --- 6) First compass plot ---
ggplot(plot_df) +
  geom_hline(yintercept = 5, colour = "grey80") +
  geom_vline(xintercept = 5, colour = "grey80") +
  # line connecting expert position and voter position of the same party
  geom_segment(aes(x = econ_expert, y = cult_expert,
                   xend = econ_voters, yend = cult_voters),
               colour = "grey60", na.rm = TRUE) +
  geom_point(aes(econ_expert, cult_expert), shape = 17, size = 3, na.rm = TRUE) +
  geom_point(aes(econ_voters, cult_voters), colour = "red", size = 3) +
  geom_text(aes(econ_voters, cult_voters, label = short), vjust = -1) +
  coord_cartesian(xlim = c(0, 10), ylim = c(0, 10)) +
  labs(x = "Economic: Left (0) - Right (10)",
       y = "Cultural: GAL (0) - TAN (10)",
       title = "Polder Compass: first draft",
       subtitle = "Red dot = voter mean (ESS), triangle = expert position (CHES)") +
  theme_minimal()

# --- 7) Do voter positions line up with expert positions? ---
plot_df %>%
  drop_na(econ_expert) %>%
  summarise(r_econ = cor(econ_voters, econ_expert),
            r_cult = cor(cult_voters, cult_expert))