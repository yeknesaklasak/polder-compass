library(tidyverse)
library(haven)

# --- Find the files ---
list.files("data")   # files in the data folder

ches_file <- list.files("data", pattern = "\\.csv$", full.names = TRUE)
ess_file  <- list.files("data", pattern = "\\.sav$", full.names = TRUE)
ches_file
ess_file

# --- CHES ---
ches <- read_csv(ches_file)
names(ches)
unique(ches$country)

# --- ESS ---
ess <- read_sav(ess_file)
nl  <- ess %>% filter(cntry == "NL")

nrow(nl)
print_labels(nl$prtvtinl)
nl %>% count(prtvtinl) %>% arrange(desc(n))
table(nl$gincdif, useNA = "ifany")
table(nl$freehms, useNA = "ifany")
names(nl)[names(nl) %in% c("agea", "gndr", "eisced", "region", "pspwght", "pweight",
                           "imwbcnt", "imbgeco")]

# CHES uses numbers as country codes. Check with the party names that 10 is the Netherlands
ches %>% filter(country == 10) %>% select(party_id, party, family, vote, lrecon, galtan, lrgen)