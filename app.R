library(shiny)
library(tidyverse)
library(haven)
library(plotly)

# ---------- Data preparation (runs once at startup) ----------
# Rescale a variable from its original range (lo-hi) to 0-10
to10 <- function(x, lo, hi) (as.numeric(x) - lo) / (hi - lo) * 10

ess_file  <- list.files("data", pattern = "\\.sav$", full.names = TRUE)
ches_file <- list.files("data", pattern = "\\.csv$", full.names = TRUE)

# Read only the columns we need (much faster than all 691)
ess <- read_sav(ess_file, col_select = c(cntry, prtvtinl, gincdif, freehms,
                                         imwbcnt, imbgeco, pspwght,
                                         agea, gndr, eisced, region))
ches <- read_csv(ches_file, show_col_types = FALSE)

nl <- ess %>%
  filter(cntry == "NL") %>%
  mutate(
    econ  = to10(gincdif, 1, 5),                 # 0 = left, 10 = right
    cult  = rowMeans(cbind(
      to10(freehms, 1, 5),                       # high = TAN
      10 - as.numeric(imwbcnt),                  # reversed: high = restrictive
      10 - as.numeric(imbgeco)
    ), na.rm = TRUE),
    party = as.numeric(prtvtinl),
    w     = as.numeric(pspwght),                 # ESS post-stratification weight
    age_group = cut(as.numeric(agea), breaks = c(14, 29, 44, 59, Inf),
                    labels = c("15-29", "30-44", "45-59", "60+")),
    gender = case_when(as.numeric(gndr) == 1 ~ "Male",
                       as.numeric(gndr) == 2 ~ "Female",
                       TRUE ~ NA_character_),
    # ISCED groups: 1-2 lower secondary or less, 3-5 upper secondary/vocational, 6-7 tertiary
    education = case_when(as.numeric(eisced) %in% 1:2 ~ "Low",
                          as.numeric(eisced) %in% 3:5 ~ "Medium",
                          as.numeric(eisced) %in% 6:7 ~ "High",
                          TRUE ~ NA_character_),
    # Province (NUTS 2 region), e.g. "Friesland (NL)" -> "Friesland"
    province = str_remove(as.character(as_factor(region)), " \\(NL\\)$")
  ) %>%
  select(econ, cult, party, w, age_group, gender, education, province)

# Map ESS party codes to CHES party ids (NA = not in CHES)
party_map <- tribble(
  ~prtvtinl, ~ches_id, ~short,
  1, 1003, "VVD",    2, 1002, "PvdA",   3, 1017, "PVV",
  4, 1014, "SP",     5, 1001, "CDA",    6, 1004, "D66",
  7, 1016, "CU",     8, 1005, "GL",     9, 1006, "SGP",
  10, 1018, "PvdD",  11, NA_real_, "50PLUS", 12, 1050, "DENK",
  13, 1051, "FvD",   14, NA_real_, "Bij1",   15, 1052, "Volt",
  16, NA_real_, "JA21", 17, 1054, "BBB"
)

ches_nl <- ches %>%
  filter(country == 10) %>%                      # Netherlands = 10
  select(ches_id = party_id, econ_expert = lrecon, cult_expert = galtan)

party_info <- party_map %>% left_join(ches_nl, by = "ches_id")

# Weighted standard deviation (how spread out opinions are)
wsd <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  x <- x[ok]; w <- w[ok]
  if (length(x) < 2) return(NA_real_)
  m <- weighted.mean(x, w)
  sqrt(sum(w * (x - m)^2) / sum(w))
}

# Polarization index = combined spread on both axes (0-10 scale)
polar_index <- function(econ, cult, w) sqrt(wsd(econ, w)^2 + wsd(cult, w)^2)

polar <- function(d) {
  se <- wsd(d$econ, d$w); sc <- wsd(d$cult, d$w)
  list(n = nrow(d), econ = se, cult = sc, index = sqrt(se^2 + sc^2))
}
fmt <- function(x) ifelse(is.na(x), "n/a", sprintf("%.2f", x))

# ---------- Bootstrap: how sure are we about the index? ----------
# Draw the same number of respondents again, with replacement, B times and
# compute the index each time. The middle 95% of these values is the
# 95% confidence interval (CI).
boot_index <- function(d, B = 1000) {
  n <- nrow(d)
  if (n < 2) return(rep(NA_real_, B))
  replicate(B, {
    i <- sample.int(n, n, replace = TRUE)
    polar_index(d$econ[i], d$cult[i], d$w[i])
  })
}
ci_text <- function(b) {
  q <- quantile(b, c(0.025, 0.975), na.rm = TRUE)
  if (any(is.na(q))) return("")
  sprintf(" (95%% CI %.2f-%.2f)", q[1], q[2])
}

# ---------- Dalton polarization index (Dalton 2008) ----------
# How far apart the parties are, weighted by vote share.
# 0 = all parties at the same place, 10 = half at each end of the scale.
dalton <- function(pos, share) {
  ok <- !is.na(pos) & !is.na(share)
  pos <- pos[ok]; share <- share[ok] / sum(share[ok])
  if (length(pos) < 2) return(NA_real_)
  m <- sum(share * pos)
  10 * sqrt(sum(share * ((pos - m) / 5)^2))
}

set.seed(2026)                                   # same CIs every time the app starts
baseline <- polar(nl)
baseline_boot <- boot_index(nl)

# Index with CI for every education, age and gender group (fixed, all respondents)
group_stats <- bind_rows(
  nl %>% filter(!is.na(education)) %>% mutate(dimension = "Education", group = education),
  nl %>% filter(!is.na(age_group)) %>% mutate(dimension = "Age", group = as.character(age_group)),
  nl %>% filter(!is.na(gender))    %>% mutate(dimension = "Gender", group = gender)
) %>%
  nest(data = -c(dimension, group)) %>%
  mutate(n     = map_int(data, nrow),
         index = map_dbl(data, ~ polar_index(.x$econ, .x$cult, .x$w)),
         boots = map(data, boot_index),
         lo    = map_dbl(boots, ~ quantile(.x, 0.025)),
         hi    = map_dbl(boots, ~ quantile(.x, 0.975)),
         dimension = factor(dimension, levels = c("Education", "Age", "Gender")),
         group = factor(group, levels = rev(c("Low", "Medium", "High",
                                              levels(nl$age_group),
                                              "Male", "Female"))))

# Is the difference between two groups bigger than chance?
# If the 95% CI of the difference does not include 0, it is significant.
group_diff <- function(a, b) {
  ga <- group_stats %>% filter(group == a)
  gb <- group_stats %>% filter(group == b)
  d  <- ga$boots[[1]] - gb$boots[[1]]
  q  <- quantile(d, c(0.025, 0.975))
  tibble(Comparison = paste(a, "vs", b),
         Difference = ga$index - gb$index,
         `CI low` = q[1], `CI high` = q[2],
         Significant = ifelse(q[1] > 0 | q[2] < 0, "yes", "no"))
}
diff_table <- bind_rows(group_diff("Low", "High"),
                        group_diff("60+", "15-29"),
                        group_diff("Male", "Female"))

# Index with CI per province (fixed, all respondents)
province_stats <- nl %>%
  filter(!is.na(province)) %>%
  nest(data = -province) %>%
  mutate(n     = map_int(data, nrow),
         index = map_dbl(data, ~ polar_index(.x$econ, .x$cult, .x$w)),
         boots = map(data, boot_index),
         lo    = map_dbl(boots, ~ quantile(.x, 0.025)),
         hi    = map_dbl(boots, ~ quantile(.x, 0.975)),
         label = paste0(province, " (n = ", n, ")"),
         label = fct_reorder(label, index))

# ---------- User interface ----------
ui <- fluidPage(
  titlePanel("Polder Compass: political polarization in the Netherlands"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput("edu", "Education level", c("All", "Low", "Medium", "High")),
      helpText("Low = lower secondary or less; Medium = upper secondary / vocational; High = bachelor or higher"),
      selectInput("age", "Age group", c("All", levels(nl$age_group))),
      selectInput("sex", "Gender", c("All", "Male", "Female")),
      sliderInput("min_n", "Minimum voters per party", 10, 60, 25, step = 5),
      checkboxInput("show_expert", "Show expert positions (CHES)", TRUE),
      hr(),
      uiOutput("stats")
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Compass",
          plotlyOutput("compass", height = "620px"),
          helpText("Red dots = average position of each party's voters (ESS Round 11). ",
                   "Triangles = expert placement of the party (CHES 2024).")
        ),
        tabPanel("Group differences",
          plotOutput("groups_plot", height = "480px"),
          helpText("Dot = polarization index of the group, line = 95% confidence interval ",
                   "(1,000 bootstrap samples). Dashed line = all Dutch respondents."),
          h4("Are the differences bigger than chance?"),
          tableOutput("diff_table"),
          helpText("A difference is significant when its 95% CI does not include 0.")
        ),
        tabPanel("Provinces",
          plotOutput("province_plot", height = "520px"),
          helpText("All respondents per province (filters are not applied here). ",
                   "Provinces with few respondents have wide intervals, so read the ranking with care.")
        )
      )
    )
  )
)

# ---------- Server ----------
server <- function(input, output, session) {

  # Respondents matching the selected filters
  filtered <- reactive({
    d <- nl
    if (input$edu != "All") d <- d %>% filter(education == input$edu)
    if (input$age != "All") d <- d %>% filter(age_group == input$age)
    if (input$sex != "All") d <- d %>% filter(gender == input$sex)
    d
  })

  # Average voter position per party within the selected group
  party_means <- reactive({
    filtered() %>%
      filter(party %in% party_map$prtvtinl) %>%
      group_by(party) %>%
      summarise(n = n(),
                share = sum(w),                    # weighted number of voters
                econ = weighted.mean(econ, w, na.rm = TRUE),
                cult = weighted.mean(cult, w, na.rm = TRUE),
                .groups = "drop") %>%
      left_join(party_info, by = c("party" = "prtvtinl")) %>%
      filter(n >= input$min_n)
  })

  output$stats <- renderUI({
    d <- filtered()
    s <- polar(d)
    set.seed(2026)
    b <- boot_index(d, B = 500)
    # Dalton index for the parties on the compass that have an expert position
    pm <- party_means() %>% filter(!is.na(econ_expert))
    tagList(
      h4("Selected group"),
      p(strong("Respondents: "), s$n),
      p(strong("Polarization index: "), fmt(s$index), ci_text(b)),
      p("Economic spread: ", fmt(s$econ)),
      p("Cultural spread: ", fmt(s$cult)),
      if (s$n < 30) p(style = "color:#b00;", "Fewer than 30 respondents: interpret with caution."),
      p(strong("Dalton index (0-10), ", nrow(pm), " parties:")),
      p(paste0("Experts: economic ", fmt(dalton(pm$econ_expert, pm$share)),
               ", cultural ", fmt(dalton(pm$cult_expert, pm$share)))),
      p(paste0("Voters: economic ", fmt(dalton(pm$econ, pm$share)),
               ", cultural ", fmt(dalton(pm$cult, pm$share)))),
      hr(),
      h4("All Dutch respondents"),
      p(strong("Polarization index: "), fmt(baseline$index), ci_text(baseline_boot)),
      p("Economic spread: ", fmt(baseline$econ)),
      p("Cultural spread: ", fmt(baseline$cult))
    )
  })

  output$compass <- renderPlotly({
    pm <- party_means()
    validate(need(nrow(pm) > 0, "Not enough respondents for this selection."))

    p <- ggplot() +
      geom_hline(yintercept = 5, colour = "grey80") +
      geom_vline(xintercept = 5, colour = "grey80")

    if (input$show_expert) {
      ex <- pm %>% filter(!is.na(econ_expert))
      p <- p + geom_point(data = ex,
                          aes(econ_expert, cult_expert,
                              text = paste0(short, " (expert)")),
                          shape = 17, size = 3, colour = "grey30")
    }

    p <- p +
      geom_point(data = pm,
                 aes(econ, cult, size = n,
                     text = paste0(short, "<br>voters in sample: ", n)),
                 colour = "#d62728") +
      geom_text(data = pm, aes(econ, cult, label = short),
                vjust = -1.2, size = 3) +
      scale_size_continuous(range = c(3, 9)) +
      coord_cartesian(xlim = c(0, 10), ylim = c(0, 10)) +
      labs(x = "Economic: Left (0) - Right (10)",
           y = "Cultural: GAL (0) - TAN (10)") +
      theme_minimal() +
      theme(legend.position = "none")

    ggplotly(p, tooltip = "text")
  })

  output$groups_plot <- renderPlot({
    ggplot(group_stats, aes(x = index, y = group)) +
      geom_vline(xintercept = baseline$index, linetype = "dashed", colour = "grey50") +
      geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.25, colour = "grey30") +
      geom_point(size = 3.5, colour = "#d62728") +
      facet_grid(dimension ~ ., scales = "free_y", space = "free_y") +
      labs(x = "Polarization index (95% CI)", y = NULL) +
      theme_minimal(base_size = 14)
  })

  output$diff_table <- renderTable(diff_table, digits = 2)

  output$province_plot <- renderPlot({
    ggplot(province_stats, aes(x = index, y = label)) +
      geom_vline(xintercept = baseline$index, linetype = "dashed", colour = "grey50") +
      geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.3, colour = "grey30") +
      geom_point(size = 3.5, colour = "#d62728") +
      labs(x = "Polarization index (95% CI)", y = NULL) +
      theme_minimal(base_size = 14)
  })
}

shinyApp(ui, server)
