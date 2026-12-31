library(shiny)
library(bslib)
library(tidyverse)
library(haven)
library(plotly)

# ---------- Colours used in every chart ----------
voter_colour  <- "#c0392b"                       # voters (ESS)
expert_colour <- "#5b6770"                       # experts (CHES)
text_colour   <- "#2b2f33"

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

# Scores for all respondents, so every country is measured in the same way
ess <- ess %>%
  mutate(
    country = as.character(as_factor(cntry)),
    econ  = to10(gincdif, 1, 5),                 # 0 = left, 10 = right
    cult  = rowMeans(cbind(
      to10(freehms, 1, 5),                       # high = TAN
      10 - as.numeric(imwbcnt),                  # reversed: high = restrictive
      10 - as.numeric(imbgeco)
    ), na.rm = TRUE),
    w     = as.numeric(pspwght)                  # ESS post-stratification weight
  )

nl <- ess %>%
  filter(cntry == "NL") %>%
  mutate(
    party = as.numeric(prtvtinl),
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

party_info <- party_map %>%
  left_join(ches_nl, by = "ches_id") %>%
  # Side of the circle where the party name is written, so names do not overlap
  mutate(label_side = case_when(
    short %in% c("GL", "BBB", "CDA", "PvdA", "Volt") ~ "middle left",
    short %in% c("PvdD", "CU", "VVD", "PVV")         ~ "middle right",
    short %in% c("D66", "FvD")                       ~ "bottom center",
    TRUE                                              ~ "top center"),
    expert_side = case_when(short == "PvdA"              ~ "bottom right",
                            short %in% c("PvdD", "SP") ~ "bottom center",
                            TRUE                       ~ "top center"))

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

# ---------- Comparison with the other ESS countries ----------
# Bootstrap of the index and of the spread on each axis for one country
boot_spreads <- function(d, B = 1000) {
  n <- nrow(d)
  draws <- replicate(B, {
    i  <- sample.int(n, n, replace = TRUE)
    se <- wsd(d$econ[i], d$w[i]); sc <- wsd(d$cult[i], d$w[i])
    c(index = sqrt(se^2 + sc^2), econ = se, cult = sc)
  })
  as_tibble(t(draws))
}

set.seed(2026)                                   # Netherlands first: same CI as in the sidebar
country_boot <- ess %>%
  arrange(country != "Netherlands", country) %>%
  mutate(country = fct_inorder(country)) %>%
  nest(data = -country) %>%
  mutate(n = map_int(data, nrow),
         value = map(data, ~ as_tibble(polar(.x)[c("index", "econ", "cult")])),
         boots = map(data, boot_spreads)) %>%
  select(-data)

# One row per country for "index", "econ" or "cult"
country_table <- function(measure) {
  country_boot %>%
    transmute(country = as.character(country), n,
              value = map_dbl(value, measure),
              lo = map_dbl(boots, ~ quantile(.x[[measure]], 0.025)),
              hi = map_dbl(boots, ~ quantile(.x[[measure]], 0.975)),
              rank = rank(value))
}
# The rank of the Netherlands in every bootstrap round: how sure is the ranking?
nl_rank <- function(measure) {
  all <- sapply(country_boot$boots, function(b) b[[measure]])  # rows = rounds, columns = countries
  ranks <- rowSums(all < all[, 1]) + 1                         # column 1 = Netherlands
  round(quantile(ranks, c(0.025, 0.975)))
}
nl_row <- function(measure) country_stats[[measure]] %>% filter(country == "Netherlands")
measures <- c("Polarization index (both axes)" = "index",
              "Economic axis" = "econ", "Cultural axis" = "cult")
country_stats <- map(set_names(measures), country_table)
nl_ranks      <- map(set_names(measures), nl_rank)

# ---------- Results over time ----------
# Made once by prepare_trend.R from all ESS rounds (the raw file is 1.8 GB)
trend         <- read_csv("results/trend.csv", show_col_types = FALSE)
trend_slope   <- read_csv("results/trend_slope.csv", show_col_types = FALSE)
trend_gender  <- read_csv("results/trend_gender.csv", show_col_types = FALSE)
trend_rank    <- read_csv("results/trend_rank.csv", show_col_types = FALSE)
econ_check    <- read_csv("results/economic_check.csv", show_col_types = FALSE)

country_look <- tribble(
  ~country,      ~colour,      ~symbol,
  "Belgium",     "#2a78d6",    "square",
  "Germany",     "#1baf7a",    "diamond",
  "France",      "#eda100",    "triangle-up",
  "Sweden",      "#4a3aa7",    "triangle-down",
  "Netherlands", voter_colour, "circle"          # last = drawn on top
)

# Warning for the economic axis, with the result of the check on six questions
econ_note <- function() {
  six <- econ_check %>% filter(questions == "six")
  div(class = "alert alert-warning small py-2",
      strong("Read the economic axis with care: "),
      "it uses one question, about income differences. ESS Rounds 4 and 8 asked five more economic ",
      paste0("questions. With all six the Netherlands was number ",
             paste0(six$nl_rank, " of ", six$countries, " (Round ", six$round, ")", collapse = " and "),
             ", so much less polarized than with one question."))
}

# ---------- Province map ----------
# Borders: CBS / PDOK 2023, simplified by cartomap (see README)
province_geo <- jsonlite::fromJSON("geo/provincie_2023.geojson",
                                   simplifyVector = FALSE)$features

# One province -> data frame of border points. A province can have several
# rings (islands, inner water); an NA row between rings lifts the pen.
province_shape <- function(feature) {
  g <- feature$geometry
  polygons <- if (g$type == "Polygon") list(g$coordinates) else g$coordinates
  rings <- map(list_flatten(polygons), function(ring) {
    tibble(lon = map_dbl(ring, 1), lat = map_dbl(ring, 2))
  })
  biggest <- rings[[which.max(map_dbl(rings, nrow))]]
  list(border = bind_rows(map(rings, ~ add_row(.x, lon = NA, lat = NA))),
       label_lon = mean(range(biggest$lon)),
       label_lat = mean(range(biggest$lat)))
}
province_shapes <- map(province_geo, province_shape)
# PV21 is named in Frisian in the CBS file; the ESS calls it Friesland
names(province_shapes) <- map_chr(province_geo, ~ if (.x$properties$statcode == "PV21")
  "Friesland" else .x$properties$statnaam)
# Move three labels away from the dashed borders
label_spots <- list(Groningen = c(6.69, 53.30), Flevoland = c(5.44, 52.40),
                    Zeeland = c(3.80, 51.49))
for (name in names(label_spots)) {
  province_shapes[[name]]$label_lon <- label_spots[[name]][1]
  province_shapes[[name]]$label_lat <- label_spots[[name]][2]
}
stopifnot(setequal(names(province_shapes), province_stats$province))

small_n <- 60                                    # fewer respondents = dashed border
map_colours <- c("#fee5d9", "#ef6548")           # light = low, dark = high

province_map <- function() {
  d <- province_stats %>%
    mutate(small = n < small_n,
           fill  = scales::col_numeric(map_colours, range(index))(index),
           lon   = map_dbl(province, ~ province_shapes[[.x]]$label_lon),
           lat   = map_dbl(province, ~ province_shapes[[.x]]$label_lat),
           hover = sprintf("<b>%s</b><br>Index: %.2f<br>95%% CI: %.2f-%.2f<br>Respondents: %d%s",
                           province, index, lo, hi, n,
                           ifelse(small, "<br>Few respondents: read with care", ""))) %>%
    arrange(small)                               # dashed borders are drawn on top

  p <- plot_ly()
  for (i in seq_len(nrow(d))) {
    b <- province_shapes[[d$province[i]]]$border
    p <- p %>% add_trace(
      x = b$lon, y = b$lat, type = "scatter", mode = "lines",
      fill = "toself", fillcolor = d$fill[i], hoveron = "fills",
      line = list(color = if (d$small[i]) expert_colour else "#ffffff",
                  width = 1.5, dash = if (d$small[i]) "dash" else "solid"),
      text = d$hover[i], hoverinfo = "text", showlegend = FALSE)
  }
  # Province names are annotations, not points: points would catch the mouse
  # and hide the information box of the province below them.
  names_on_map <- pmap(list(d$lon, d$lat, d$province), function(lon, lat, province) {
    list(x = lon, y = lat, text = province, showarrow = FALSE,
         font = list(size = 11, color = text_colour))
  })
  p %>%
    # Two invisible points in the sea, only there to draw the colour bar
    add_trace(x = c(3.4, 3.4), y = c(53.5, 53.5), type = "scatter", mode = "markers",
              marker = list(size = 1, opacity = 0, color = range(d$index), showscale = TRUE,
                            colorscale = list(list(0, map_colours[1]), list(1, map_colours[2])),
                            colorbar = list(title = list(text = "Polarization index", side = "top"),
                                            orientation = "h", x = 0.5, y = -0.02, yanchor = "top",
                                            len = 0.4, thickness = 12, outlinewidth = 0)),
              hoverinfo = "skip", showlegend = FALSE) %>%
    layout(xaxis = list(visible = FALSE, fixedrange = TRUE),
           # 1 degree of latitude is longer than 1 degree of longitude at 52 N
           yaxis = list(visible = FALSE, fixedrange = TRUE,
                        scaleanchor = "x", scaleratio = 1 / cos(52.2 * pi / 180)),
           annotations = names_on_map,
           hoverlabel = list(align = "left", bgcolor = "#ffffff",
                             font = list(color = text_colour)),
           margin = list(l = 0, r = 0, t = 10, b = 60)) %>%
    config(displayModeBar = FALSE)
}

# ---------- User interface ----------
ui <- page_sidebar(
  title = "Polder Compass: political polarization in the Netherlands",
  window_title = "Polder Compass",
  theme = bs_theme(version = 5, primary = voter_colour, fg = text_colour, bg = "#ffffff") %>%
    bs_add_rules(".bslib-page-title { white-space: normal; }"),  # long title wraps on phones
  fillable = FALSE,
  sidebar = sidebar(
    width = 300,
    selectInput("edu", "Education level", c("All", "Low", "Medium", "High")),
    helpText("Low = lower secondary or less; Medium = upper secondary / vocational; High = bachelor or higher"),
    selectInput("age", "Age group", c("All", levels(nl$age_group))),
    selectInput("sex", "Gender", c("All", "Male", "Female")),
    sliderInput("min_n", "Minimum voters per party", 10, 60, 25, step = 5),
    checkboxInput("show_expert", "Show expert positions (CHES)", TRUE),
    uiOutput("stats")
  ),
  navset_card_underline(
    nav_panel("Compass",
      plotlyOutput("compass", height = "620px"),
      helpText("Circles = average position of each party's voters (ESS Round 11); ",
               "a bigger circle means more voters in the sample. ",
               "Triangles = expert placement of the party (CHES 2024).")
    ),
    nav_panel("Group differences",
      plotOutput("groups_plot", height = "460px"),
      helpText("Dot = polarization index of the group, line = 95% confidence interval ",
               "(1,000 bootstrap samples). Dashed line = all Dutch respondents."),
      h5("Are the differences bigger than chance?"),
      tableOutput("diff_table"),
      helpText("A difference is significant when its 95% CI does not include 0.")
    ),
    nav_panel("Provinces",
      plotlyOutput("province_map", height = "600px"),
      helpText("Darker = more polarized. A dashed border means fewer than ", small_n,
               " respondents: the value is uncertain. Move the mouse over a province for details."),
      plotOutput("province_plot", height = "480px"),
      helpText("All respondents per province (filters are not applied here). ",
               "Provinces with few respondents have wide intervals, so read the ranking with care.")
    ),
    nav_panel("Countries",
      radioButtons("measure", "What to compare", measures, inline = TRUE),
      uiOutput("country_text"),
      plotOutput("country_plot", height = "720px"),
      helpText("All respondents per country, ESS Round 11 (filters are not applied here). ",
               "Dot = value of the country, line = 95% confidence interval (1,000 bootstrap samples). ",
               "Dashed line = the Netherlands. Countries with overlapping lines can change places.")
    ),
    nav_panel("Over time",
      radioButtons("trend_measure", "What to compare", measures, inline = TRUE),
      uiOutput("trend_text"),
      plotlyOutput("trend_plot", height = "460px"),
      helpText("ESS Rounds 1 to 11. Every round is a new sample of different people. ",
               "Red band = 95% confidence interval for the Netherlands. Open markers = people filled in the ",
               "questionnaire without an interviewer (Germany and Sweden in 2020), so compare these points with care. ",
               "The vertical axis does not start at 0."),
      h5("Men and women in the Netherlands"),
      plotOutput("trend_gender_plot", height = "280px"),
      helpText("Polarization index of men minus women, with 95% confidence interval. ",
               "Above 0 = the opinions of men are further apart. ",
               "The interval stays above 0 in ", sum(trend_gender$lo > 0), " of ", nrow(trend_gender), " rounds.")
    )
  )
)

# Shared look of the two interval charts
theme_app <- function() {
  theme_minimal(base_size = 14) +
    theme(text = element_text(colour = text_colour),
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank(),
          strip.text.y = element_text(angle = 0, face = "bold", hjust = 0))
}

# One block of numbers in the sidebar: a big index with small lines below it
stats_block <- function(title, index, ci, ...) {
  div(class = "border-top pt-3 mt-2",
      div(class = "fw-bold", title),
      div(span(class = "fs-2 fw-bold text-primary", index),
          span(class = "text-muted", " polarization index")),
      div(class = "small text-muted", str_remove_all(ci, "[()]")),
      div(class = "small mt-2", ...))
}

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
      stats_block("Selected group", fmt(s$index), ci_text(b),
        div("Respondents: ", s$n),
        div("Economic spread: ", fmt(s$econ)),
        div("Cultural spread: ", fmt(s$cult)),
        if (s$n < 30) div(class = "text-danger", "Fewer than 30 respondents: interpret with caution.")),
      div(class = "border-top pt-3 mt-3 small",
        div(class = "fw-bold", "Dalton index (0-10), ", nrow(pm), " parties"),
        div(paste0("Experts: economic ", fmt(dalton(pm$econ_expert, pm$share)),
                   ", cultural ", fmt(dalton(pm$cult_expert, pm$share)))),
        div(paste0("Voters: economic ", fmt(dalton(pm$econ, pm$share)),
                   ", cultural ", fmt(dalton(pm$cult, pm$share))))),
      div(class = "mt-3",
        stats_block("All Dutch respondents", fmt(baseline$index), ci_text(baseline_boot),
          div("Economic spread: ", fmt(baseline$econ)),
          div("Cultural spread: ", fmt(baseline$cult)),
          div("Rank: ", nl_row("index")$rank, " of ", nrow(country_boot),
              " countries (1 = least polarized)")))
    )
  })

  output$compass <- renderPlotly({
    pm <- party_means()
    validate(need(nrow(pm) > 0, "Not enough respondents for this selection."))

    p <- plot_ly()
    if (input$show_expert) {
      ex <- pm %>% filter(!is.na(econ_expert))
      p <- p %>% add_trace(
        data = ex, x = ~econ_expert, y = ~cult_expert, name = "Experts",
        type = "scatter", mode = "markers+text",
        text = ~short, textposition = ~expert_side,
        textfont = list(size = 11, color = expert_colour),
        marker = list(symbol = "triangle-up", size = 11, color = expert_colour),
        hovertext = ~sprintf("<b>%s</b> (experts)<br>Economic: %.1f<br>Cultural: %.1f",
                             short, econ_expert, cult_expert),
        hoverinfo = "text")
    }
    p <- p %>% add_trace(
      data = pm, x = ~econ, y = ~cult, name = "Voters",
      type = "scatter", mode = "markers+text",
      text = ~short, textposition = ~label_side,
      textfont = list(size = 12, color = text_colour),
      marker = list(size = ~8 + 1.1 * sqrt(n), sizemode = "diameter",
                    color = voter_colour, opacity = 0.8,
                    line = list(color = "#ffffff", width = 1.5)),
      hovertext = ~sprintf("<b>%s</b> (voters)<br>Economic: %.1f<br>Cultural: %.1f<br>Voters in sample: %d",
                           short, econ, cult, n),
      hoverinfo = "text")

    axis <- function(title) list(title = title, range = c(-0.2, 10.4), dtick = 2.5,
                                 zeroline = FALSE, gridcolor = "#eef0f2")
    middle <- function(...) list(type = "line", layer = "below",
                                 line = list(color = "#b9c0c6", width = 1.5), ...)
    corner <- function(x, y, text, xanchor) list(
      x = x, y = y, text = text, xanchor = xanchor, showarrow = FALSE,
      font = list(size = 12, color = "#8a939b"))
    p %>%
      layout(xaxis = axis("Economic: Left (0) - Right (10)"),
             yaxis = axis("Cultural: GAL (0) - TAN (10)"),
             shapes = list(middle(x0 = 5, x1 = 5, y0 = 0, y1 = 10),
                           middle(x0 = 0, x1 = 10, y0 = 5, y1 = 5)),
             annotations = list(corner(0, 10.2, "Left, TAN", "left"),
                                corner(10, 10.2, "Right, TAN", "right"),
                                corner(0, 0.1, "Left, GAL", "left"),
                                corner(10, 0.1, "Right, GAL", "right")),
             font = list(color = text_colour),
             hoverlabel = list(align = "left", bgcolor = "#ffffff",
                               font = list(color = text_colour)),
             legend = list(orientation = "h", x = 0, y = 1.08, itemsizing = "constant"),
             margin = list(t = 20)) %>%
      config(displayModeBar = FALSE)
  })

  output$groups_plot <- renderPlot({
    ggplot(group_stats, aes(x = index, y = group)) +
      geom_vline(xintercept = baseline$index, linetype = "dashed", colour = "grey50") +
      geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.25, colour = "grey30") +
      geom_point(size = 3.5, colour = voter_colour) +
      facet_grid(dimension ~ ., scales = "free_y", space = "free_y") +
      labs(x = "Polarization index (95% CI)", y = NULL) +
      theme_app()
  })

  output$diff_table <- renderTable(diff_table, digits = 2)

  output$province_map <- renderPlotly(province_map())

  output$country_text <- renderUI({
    r <- nl_ranks[[input$measure]]
    # Highest possible value: half of the people at each end of the scale(s)
    top <- if (input$measure == "index") "7.1" else "5"
    p(strong("The Netherlands is number ", nl_row(input$measure)$rank, " of ",
             nrow(country_boot), " (1 = least polarized)."),
      sprintf("Because this is a sample, its place could be between %.0f and %.0f.", r[1], r[2]),
      sprintf("Scale: 0 = everyone has the same opinion, %s = half of the people at each opposite end.", top)) %>%
      tagList(if (input$measure == "econ") econ_note())
  })

  output$trend_text <- renderUI({
    s <- trend_slope %>% filter(measure == input$trend_measure)
    direction <- if (s$hi < 0) "went down" else if (s$lo > 0) "went up" else "did not clearly change"
    tagList(
      p(strong("Dutch polarization ", direction, " between 2002 and 2023: "),
        sprintf("%+.2f per 10 years (95%% CI %+.2f to %+.2f).", s$change_per_10_years, s$lo, s$hi),
        if (input$trend_measure == "cult")
          sprintf("In %d of %d rounds the Netherlands was the least polarized country of all on this axis.",
                  sum(trend_rank$cult == 1), nrow(trend_rank))),
      if (input$trend_measure == "econ") econ_note())
  })

  output$trend_plot <- renderPlotly({
    d <- trend %>% filter(measure == input$trend_measure)
    nl_line <- d %>% filter(country == "Netherlands")
    p <- plot_ly() %>%
      add_ribbons(data = nl_line, x = ~year, ymin = ~lo, ymax = ~hi, fillcolor = "rgba(192,57,43,0.15)",
                  line = list(width = 0), hoverinfo = "skip", showlegend = FALSE)
    for (i in seq_len(nrow(country_look))) {
      look  <- country_look[i, ]
      one   <- d %>% filter(country == look$country)
      is_nl <- look$country == "Netherlands"
      p <- p %>% add_trace(
        data = one, x = ~year, y = ~value, name = look$country,
        type = "scatter", mode = "lines+markers",
        line = list(color = look$colour, width = if (is_nl) 3.5 else 1.5),
        marker = list(color = ifelse(one$self_completion, "#ffffff", look$colour), size = if (is_nl) 9 else 7,
                      symbol = look$symbol, line = list(color = look$colour, width = 1.5)),
        text = ~sprintf("<b>%s</b>, %d (Round %d)<br>Value: %.2f<br>95%% CI: %.2f-%.2f<br>Respondents: %d%s",
                        country, year, round, value, lo, hi, n,
                        ifelse(self_completion, "<br>Without interviewer", "")),
        hoverinfo = "text")
    }
    p %>%
      layout(xaxis = list(title = "", tickvals = unique(d$year), gridcolor = "#ffffff", fixedrange = TRUE),
             yaxis = list(title = names(measures)[measures == input$trend_measure],
                          gridcolor = "#eef0f2", fixedrange = TRUE),
             font = list(color = text_colour),
             hoverlabel = list(align = "left", bgcolor = "#ffffff", font = list(color = text_colour)),
             legend = list(orientation = "h", x = 0, y = 1.12, traceorder = "reversed"),
             margin = list(t = 20)) %>%
      config(displayModeBar = FALSE)
  })

  output$trend_gender_plot <- renderPlot({
    ggplot(trend_gender, aes(x = factor(year), y = gap)) +
      geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
      geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2, colour = "grey30") +
      geom_point(size = 3.5, colour = voter_colour) +
      labs(x = NULL, y = "Men minus women") +
      theme_app() +
      theme(panel.grid.major.y = element_line(colour = "#eef0f2"),
            panel.grid.major.x = element_blank())
  })

  output$country_plot <- renderPlot({
    d <- country_stats[[input$measure]] %>%
      mutate(country = fct_reorder(country, -value),
             is_nl = country == "Netherlands")
    ggplot(d, aes(x = value, y = country, colour = is_nl)) +
      geom_vline(xintercept = d$value[d$is_nl], linetype = "dashed", colour = "grey50") +
      geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.3) +
      geom_point(aes(size = is_nl)) +
      geom_text(data = filter(d, is_nl), aes(x = hi, label = sprintf("%.2f", value)),
                hjust = -0.3, size = 5, fontface = "bold") +
      scale_colour_manual(values = c(`FALSE` = expert_colour, `TRUE` = voter_colour), guide = "none") +
      scale_size_manual(values = c(`FALSE` = 2.8, `TRUE` = 4.5), guide = "none") +
      labs(x = paste0(names(measures)[measures == input$measure], ", 95% CI"), y = NULL) +
      theme_app()
  })

  output$province_plot <- renderPlot({
    ggplot(province_stats, aes(x = index, y = label)) +
      geom_vline(xintercept = baseline$index, linetype = "dashed", colour = "grey50") +
      geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.3, colour = "grey30") +
      geom_point(size = 3.5, colour = voter_colour) +
      labs(x = "Polarization index (95% CI)", y = NULL) +
      theme_app()
  })
}

shinyApp(ui, server)
