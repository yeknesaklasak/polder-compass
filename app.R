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
                                         agea, gndr, eisced))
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
                          TRUE ~ NA_character_)
  ) %>%
  select(econ, cult, party, w, age_group, gender, education)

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
polar <- function(d) {
  se <- wsd(d$econ, d$w); sc <- wsd(d$cult, d$w)
  list(n = nrow(d), econ = se, cult = sc, index = sqrt(se^2 + sc^2))
}
fmt <- function(x) ifelse(is.na(x), "n/a", sprintf("%.2f", x))

baseline <- polar(nl)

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
      plotlyOutput("compass", height = "620px"),
      helpText("Red dots = average position of each party's voters (ESS Round 11). ",
               "Triangles = expert placement of the party (CHES 2024).")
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
                econ = weighted.mean(econ, w, na.rm = TRUE),
                cult = weighted.mean(cult, w, na.rm = TRUE),
                .groups = "drop") %>%
      left_join(party_info, by = c("party" = "prtvtinl")) %>%
      filter(n >= input$min_n)
  })
  
  output$stats <- renderUI({
    s <- polar(filtered())
    tagList(
      h4("Selected group"),
      p(strong("Respondents: "), s$n),
      p(strong("Polarization index: "), fmt(s$index)),
      p("Economic spread: ", fmt(s$econ)),
      p("Cultural spread: ", fmt(s$cult)),
      if (s$n < 30) p(style = "color:#b00;", "Fewer than 30 respondents: interpret with caution."),
      hr(),
      h4("All Dutch respondents"),
      p(strong("Polarization index: "), fmt(baseline$index)),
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
}

shinyApp(ui, server)