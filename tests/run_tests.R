# Automatic tests. Run from the project folder:  Rscript tests/run_tests.R
# GitHub runs the same file after every push (.github/workflows/ci.yml).

library(testthat)
library(shiny)

project <- normalizePath(".")
stopifnot(file.exists(file.path(project, "app.R")))
source("tests/make_test_data.R")

# Work in a temporary copy of the project, so the real files in data/ are not used
sandbox <- file.path(tempdir(), "polder_test")
dir.create(sandbox)
file.copy(file.path(project, c("app.R", "prepare_data.R", "compare_countries.R", "geo", "results")),
          sandbox, recursive = TRUE)
make_test_data(file.path(sandbox, "data"))
setwd(sandbox)

# Load the app one time; all its functions and tables are then in `app`
app <- new.env()
source("app.R", local = app)

# ---------- 1) Formulas: examples where the right answer is known ----------
test_that("answers are rescaled to 0-10", {
  expect_equal(app$to10(c(1, 3, 5), 1, 5), c(0, 5, 10))
})

test_that("weighted standard deviation is correct", {
  expect_equal(app$wsd(c(0, 10), c(1, 1)), 5)
  expect_equal(app$wsd(c(4, 4, 4), c(1, 2, 3)), 0)
  expect_equal(app$wsd(c(0, 10, NA), c(1, 1, 1)), 5)       # missing answers are ignored
  expect_equal(app$wsd(c(0, 10), c(3, 1)), sqrt(18.75))    # weights are used
})

test_that("polarization index has the right minimum and maximum", {
  expect_equal(app$polar_index(c(5, 5), c(5, 5), c(1, 1)), 0)
  expect_equal(app$polar_index(c(0, 10), c(0, 10), c(1, 1)), sqrt(50))
})

test_that("Dalton index has the right minimum and maximum", {
  expect_equal(app$dalton(c(5, 5), c(0.5, 0.5)), 0)
  expect_equal(app$dalton(c(0, 10), c(0.5, 0.5)), 10)
})

# ---------- 2) Saved results for the "Over time" tab ----------
test_that("trend tables are complete", {
  expect_equal(nrow(filter(app$trend, country == "Netherlands")), 11 * 3)   # rounds x measures
  expect_setequal(app$trend$country, app$country_look$country)
  expect_setequal(app$trend_slope$measure, app$measures)
  expect_equal(app$trend_gender$round, 1:11)
  expect_equal(app$trend_rank$round, 1:11)
})

test_that("every value is inside its confidence interval", {
  expect_true(all(app$trend$lo <= app$trend$value & app$trend$value <= app$trend$hi))
  expect_true(all(app$trend_gender$lo <= app$trend_gender$gap &
                    app$trend_gender$gap <= app$trend_gender$hi))
})

# ---------- 3) The app itself ----------
test_that("all tabs work", {
  testServer(app$server, {
    session$setInputs(edu = "All", age = "All", sex = "All", min_n = 25, show_expert = TRUE,
                      measure = "index", trend_measure = "index")
    expect_equal(nrow(filtered()), 900)
    for (id in c("stats", "compass", "groups_plot", "diff_table", "province_map",
                 "province_plot", "country_text", "country_plot",
                 "trend_text", "trend_plot", "trend_gender_plot")) {
      expect_no_error(output[[id]])
    }
    # The other two measures
    for (m in c("econ", "cult")) {
      session$setInputs(measure = m, trend_measure = m)
      expect_no_error(output$country_text)
      expect_no_error(output$country_plot)
      expect_no_error(output$trend_text)
      expect_no_error(output$trend_plot)
    }
  })
})

test_that("filters select the right respondents", {
  testServer(app$server, {
    session$setInputs(edu = "High", age = "60+", sex = "Female", min_n = 10, show_expert = FALSE)
    d <- filtered()
    expect_gt(nrow(d), 0)
    expect_true(all(d$education == "High" & d$age_group == "60+" & d$gender == "Female"))
  })
})

# ---------- 4) The other scripts ----------
test_that("the analysis scripts run", {
  expect_no_error(capture.output(source("prepare_data.R", local = new.env())))
  expect_no_error(capture.output(source("compare_countries.R", local = new.env())))
})

test_that("prepare_trend.R has no syntax errors", {     # it needs the 1.8 GB file to run
  expect_no_error(parse(file.path(project, "prepare_trend.R")))
})

cat("\nAll tests passed.\n")
