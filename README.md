# Polder Compass

[![CI](https://github.com/yeknesaklasak/polder-compass/actions/workflows/ci.yml/badge.svg)](https://github.com/yeknesaklasak/polder-compass/actions/workflows/ci.yml)

Polder Compass is an R Shiny app about political polarization in the Netherlands.
It places Dutch parties on a two-axis compass:

- **x-axis, economic:** left (0) to right (10)
- **y-axis, cultural:** GAL (0, green / alternative / libertarian) to TAN (10, traditional / authoritarian / nationalist)

For every party the app shows two points:

- a **red dot**: the weighted average position of the party's voters, from the European Social Survey (ESS) Round 11, Dutch respondents only;
- a **grey triangle**: the position experts give the party, from the Chapel Hill Expert Survey (CHES) 2024.

In the sidebar you can filter the voters by education level, age group and gender,
set the minimum number of voters a party needs to be shown (10 to 60, default 25),
and switch the expert triangles on or off. The sidebar also shows a polarization
index for the selected group, with its 95% confidence interval, next to the value
for all Dutch respondents, and the Dalton index of the parties on the compass
(for the expert positions and for the voter averages).
When a selection has fewer than 30 respondents the app shows a warning.

The app has five tabs:

- **Compass:** the party compass described above.
- **Group differences:** the polarization index with its 95% confidence interval for
  every education, age and gender group, and a table that tests three differences
  (low vs high education, 60+ vs 15-29, men vs women).
- **Provinces:** a map of the polarization index in the 12 provinces, and a chart with
  the 95% confidence intervals (all respondents; the sidebar filters are not used here).
  Provinces with fewer than 60 respondents have a dashed border on the map.
- **Countries:** the same index for all 30 countries in ESS Round 11, with 95% confidence
  intervals, for both axes together or for one axis. It also shows how certain the place
  of the Netherlands in the ranking is.
- **Over time:** the index in ESS Rounds 1 to 11 (2002-2023) for the Netherlands, Belgium,
  Germany, France and Sweden, the average change per 10 years, and the difference between
  Dutch men and women in every round.

Individual project, Semester 3 Data Dynamics (Data Science), NHL Stenden University of Applied Sciences, Emmen. Author: Ener Koray.

## Files

| File | What it does |
|---|---|
| `app.R` | The Shiny app. It reads the data, builds the scores at startup and draws the interactive compass (plotly). |
| `prepare_data.R` | First analysis step: party averages for all Dutch voters, a static compass plot (voter dot linked to expert triangle), and the correlation between voter positions and expert positions. |
| `compare_countries.R` | The polarization index for all 30 ESS Round 11 countries, with the same scores as the app, ranked from lowest to highest. |
| `prepare_trend.R` | Analyses all ESS rounds once and saves small result tables in `results/`. Only needed if you want to make the tables again. |
| `results/` | The result tables for the *Over time* tab (included in this repository, no raw data). |
| `tests/` | Automatic tests. They use a small, invented data set, so they also work without the real data. |
| `.github/workflows/ci.yml` | Runs the tests on GitHub after every push (CI). |
| `explore.R` | First look at the raw data: file names, party codes, answer counts, check that CHES country code 10 is the Netherlands. |
| `geo/provincie_2023.geojson` | Borders of the 12 provinces for the map (included in this repository). |
| `polder-compass.Rproj` | RStudio project file. Opening it sets the working directory to this folder. |
| `data/` | Put the downloaded data here (see below). The data is **not** in this repository. |

## Data (not included, download it yourself)

The raw data is not shared in this repository. Download these two files and put them in the `data/` folder.

### 1. ESS Round 11 (survey of voters)

- Where: the ESS Data Portal, <https://ess.sikt.no/>. You may need to log in with a free account to download.
- What: **ESS11 – integrated file**, in **SPSS format (`.sav`)**.
- File used in this project: `ESS11e04_2.sav` (edition 4.2, production date 2 July 2026, doi:10.21338/ess11e04_2).
- Optional: the codebook (`ESS11e04_2 codebook.html`) explains the variables.

### 2. CHES 2024 (expert survey of parties)

- Where: the Chapel Hill Expert Survey website, <https://www.chesdata.eu/>, 2024 Chapel Hill Expert Survey.
- What: the 2024 dataset in **CSV format (`.csv`)**.
- File used in this project: `CHES 2024 Final v2.csv`.
- Optional: the codebook (`CHES 2024 Codebook.pdf`) explains the variables `lrecon` and `galtan`.

### 3. All ESS rounds (only for `prepare_trend.R`)

- Where: the *Datafile Builder (Wizard)* in the ESS Data Portal, <https://ess.sikt.no/>.
- What: all countries, all rounds, SPSS format. The download is called `Datafile.zip`.
- Put the zip file, without opening it, in `data/all_rounds/`. The app does not need this file.
- Round 11 in this file is edition 4.3. Compared with edition 4.2 only the weights of Iceland are different.

### Folder layout

```
polder-compass/
├── app.R
├── prepare_data.R
├── compare_countries.R
├── prepare_trend.R
├── explore.R
├── polder-compass.Rproj
├── README.md
├── geo/
│   └── provincie_2023.geojson
├── results/
├── tests/
│   ├── make_test_data.R
│   └── run_tests.R
└── data/
    ├── README.txt
    ├── ESS11e04_2.sav
    └── CHES 2024 Final v2.csv
```

**Important:** the scripts do not use the exact file names. They take the `.sav` file
and the `.csv` file they find in `data/`. So keep **exactly one `.sav` file and exactly
one `.csv` file** in `data/`. Codebooks (`.html`, `.pdf`) can stay there; the scripts
ignore them. A newer ESS edition has a different file name; it will still load, but
the numbers can be a little different.

## Install

You need R (tested with R 4.6.1) and, if you like, RStudio. Install the packages once:

```r
install.packages(c("shiny", "bslib", "tidyverse", "haven", "plotly", "jsonlite"))
```

Tested with shiny 1.14.0, tidyverse 2.0.0, haven 2.5.5 and plotly 4.12.1.

## Run

1. Open `polder-compass.Rproj` in RStudio, so the working directory is the project
   folder. (Without RStudio: `setwd("path/to/polder-compass")`.) The scripts read
   from `data/` relative to this folder.
2. **`prepare_data.R`** (optional analysis step): run all lines of the script, with
   `source("prepare_data.R", echo = TRUE)` or in RStudio with *Source with Echo*
   (or select all lines and click *Run*). It prints a table with the
   number of voters and the average voter and expert positions per party, draws the
   first static compass plot, and prints the correlation between voter and expert
   positions (`r_econ`, `r_cult`) for parties with at least 25 respondents.
   Note: a plain `source("prepare_data.R")` (the *Source* button) only prints the
   table; it does not show the plot or the correlation. The script reads
   the full ESS file (691 columns), so loading takes a moment.
3. **`app.R`** (the app): click *Run App* in RStudio, or run

   ```r
   shiny::runApp()
   ```

   The app does its own data preparation when it starts (it reads only the 11 ESS
   columns it needs and computes the bootstrap intervals, a few seconds), so it does
   not need any output from `prepare_data.R`.

## Tests

```r
install.packages("testthat")   # once
```

Then run this in the terminal, in the project folder:

```
Rscript tests/run_tests.R
```

The tests check the formulas with examples where the right answer is known, the saved tables
in `results/`, every tab of the app and the two smaller analysis scripts. The real data is not
in this repository, so the tests make a small data set with random answers in a temporary folder.
GitHub runs the same tests after every push; the result is on the *Actions* page.

## How the scores are made

All scores are on a 0 to 10 scale and use only Dutch respondents (`cntry == "NL"`).
Answers coded as refusal, don't know or no answer are read as missing (`NA`).

- **Economic score** = `gincdif` ("Government should reduce differences in income
  levels", 1 = agree strongly to 5 = disagree strongly), rescaled to 0–10.
  0 = left, 10 = right.
- **Cultural score** = the mean of three items, each on 0–10, high = TAN / restrictive:
  - `freehms` ("Gays and lesbians free to live life as they wish", 1–5), rescaled to 0–10;
  - `imwbcnt` ("Immigrants make country worse or better place to live", 0–10), reversed (10 − value);
  - `imbgeco` ("Immigration bad or good for country's economy", 0–10), reversed (10 − value).
- **Weights:** party averages and spreads use the ESS post-stratification weight `pspwght`.
- **Party:** `prtvtinl` (party voted for in the last national election, Netherlands).
  ESS party codes are matched by hand to CHES `party_id` (CHES `country == 10`).
  50PLUS, Bij1 and JA21 have no CHES 2024 position, so they get no triangle.
- **Expert position:** CHES `lrecon` (economic left–right) and `galtan` (GAL–TAN), both 0–10.
- **Polarization index** = √(SD economic² + SD cultural²), where SD is the weighted
  standard deviation of the respondents' scores in the selected group.
- **Filters:** education from `eisced` (Low = ES-ISCED 1–2, Medium = 3–5, High = 6–7),
  age group from `agea` (15–29, 30–44, 45–59, 60+), gender from `gndr`.
- **Province:** `region` (NUTS 2, the 12 Dutch provinces).
- **95% confidence interval:** bootstrap. The respondents of a group are drawn again
  with replacement, the index is computed again, 1,000 times (500 times for the
  sidebar, so it stays fast). The 2.5% and 97.5% quantiles are the interval. A
  difference between two groups is called significant when the 95% interval of the
  difference does not include 0. The bootstrap does not use the ESS design variables
  (PSU, stratum), so the intervals are probably a little too narrow. The random seed
  is fixed (2026), so the numbers are the same every time.
- **Country comparison:** the same scores and weights for every country. The place of the
  Netherlands is computed again in each of the 1,000 bootstrap rounds; the middle 95% of
  these places is shown in the app. The index can go from 0 (everyone has the same
  opinion) to √50 ≈ 7.1 (half of the people at each opposite end of both axes).
- **Over time:** every ESS round is a new sample of different people, so each round is
  analysed separately with the same four questions and answer scales. The change per 10
  years is a straight line through the 11 Dutch values; its interval comes from the bootstrap.
- **Check of the economic axis:** Rounds 4 and 8 have five more economic questions
  (`dfincac`, `smdfslv`, `gvslvol`, `gvslvue`, `sbstrec`). With these six questions together the
  Netherlands moves from place 25 to 7 (of 29, Round 4) and from 21 to 8 (of 23, Round 8), so the
  high economic value of the Netherlands depends mostly on the question about income differences.
- **Dalton index** (Dalton 2008) = 10 × √( Σ sᵢ × ((pᵢ − p̄) / 5)² ), where pᵢ is the
  position of party i, sᵢ its share of the weighted voters in the selection and p̄ the
  share-weighted mean position. 0 = all parties at the same place, 10 = half of the
  parties at each end. It is computed for the parties on the compass that have a CHES
  position, once with the expert positions and once with the voter averages.

## Data sources

- European Social Survey European Research Infrastructure (ESS ERIC). (2026). ESS11 – integrated file, edition 4.2 [Data set]. Sikt – Norwegian Agency for Shared Services in Education and Research. https://doi.org/10.21338/ess11e04_2
- Province borders: Centraal Bureau voor de Statistiek (CBS) & Kadaster. *CBS Gebiedsindelingen 2023*, via PDOK, [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). Simplified version from [cartomap/nl](https://github.com/cartomap/nl); in the app Fryslân is shown as Friesland.
- Dalton, R. J. (2008). The quantity and the quality of party systems: Party system polarization, its measurement, and its consequences. *Comparative Political Studies, 41*(7), 899–920. https://doi.org/10.1177/0010414008315860
- Rovny, J., Bakker, R., Hooghe, L., Jolly, S., Marks, G., Polk, J., Steenbergen, M., & Vachudova, M. A. (2025). The 2024 Chapel Hill Expert Survey on political party positioning in Europe: Twenty-five years of party positional data. *Electoral Studies, 97*. https://doi.org/10.1016/j.electstud.2025.102981
