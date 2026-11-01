# Polder Compass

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
index for the selected group next to the value for all Dutch respondents.
When a selection has fewer than 30 respondents the app shows a warning.

Individual project, Semester 3 Data Dynamics (Data Science), NHL Stenden University of Applied Sciences, Emmen. Author: Ener Koray.

## Files

| File | What it does |
|---|---|
| `app.R` | The Shiny app. It reads the data, builds the scores at startup and draws the interactive compass (plotly). |
| `prepare_data.R` | First analysis step: party averages for all Dutch voters, a static compass plot (voter dot linked to expert triangle), and the correlation between voter positions and expert positions. |
| `explore.R` | First look at the raw data: file names, party codes, answer counts, check that CHES country code 10 is the Netherlands. (Comments are in Turkish.) |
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

### Folder layout

```
polder-compass/
├── app.R
├── prepare_data.R
├── explore.R
├── polder-compass.Rproj
├── README.md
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
install.packages(c("shiny", "tidyverse", "haven", "plotly"))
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

   The app does its own data preparation when it starts (it reads only the 10 ESS
   columns it needs), so it does not need any output from `prepare_data.R`.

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

## Data sources

- European Social Survey European Research Infrastructure (ESS ERIC). (2026). ESS11 – integrated file, edition 4.2 [Data set]. Sikt – Norwegian Agency for Shared Services in Education and Research. https://doi.org/10.21338/ess11e04_2
- Rovny, J., Bakker, R., Hooghe, L., Jolly, S., Marks, G., Polk, J., Steenbergen, M., & Vachudova, M. A. (2025). The 2024 Chapel Hill Expert Survey on political party positioning in Europe: Twenty-five years of party positional data. *Electoral Studies, 97*. https://doi.org/10.1016/j.electstud.2025.102981
