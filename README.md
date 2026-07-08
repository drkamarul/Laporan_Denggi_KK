# Dashboard Denggi KK USM

A live [Shiny](https://shiny.posit.co/) dashboard for dengue case notifications,
reading directly from a **REDCap** project via its API. Built with
**tidyverse + shiny + bslib**.

## Features

- **Live REDCap connection** — pulls records and the data dictionary through the
  REDCap API; a **Muat Semula Data** button re-fetches on demand.
- **Filters** — search by patient name and filter by a date range (choose the
  report date `tarikh2` or the symptom-onset date `gejala`).
- **KPIs** — filtered case count, active date range, and the most frequent symptom.
- **Bar chart** — symptom frequency for the selected checkbox group
  (bleeding symptoms, general symptoms, or warning signs).
- **Case table** — interactive, searchable [DT](https://rstudio.github.io/DT/) table.

## Requirements

- R (>= 4.2) and the packages:

  ```r
  install.packages(c("shiny", "bslib", "tidyverse", "REDCapR",
                     "DT", "thematic", "scales"))
  ```

## Setup

Credentials are **never** stored in this repository. They live in a local,
git-ignored `.Renviron` file.

1. Copy the template:

   ```sh
   cp .Renviron.example .Renviron
   ```

2. Edit `.Renviron` and set your values:

   ```
   REDCAP_URL=https://redcapkk.usm.my/api/
   REDCAP_TOKEN=your_redcap_api_token
   ```

3. Restart R so the variables load.

> **Security:** `.Renviron` is listed in `.gitignore` and must never be
> committed. Your REDCap API token grants access to project data — treat it like
> a password and regenerate it in REDCap if it is ever exposed.

## Run

From the project folder:

```r
shiny::runApp()
```

or from a terminal:

```sh
Rscript -e "shiny::runApp(launch.browser = TRUE)"
```

## Configuration

Field mappings are set near the top of [`app.R`](app.R) and can be adjusted if
the REDCap data dictionary changes:

| Constant | Purpose | Default |
|---|---|---|
| `NAME_FIELD` | Field searched by the name filter | `name` |
| `DATE_FIELDS` | Selectable date fields | `tarikh2`, `gejala` |
| `SYMPTOM_FIELDS` | Selectable symptom checkbox groups | `pendarahan`, `gejala3`, `warning` |
| `TABLE_COLS` | Columns shown in the case table | see file |

## Deployment

The app can be deployed to [shinyapps.io](https://www.shinyapps.io/) or Posit
Connect. Set `REDCAP_URL` and `REDCAP_TOKEN` as environment variables in the
deployment environment (do **not** upload `.Renviron`).
