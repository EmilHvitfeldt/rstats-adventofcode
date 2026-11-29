# Regenerate the YYYY.qmd pages. Run from the repo root:
#   Rscript scripts/make-qmd.R
# Each page has one chunk per day, so days run (and show progress) separately.
make_qmd <- function(year, days = 1:25) {
  day_chunks <- vapply(
    days,
    function(day) {
      sprintf(
        "```{r}\n#| label: day%02d\n#| echo: false\n#| output: asis\naoc_year(%d, %d)\n```\n",
        day,
        year,
        day
      )
    },
    character(1)
  )

  lines <- c(
    "---",
    sprintf('title: "My %d Solutions"', year),
    "---",
    "",
    "```{r}",
    "#| label: setup",
    "#| include: false",
    'source("R/aoc.R")',
    "```",
    "",
    "```{r}",
    "#| label: tab-colors",
    "#| echo: false",
    "#| output: asis",
    sprintf("cat(aoc_tab_css(%d, 1:%d))", year, max(days)),
    "```",
    "",
    "::: {.panel-tabset}",
    "",
    day_chunks,
    ":::",
    ""
  )
  writeLines(lines, sprintf("%d.qmd", year))
}

for (year in 2015:2024) {
  make_qmd(year)
}
make_qmd(2025, days = 1:12)
make_qmd(2026, days = 1:12)
