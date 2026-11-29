library(tictoc)

# Scripts that are shown but not run when rendering (too slow for now).
# Everything that took more than 10 seconds in aoc-timings.csv, plus
# 2015/19-2.R, which samples rules at random and can loop forever.
# Comments give elapsed seconds from aoc-timings.csv.
# fmt: skip
aoc_skip <- c(
  "2015/13-1.R", #   31
  "2015/13-2.R", #  272
  "2015/19-2.R", #    0 when it works, random so it can hang
  "2015/20-1.R", #   68
  "2015/20-2.R", #   73
  "2016/05-1.R", #  155
  "2016/05-2.R", #  242
  "2016/12-2.R", #   22
  "2016/14-1.R", #   22
  "2016/14-2.R", #  148
  "2016/16-2.R", #   38
  "2016/18-2.R", #   44
  "2016/21-2.R", # 1342
  "2018/01-2.R", #  109
  "2018/05-2.R"  #  126
)

# Emit one day's tab: Part 1 / Part 2 showing the source of YYYY/DD-P.R
# followed by its run time. Called from its own chunk (`output: asis`) inside
# a `::: {.panel-tabset}` div in YYYY.qmd, so each day runs as a separate chunk.
aoc_year <- function(year, day) {
  cat(aoc_day(year, day), sep = "\n")
}

aoc_script <- function(year, day, part) {
  sprintf("%s/%02d-%d.R", year, day, part)
}

# Day tabs are yellow when only one part is done and red when none are.
aoc_tab_css <- function(year, days) {
  done <- function(part) file.exists(aoc_script(year, days, part))
  status <- ifelse(
    done(1) & done(2),
    "",
    ifelse(done(1) | done(2), "#EBB626", "#D63131")
  )
  idx <- which(status != "")
  rules <- sprintf(
    ".panel-tabset > .nav-tabs .nav-item:nth-child(%d) .nav-link:not(.active) {color: %s !important;}",
    idx,
    status[idx]
  )
  paste0("<style>\n", paste(rules, collapse = "\n"), "\n</style>")
}

aoc_day <- function(year, day) {
  parts <- lapply(1:2, function(part) {
    file <- aoc_script(year, day, part)
    if (!file.exists(file)) {
      return(NULL)
    }
    source_block <- c(
      sprintf("### Part %d", part),
      "",
      "```r",
      readLines(file),
      "```",
      ""
    )
    run_chunk <- knitr::knit_child(
      text = c(
        "```{r}",
        "#| echo: false",
        sprintf("#| eval: %s", tolower(!file %in% aoc_skip)),
        sprintf(
          'tic(); tmp <- eval(parse(text = readLines("%s"))); toc(); if (inherits(tmp, "ggplot")) print(tmp)',
          file
        ),
        "```",
        ""
      ),
      quiet = TRUE
    )
    c(source_block, run_chunk, "")
  })
  c(sprintf("## Day %d", day), "", unlist(parts), "")
}
