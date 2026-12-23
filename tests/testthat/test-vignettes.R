context("vignettes")

test_that("log_parsing vignette includes alt text for generated figures", {
  skip_if_not_installed("knitr")
  skip_if_not_installed("dplyr")
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("magrittr")

  vignette_dir <- testthat::test_path("..", "..", "vignettes")
  vignette_path <- file.path(vignette_dir, "log_parsing.Rmd")
  skip_if_not(file.exists(vignette_path), "vignettes/log_parsing.Rmd not available")

  work_dir <- withr::local_tempdir()
  expect_true(all(file.copy(
    c(vignette_path, file.path(vignette_dir, "NASA.txt")),
    work_dir
  )))

  old_knit <- knitr::opts_knit$get()
  old_chunk <- knitr::opts_chunk$get()
  before_search <- search()
  withr::defer({
    added <- setdiff(search(), before_search)
    for (pkg in added) {
      try(detach(pkg, character.only = TRUE, unload = FALSE), silent = TRUE)
    }
    knitr::opts_knit$restore(old_knit)
    knitr::opts_chunk$restore(old_chunk)
  })

  knitr::opts_knit$set(
    rmarkdown.pandoc.to = "html",
    rmarkdown.pandoc.from = "markdown"
  )
  knitr::opts_chunk$set(fig.path = paste0(work_dir, "/figure/"))

  withr::local_dir(work_dir)
  out <- knitr::knit(
    "log_parsing.Rmd",
    output = "log_parsing.md",
    quiet = TRUE,
    envir = new.env(parent = globalenv())
  )
  content <- paste(readLines(out, warn = FALSE), collapse = "\n")

  expect_false(grepl("![](", content, fixed = TRUE))

  matches <- gregexpr('<img[^>]*\\salt="([^"]*)"', content, perl = TRUE)
  tags <- regmatches(content, matches)[[1]]
  expect_length(tags, 2L)

  alts <- sub('^.*\\salt="([^"]*)".*$', "\\1", tags, perl = TRUE)
  expect_true(all(nzchar(alts)))
  expect_false(any(grepl("^plot of chunk", alts)))
})
