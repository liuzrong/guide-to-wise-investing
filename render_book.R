#!/usr/bin/Rscript

library(bookdown)
library(tidyverse)

# Print warnings as they occur so that a failing build can be traced back to the
# chunk that caused it instead of only reporting warnings after the run.
options(warn = 1)

getCurrentFileLocation = function() {
  this_file = commandArgs() %>% 
    tibble::enframe(name = NULL) %>%
    tidyr::separate(col = value, into = c("key", "value"), sep = "=", fill = "right") %>%
    dplyr::filter(key == "--file") %>%
    dplyr::pull(value)
  if (length(this_file) == 0)
  {
    if (!requireNamespace("rstudioapi", quietly = TRUE) || !rstudioapi::isAvailable()) {
      stop("Cannot determine the location of render_book.R: the script was not started with Rscript ",
           "and RStudio is not available. Run it as 'Rscript render_book.R' or source it from RStudio.",
           call. = FALSE)
    }
    this_file = rstudioapi::getSourceEditorContext()$path
    if (is.null(this_file) || !nzchar(this_file)) {
      stop("Cannot determine the location of render_book.R: RStudio reported no path for the active source editor.",
           call. = FALSE)
    }
  }
  return(dirname(this_file))
}

setwd(getCurrentFileLocation())

if (!file.exists("index.Rmd")) {
  stop("index.Rmd was not found in ", getwd(), ", so the book cannot be rendered.", call. = FALSE)
}

clean_book(T)

render_book("index.Rmd")
