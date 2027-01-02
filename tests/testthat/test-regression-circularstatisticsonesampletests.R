test_that("Rao footnotes translate as whole messages while retaining rows and alpha (PR118)", {
  original <- getFromNamespace(".circularTestsOneSampleFillTable", "jaspCircular")
  compute <- getFromNamespace(".circularTestsOneSampleComputeResultsRao", "jaspCircular")
  key <- "The Rao spacing test was run with %1$s = %2$s, so please compare the statistics to the critical value."
  scope <- new.env(parent = environment(original))
  scope$gettextf <- function(message, ...) {
    if (identical(message, key)) sprintf("TRANSLATED alpha=%2$s symbol=%1$s", ...)
    else gettextf(message, ...)
  }
  fill <- original
  environment(fill) <- scope
  dataset <- data.frame(direction = seq(0.1, 5.5, length.out = 16),
                        other = seq(0.4, 5.8, length.out = 16),
                        group = factor(rep(c("A", "B"), each = 8)))
  # This is a plain R output collector, never a native jaspResults object.
  collector <- function() {
    out <- new.env(parent = emptyenv())
    out$rows <- list()
    out$names <- character()
    out$notes <- list()
    out$addRows <- function(row, rowNames) {
      out$rows[[length(out$rows) + 1L]] <- row
      out$names <- c(out$names, rowNames)
    }
    out$addFootnote <- function(...) out$notes[[length(out$notes) + 1L]] <- list(...)
    out
  }
  for (split in c(FALSE, TRUE)) {
    for (alpha in c("0.01", "0.05", "0.1")) {
      options <- list(variables = c("direction", "other"),
                      splitVariable = if (split) "group" else "",
                      rao = TRUE, rayleigh = FALSE, modifiedRayleigh = FALSE, raoAlpha = alpha)
      results <- list()
      expectedRows <- list()
      expectedNames <- character()
      for (variable in options$variables) {
        if (split) {
          results[[variable]] <- list()
          for (level in levels(dataset$group)) {
            row <- compute(NULL, circular::circular(dataset[[variable]][dataset$group == level]), options)
            results[[variable]][[level]] <- list(rao = row)
            expectedRows[[length(expectedRows) + 1L]] <- row
            expectedNames <- c(expectedNames, paste(variable, level, "rao"))
          }
        } else {
          row <- compute(NULL, circular::circular(dataset[[variable]]), options)
          results[[variable]] <- list(rao = row)
          expectedRows[[length(expectedRows) + 1L]] <- row
          expectedNames <- c(expectedNames, paste(variable, "rao"))
        }
      }
      out <- collector()
      fill(out, results, options, dataset)
      expect_identical(out$rows, expectedRows)
      expect_identical(out$names, expectedNames)
      expect_identical(out$notes[[1]]$message, sprintf("TRANSLATED alpha=%s symbol=α", alpha))
      expect_identical(out$notes[[1]]$rowNames, expectedNames)
      expect_identical(out$notes[[1]]$colNames, "testName")
    }
  }
  options <- list(variables = "direction", splitVariable = "", rao = FALSE,
                  rayleigh = FALSE, modifiedRayleigh = FALSE)
  out <- collector()
  fill(out, list(), options, dataset)
  expect_length(out$rows, 0)
  expect_length(out$notes, 0)
})
