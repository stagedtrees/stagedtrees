# manually create a parentslist
pl <- list(
  "X" = list(parents = c(), values = c("a", "b")),
  "Y" = list(parents = "X", values = c("1", "2"))
)
class(pl) <- "parentslist"

test_that("as_sevt for parentslist", {
  expect_silent(sev <- as_sevt(pl))
  expect_equal(names(sev$tree), c("X", "Y"))
  expect_equal(sev$tree$X, c("a", "b"))
  expect_equal(sev$tree$Y, c("1", "2"))
  expect_equal(sev$stages$Y, c("1", "2"))
})

test_that("as_sevt for parentslist with values input", {
  expect_silent(sev <- as_sevt(pl, values = list(Y = c("ff", "gg"))))
  expect_equal(names(sev$tree), c("X", "Y"))
  expect_equal(sev$tree$X, c("a", "b"))
  expect_equal(sev$tree$Y, c("ff", "gg"))
  expect_equal(sev$stages$Y, c("1", "2"))
})

test_that("as_sevt for parentslist should throw warning if no values", {
  pl$Y$values <- NULL
  expect_warning(sev <- as_sevt(pl))
  expect_equal(names(sev$tree), c("X", "Y"))
  expect_equal(sev$tree$X, c("a", "b"))
  expect_equal(sev$tree$Y, c(0, 1))
  expect_equal(sev$stages$Y, c("1", "2"))
})


test_that("as_sevt.bn", {
  bn <- bnlearn::hc(PhDArticles)
  expect_silent(as_sevt(bn, values = lapply(PhDArticles, levels)))
})

test_that("as_sevt.bn.fit", {
  bn <- bnlearn::hc(PhDArticles)
  bn <- bnlearn::bn.fit(bn, PhDArticles)
  expect_silent(as_sevt(bn, values = lapply(PhDArticles, levels)))
})

test_that("as_sevt warning for missing values names the variable", {
  pl <- as_parentslist(full(Titanic), silent = TRUE)
  for (v in names(pl)) pl[[v]]$values <- NULL
  msgs <- character(0)
  withCallingHandlers(as_sevt(pl), warning = function(w) {
    msgs <<- c(msgs, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  msgs <- cli::ansi_strip(msgs)
  expect_length(msgs, 4)
  for (v in names(pl)) {
    expect_true(any(grepl(paste0("variable `", v, "`, binary"), msgs)))
  }
})
