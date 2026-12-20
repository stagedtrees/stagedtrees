## stages

test_that("stages function", {
  mod <- random_sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ))
  expect_equal(stages(mod)[["B"]], mod$stages$B)
  expect_equal(stages(mod)[["C"]], mod$stages$C)
})

test_that("stages function get all the stages", {
  mod <- random_sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ))
  expect_s3_class(stages(mod), "sevt.stgs")
  expect_identical(unclass(stages(mod))$B, mod$stages$B)
  expect_identical(unclass(stages(mod))$C, mod$stages$C)
})

test_that("stages()[vars]", {
  mod <- sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ), full = TRUE)
  expect_identical(stages(mod)[c("A", "B", "C")],
                   list(A = "NA", B = c("1", "2"),
                        C = c("1", "2", "3", "4", "5", "6")))
})

test_that("stages()[var, context]", {
  mod <- sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ), full = TRUE)
  expect_identical(stages(mod)["C", B = "bbb"], c("3", "6"))
})

test_that("stages()[var, context] fail if wrong context", {
  mod <- sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ), full = TRUE)
  expect_error(stages(mod)["A", C = "c"]) # wrong order
  expect_error(stages(mod)["C", A = "c"]) # wrong levels
  expect_error(stages(mod)["C", A = "a", K = "o"]) # wrong var
})

test_that("stages()[var, context] fail if multiple var", {
  mod <- sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ), full = TRUE)
  expect_error(stages(mod)[c("C", "B"), A = "a"]) # wrong levels
})


test_that("stages()[[path]]", {
  mod <- sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ), full = TRUE)
  expect_identical(stages(mod)[[A = "a"]], "1")
  expect_identical(stages(mod)[[A = "a"]], get_stage(mod, "a"))
  expect_identical(stages(mod)[[A = "a", B = "bbb"]], "3")
  expect_identical(stages(mod)[[A = "a", B = "bbb"]],
                   get_stage(mod, path = c("a", "bbb")))
  expect_identical(stages(mod)[["a", "bbb"]],
                   get_stage(mod, path = c("a", "bbb")))
  expect_identical(stages(mod)[[c("a", "bbb")]],
                   get_stage(mod, path = c("a", "bbb")))
  expect_identical(stages(mod)[[c(A = "a", B = "bbb")]],
                   get_stage(mod, path = c("a", "bbb")))
})


test_that("stages()[[path]] fail if wrong path", {
  mod <- sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ), full = TRUE)
  expect_error(stages(mod)[[c(L = "ll")]])
  expect_error(stages(mod)[[c(L = "ll", M = "mm")]])
})

test_that("stages()[var, context] <- value (no fit)", {
  mod <- sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ), full = TRUE)
  expect_silent(stages(mod)["B", A = "a"] <- "mystage1")
  expect_silent(stages(mod)["C", A = "a"] <- "mystage2")
  expect_silent(stages(mod)["C", A = "a", B = "bb"] <- "mystage3")
})

test_that("stages()[var, context] <- value (fitted)", {
  mod <- random_sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ))
  mod <- sevt_fit(mod, sample_from(mod, 1000), lambda = 0)
  expect_silent(stages(mod)["B", A = "a"] <- "mystage1")
  expect_silent(stages(mod)["C", A = "a"] <- "mystage2")
  expect_silent(stages(mod)["C", A = "a", B = "bb"] <- "mystage3")
})

test_that("stages()[var, context, fit = FALSE] <- value", {
  mod <- random_sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ))
  mod <- sevt_fit(mod, sample_from(mod, 1000), lambda = 0)
  expect_silent(stages(mod)["B", A = "a", fit = FALSE] <- "mystage1")
  expect_null(mod$prob)
  expect_silent(stages(mod)["C", A = "a", fit = FALSE] <- "mystage2")
  expect_silent(stages(mod)["C", A = "a", B = "bb", fit = FALSE] <- "mystage3")
})

test_that("stages()[var, context] <- value fail if wrong context", {
  mod <- sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ), full = TRUE)
  expect_error(stages(mod)["B", B = "bb"] <- "mystage1")
  expect_error(stages(mod)["C", B = "a"] <- "mystage2")
  expect_error(stages(mod)["C", A = "a", B = "bb", C = "c"] <- "mystage3")
})


test_that("stages()[[path]] <- value", {
  mod <- sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ), full = TRUE)
  expect_silent(stages(mod)[[A = "aa"]] <- "mystage1")
  expect_equal(stages(mod)[[A = "aa"]], "mystage1")
})


test_that("stages()[[path]] <- value fail if wrong path", {
  mod <- sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ), full = TRUE)
  expect_error(stages(mod)[[A = "ff"]] <- "mystage1")
  expect_error(stages(mod)[[A = "a", B = "bb", C = "cc"]] <- "mystage1")
})

test_that("stages()[[path]] <- value fail if wrong value", {
  mod <- sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ), full = TRUE)
  expect_error(stages(mod)[[A = "aa"]] <- 1)
  expect_error(stages(mod)[[A = "aa", B = "bb"]] <- 1)
  expect_error(stages(mod)[[A = "aa"]] <- list(A = "aa"))
})

test_that("print stages", {
  mod <- sevt(list(
    "A" = c("a", "aa"),
    "B" = c("b", "bb", "bbb"),
    "C" = c("c", "cc")
  ), full = TRUE)
  expect_invisible(print(stages(mod)))
  expect_output(print(stages(mod)))
})

test_that("stages()[i] selects variables by position", {
  mod <- full(Titanic, lambda = 1)
  vv <- names(mod$tree)
  expect_identical(stages(mod)[1:4], stages(mod)[vv])
  expect_identical(stages(mod)[c(4, 2)], stages(mod)[vv[c(4, 2)]])
  expect_identical(
    stages(mod)[4, Class = "1st"],
    stages(mod)["Survived", Class = "1st"]
  )
  m1 <- m2 <- mod
  stages(m1)[4, Class = "1st"] <- "C1"
  stages(m2)["Survived", Class = "1st"] <- "C1"
  expect_identical(m1, m2)
  m1 <- m2 <- mod
  stages(m1)[[3]] <- "A"
  stages(m2)[["Age"]] <- "A"
  expect_identical(m1, m2)
})

test_that("stages()[i] with a wrong index gives a clear error", {
  s <- stages(full(Titanic))
  expect_error(s[5], "between 1 and 4")
  expect_error(s[c(0, 1, 2.5)], "between 1 and 4")
  expect_error(s[c("Age", "Foo", "Bar")], "are not among them")
  expect_error(s["Foo"], "is not among them")
})

test_that("check_scope reports a numeric vector of variables", {
  expect_error(check_scope(1:3, list(A = 1, B = 2)), "are not among them")
})
