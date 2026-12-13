test_that("`seed` is the last argument (before `...`) of every function", {
  for (f in getNamespaceExports("truffle")) {
    fn <- get(f, envir = asNamespace("truffle"))
    if (!is.function(fn)) next
    a <- setdiff(names(formals(fn)), "...")
    if ("seed" %in% a) expect_identical(utils::tail(a, 1), "seed", label = f)
  }
})

test_that("item columns are given with `cols` before `col_pattern`", {
  for (f in getNamespaceExports("truffle")) {
    fn <- get(f, envir = asNamespace("truffle"))
    if (!is.function(fn)) next
    a <- names(formals(fn))
    if (all(c("cols", "col_pattern") %in% a)) {
      expect_lt(match("cols", a), match("col_pattern", a), label = f)
    }
  }
})

test_that("truffle_demographics is reproducible with a seed", {
  df <- data.frame(id = 1:20)
  expect_identical(truffle_demographics(df, seed = 3),
                   truffle_demographics(df, seed = 3))
})
