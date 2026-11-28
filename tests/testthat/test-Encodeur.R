test_that("Encodeur builds dummy variables with the first level as reference", {
  enc <- Encodeur$new()
  M <- enc$fit_transform(iris)
  expect_equal(colnames(M), c(names(iris)[1:4], "Species_versicolor", "Species_virginica"))
  expect_equal(unname(M[, "Species_versicolor"]), as.numeric(iris$Species == "versicolor"))
  expect_equal(unname(M[, 1:4]), unname(as.matrix(iris[, 1:4])))
})

test_that("Encodeur reuses the learned levels on new data", {
  enc <- Encodeur$new()$fit(iris)
  M <- enc$transform(iris[101, ])
  expect_equal(unname(M[1, c("Species_versicolor", "Species_virginica")]), c(0, 1))
  expect_warning(enc$transform(data.frame(iris[1, 1:4], Species = "inconnue")))
})

test_that("Encodeur ignores empty factor levels", {
  d <- data.frame(x = 1:6, f = factor(c("a", "b", "a", "b", "a", "b"), levels = c("a", "vide", "b")))
  M <- Encodeur$new()$fit_transform(d)
  expect_equal(colnames(M), c("x", "f_b"))
  expect_error(Encodeur$new()$fit(data.frame(f = factor("a", levels = c("a", "b")))),
               "une seule modalite")
})

test_that("cross-validation works when a rare level is missing from a fold", {
  # la modalite "rare" n'a qu'un individu : le pli qui le contient apprend sans elle
  X <- data.frame(iris[, 1:4], f = factor(c("rare", rep(c("u", "v"), length.out = 149))))
  expect_warning(cv <- ADL$new()$cross_validate(X, iris$Species, folds = 5, seed = 1),
                 "Modalite inconnue")
  expect_length(cv$scores, 5)
  expect_true(cv$accuracy > 0.9)
})
