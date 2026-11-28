# Comparaison avec MASS::lda sur iris
X <- iris[, 1:4]
y <- iris$Species

test_that("ADL gives the same results as MASS::lda", {
  skip_if_not_installed("MASS")
  ref <- MASS::lda(X, y)
  ref_pred <- predict(ref, X)
  m <- ADL$new()$fit(X, y)

  expect_equal(unname(m$priors), unname(ref$prior))
  expect_equal(unname(m$means), unname(ref$means))
  expect_identical(m$predict(X), ref_pred$class)
  expect_equal(unname(m$predict_proba(X)), unname(ref_pred$posterior), tolerance = 1e-6)
})

test_that("uniform priors match MASS::lda with equal priors", {
  skip_if_not_installed("MASS")
  # sous-echantillon a effectifs inegaux, pour que "uniform" differe de "proportional"
  sub <- c(1:50, 51:80, 101:150)
  ref <- MASS::lda(X[sub, ], y[sub], prior = rep(1 / 3, 3))
  m <- ADL$new(priors = "uniform")$fit(X[sub, ], y[sub])
  expect_equal(unname(m$predict_proba(X)), unname(predict(ref, X)$posterior),
               tolerance = 1e-6)
})

test_that("confusion is the read-only training confusion matrix", {
  skip_if_not_installed("MASS")
  m <- ADL$new()$fit(X, y)
  ref_class <- predict(MASS::lda(X, y), X)$class
  expect_equal(as.vector(m$confusion), as.vector(table(y, ref_class)))
  expect_equal(sum(diag(m$confusion)) / nrow(X), m$score(X, y))
  expect_error(m$confusion <- NULL, "lecture seule")
})

test_that("rows of predict_proba sum to 1", {
  m <- ADL$new()$fit(X, y)
  expect_equal(rowSums(m$predict_proba(X)), rep(1, nrow(X)), ignore_attr = TRUE)
})

test_that("invalid arguments are rejected", {
  expect_error(ADL$new(priors = c(0.5, 0.6)))
  expect_error(ADL$new(alpha = 2))
  expect_error(ADL$new()$fit(X, y[1:10]))
  expect_error(ADL$new()$predict(X))
})

test_that("predict on zero rows gives a clear error and no warning", {
  m <- ADL$new()$fit(X, y)
  expect_no_warning(expect_error(m$predict(X[0, ]), "aucune observation"))
  expect_error(m$predict_proba(X[0, ]), "aucune observation")
})

test_that("the 'try backward' advice is only given for forward selection", {
  set.seed(2)
  bruit <- data.frame(a = rnorm(60), b = rnorm(60)); cl <- rep(c("u", "v"), 30)
  expect_error(ADL$new(selection = "forward")$fit(bruit, cl), "essayez selection = \"backward\"")
  err <- tryCatch(ADL$new(selection = "backward")$fit(bruit, cl), error = conditionMessage)
  expect_match(err, "Aucune variable n'est significative")
  expect_false(grepl("backward", err))
})

test_that("assigning a read-only property gives a clear message", {
  m <- ADL$new()$fit(X, y)
  proprietes <- c("classes", "priors", "means", "coefficients", "wilks", "variable_tests",
                  "selected_variables", "selection_history", "confusion")
  for (p in proprietes) {
    expect_error(m[[p]] <- 1, paste0("La propriete '", p, "' est en lecture seule"))
  }
  expect_equal(m$classes, levels(y))
})

test_that("discriminant axes match MASS::lda (3 classes and 2 classes)", {
  skip_if_not_installed("MASS")
  m <- ADL$new()$fit(X, y)
  ref <- MASS::lda(X, y)
  expect_equal(unname(m$eigenvalues), ref$svd^2, tolerance = 1e-8)
  expect_equal(dim(m$coordinates), c(150, 2))
  # memes axes au signe pres, memes coordonnees centrees
  ref_coord <- predict(ref, X)$x
  for (j in 1:2) {
    expect_equal(abs(cor(m$coordinates[, j], ref_coord[, j])), 1, tolerance = 1e-10)
    expect_equal(abs(unname(m$coordinates[, j])), abs(unname(ref_coord[, j])), tolerance = 1e-8)
  }
  # variance intra-classe 1 sur chaque axe
  intra <- sum(tapply(m$coordinates[, 1], y, function(z) sum((z - mean(z))^2))) / (150 - 3)
  expect_equal(intra, 1, tolerance = 1e-10)

  deux <- droplevels(iris[iris$Species != "setosa", ])
  m2 <- ADL$new()$fit(deux[, 1:4], deux$Species)
  expect_length(m2$eigenvalues, 1)
  expect_equal(ncol(m2$coordinates), 1)
  expect_lt(mean(m2$coordinates[deux$Species == "versicolor", 1]), 0)
})

test_that("plot draws without error for 2 and 3 classes", {
  f <- tempfile(fileext = ".png")
  grDevices::png(f)
  on.exit({ grDevices::dev.off(); unlink(f) })
  m <- ADL$new()$fit(X, y)
  expect_identical(m$plot(main = "titre"), m)
  deux <- droplevels(iris[iris$Species != "setosa", ])
  expect_silent(ADL$new()$fit(deux[, 1:4], deux$Species)$plot())
  # une classe d'un seul individu : pas de densite mais pas d'erreur
  y1 <- factor(c("solo", rep("a", 20)))
  expect_silent(ADL$new()$fit(iris[1:21, 1:2], y1)$plot())
  expect_error(ADL$new()$plot(), "pas entraine")
  expect_error(m$eigenvalues <- 1, "lecture seule")
})
