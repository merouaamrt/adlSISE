test_that("Forward gere les variables redondantes", {

  # Donnees iris
  X <- iris[, 1:4]
  y <- iris$Species

  # Ajout d'une colonne identique a une autre
  X$Sepal.Length.copy <- X$Sepal.Length

  # Modele avec selection forward
  modele <- ADL$new(selection = "forward")

  # Le modele doit selectionner des variables sans planter,
  # en signalant la colonne redondante retiree
  expect_message(modele$fit(X, y), "colineaire")

  # Verification des variables retenues
  expect_gt(length(modele$selected_variables), 0)

})


test_that("Backward gere les variables redondantes", {

  X <- iris[, 1:4]
  y <- iris$Species

  # Ajout d'une variable identique
  X$Sepal.Length.copy <- X$Sepal.Length

  # Modele avec variable redondante
  modele <- ADL$new(selection = "backward")
  expect_message(modele$fit(X, y), "colineaire")

  # Modele de reference sans doublon
  reference <- ADL$new(selection = "backward")
  reference$fit(iris[, 1:4], y)

  # Comparaison des predictions
  expect_identical(
    modele$predict(X),
    reference$predict(iris[, 1:4])
  )

  # Verification des variables retenues
  expect_gt(length(modele$selected_variables), 0)

})



test_that("La selection est stable si on change l'ordre des colonnes", {

  X <- iris[, 1:4]
  X$Sepal.Length.copy <- X$Sepal.Length
  y <- iris$Species

  # Memes donnees, ordre des colonnes different
  X2 <- X[, rev(names(X))]

  for (methode in c("forward", "backward")) {

    modele1 <- ADL$new(selection = methode)
    modele2 <- ADL$new(selection = methode)

    modele1$fit(X, y)
    modele2$fit(X2, y)

    # Les predictions doivent rester identiques
    expect_identical(
      modele1$predict(X),
      modele2$predict(X2)
    )

    # Les probabilites doivent rester equivalentes
    expect_equal(
      unname(modele1$predict_proba(X)),
      unname(modele2$predict_proba(X2)),
      tolerance = 1e-6
    )
  }
})

test_that("fast backward selection matches the determinant-based computation", {
  # reference : lambda de chaque sous-modele recalcule par determinants
  backward_ref <- function(W, V, n, K, alpha) {
    Wb <- (n - K) / n * W; Vb <- (n - 1) / n * V
    gardees <- seq_len(ncol(W)); lambda <- lambda_subset(Wb, Vb, gardees); F_hist <- NULL
    while (length(gardees) > 0) {
      q <- length(gardees)
      l_sans <- vapply(gardees, function(j) lambda_subset(Wb, Vb, setdiff(gardees, j)), numeric(1))
      F_val <- (n - K - q + 1) / (K - 1) * (l_sans / lambda - 1)
      pire <- which.min(F_val)
      if (stats::pf(F_val[pire], K - 1, n - K - q + 1, lower.tail = FALSE) <= alpha) break
      F_hist <- c(F_hist, F_val[pire]); lambda <- l_sans[pire]; gardees <- gardees[-pire]
    }
    list(selected = colnames(W)[gardees], F = F_hist)
  }
  M <- Encodeur$new()$fit_transform(wine[names(wine) != "class"])
  g <- as.integer(wine$class); n <- nrow(M); K <- 3
  mu <- rowsum(M, g) / tabulate(g)
  W <- crossprod(M - mu[g, ]) / (n - K); V <- stats::cov(M)
  for (alpha in c(0.05, 0.001)) {
    rapide <- backward_selection(W, V, n, K, alpha)
    ref <- backward_ref(W, V, n, K, alpha)
    expect_identical(rapide$selected, ref$selected)
    expect_equal(rapide$history$F, ref$F, tolerance = 1e-8)
  }
})

test_that("collinear columns removed before selection are reported by name", {
  Xc <- cbind(iris[, 1:4], double = 2 * iris$Sepal.Length, k = 1)
  expect_message(m <- ADL$new(selection = "backward")$fit(Xc, iris$Species),
                 "colineaire.*double, k")
  expect_false(any(c("double", "k") %in% m$selected_variables))
  # pas de message quand aucune colonne n'est retiree
  expect_no_message(ADL$new(selection = "forward")$fit(iris[, 1:4], iris$Species))
})
