test_that("plants of a plot are averaged, not counted as replications", {
  set.seed(1)
  d <- expand.grid(planta = 1:5, t = c("a", "b", "c"), b = 1:4)
  d$pa <- as.integer(interaction(d$t, d$b))
  d$y <- rnorm(12)[d$pa] + rnorm(60)
  x <- saywa_anova(d, "y", "t", bloque = "b", parcela = "pa")
  m <- aggregate(y ~ t + b, d, mean)
  s <- summary(aov(y ~ factor(b) + t, m))[[1]]
  expect_equal(x$n, 12)
  expect_equal(x$tabla$F[2], s[2, 4])
  expect_equal(x$tabla$GL[3], 6L)
})

test_that("split plot uses its two errors", {
  set.seed(2)
  d <- expand.grid(B = c("x", "y", "z"), A = c("1", "2"), b = 1:4)
  d$y <- 10 + rnorm(24) + rnorm(8)[as.integer(interaction(d$A, d$b))]
  s <- summary(aov(y ~ factor(b) + A * B + Error(factor(b) / A), d))
  x <- saywa_anova(d, "y", "A", "B", bloque = "b", diseno = "divididas")
  expect_equal(x$tabla$F[2], s[["Error: factor(b):A"]][[1]][1, 4])
  expect_equal(x$tabla$F[4:5], s[["Error: Within"]][[1]][1:2, 4])
  expect_error(saywa_anova(d[-1, ], "y", "A", "B", bloque = "b", diseno = "divididas"), "todas las parcelas")
})

test_that("letters say the same as the pairs", {
  set.seed(3)
  comparte <- function(a, b) any(strsplit(a, "")[[1]] %in% strsplit(b, "")[[1]])
  for(pr in c("tukey", "lsd", "noparam")) for(i in 1:10) {
    d <- expand.grid(t = letters[1:5], b = 1:4)
    d$y <- rnorm(20) + as.integer(d$t) * 0.7
    x <- saywa_anova(d, "y", "t", bloque = if(i %% 2) "b", prueba = pr)
    g <- setNames(x$medias$A$grupo, x$medias$A$tratamiento); p <- x$pares$A
    expect_equal(!mapply(comparte, g[p$grupo1], g[p$grupo2], USE.NAMES = FALSE), p$p < 0.05)
  }
})

test_that("designs are valid and repeatable", {
  l <- saywa_diseno(list(t = LETTERS[1:5]), "latino", semilla = 7)
  expect_true(all(table(l$rows, l$t) == 1) && all(table(l$cols, l$t) == 1))
  p <- saywa_diseno(list(a = c("x", "y"), b = c("1", "2", "3")), "divididas", rep = 3, semilla = 7)
  expect_true(all(table(p$block, p$a, p$b) == 1))
  expect_true(all(tapply(p$a, list(p$block, ceiling(p$cols / 3)), function(v) length(unique(v))) == 1))
  expect_equal(p, saywa_diseno(list(a = c("x", "y"), b = c("1", "2", "3")), "divididas", rep = 3, semilla = 7))
})

test_that("csv of Excel in Spanish is read", {
  f <- tempfile(fileext = ".csv"); on.exit(unlink(f))
  writeLines(c("plots;trat;rend", "101;T1;7,5", "102;T2;1.008,1", "103;T3;-"), f)
  d <- saywa_leer_csv(f)
  expect_equal(names(d), c("plots", "trat", "rend"))
  expect_equal(d$rend, c(7.5, 1008.1, NA))
})
