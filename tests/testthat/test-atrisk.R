test_that("moment-matched generators hit mean/std", {
  for (lb in c("정규분포 (Normal)", "로그정규분포 (Lognormal)", "감마분포 (Gamma)",
               "와이블분포 (Weibull)", "균등분포 (Uniform)", "삼각분포 (Triangular)")) {
    g <- generate_distribution(lb, 10, 2, n = 20000, seed = 1)
    expect_equal(g$summary$mean, 10, tolerance = 0.03, label = lb)
    expect_equal(g$summary$std, 2, tolerance = 0.05, label = lb)
  }
})

test_that("truncation keeps values in range, extra params and discrete work", {
  g <- generate_distribution("정규분포 (Normal)", 0, 1, n = 5000, seed = 2, a = -1, b = 1)
  expect_true(all(g$data >= -1 & g$data <= 1))
  g <- generate_distribution("t분포 (Student t)", 0, 1, n = 100, seed = 1, extra = list(df = 5))
  expect_length(g$data, 100)
  g <- generate_distribution("초기하분포 (Hypergeometric)", n = 100, seed = 1, extra = list(M = 50, K = 20, N = 10))
  expect_true(all(g$data >= 0 & g$data <= 10))
  expect_error(generate_distribution("음이항분포 (Negative Binomial)", 5, 1))
  d <- .build_dist("정규분포 (Normal)", 0, 1)$dist
  x <- truncated_rvs(d, 1000, a = 0, b = 1)
  expect_true(all(x >= 0 & x <= 1))
  dg <- .build_dist("기하분포 (Geometric)", 4)$dist
  expect_true(min(truncated_rvs(dg, 1000, a = 3)) >= 3)
})

test_that("correlated generation approximates target correlation", {
  vars <- list(list(name = "A", dist = "정규분포 (Normal)", mean = 0, std = 1),
               list(name = "B", dist = "감마분포 (Gamma)", mean = 5, std = 2))
  r <- generate_correlated(vars, matrix(c(1, .7, .7, 1), 2), n = 20000, seed = 3)
  expect_equal(r$achieved[1, 2], 0.7, tolerance = 0.05)
  expect_equal(names(r$data), c("A", "B"))
})

test_that("fit picks the generating family", {
  set.seed(4)
  expect_equal(fit_distribution(rnorm(3000, 5, 2))$table$dist[1], "정규분포 (Normal)")
  f <- fit_distribution(rgeom(2000, 0.25) + 1)
  expect_equal(f$discrete[[1]]$label, "기하분포 (Geometric)")
})

test_that("nearest_psd_corr returns a valid correlation matrix", {
  M <- matrix(c(1, .9, -.9, .9, 1, .9, -.9, .9, 1), 3)
  P <- nearest_psd_corr(M)
  expect_true(all(eigen(P)$values > 0)); expect_equal(diag(P), c(1, 1, 1))
})

test_that("every distribution has a working example", {
  expect_setequal(names(DIST_EXAMPLES), names(DIST_CONFIG))
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  for (lb in names(DIST_EXAMPLES)) for (i in 1:4) expect_no_error(plot_example(lb, i))
  expect_true(all(vapply(DIST_EXAMPLES, function(e) length(e$cases) == 4, TRUE)))
  u <- "이산균등분포 (Discrete Uniform)"
  got <- vapply(DIST_EXAMPLES[[u]]$cases, function(e)
    unlist(.build_dist(u, e$mean, e$std)$params), c(low = 0, high = 0))
  expect_equal(unname(got), matrix(c(1, 7, 1, 46, 0, 37, 10, 21), 2))
})

test_that("F distribution and list order", {
  expect_equal(unname(vapply(DIST_CONFIG[1:5], `[[`, "", "r_name")), c("norm", "t", "chisq", "f", "binom"))
  g <- generate_distribution("F분포 (F)", n = 20000, seed = 1, extra = list(df1 = 5, df2 = 20))
  expect_equal(g$summary$mean, 20 / 18, tolerance = 0.03)
  expect_error(generate_distribution("F분포 (F)", n = 10), "df1")
  b <- generate_distribution("이항분포 (Binomial)", n = 20000, seed = 1, extra = list(n = 10, p = 0.3))
  expect_equal(b$summary$mean, 3, tolerance = 0.03)
  expect_error(generate_distribution("이항분포 (Binomial)", n = 10, extra = list(n = 2.5, p = 0.3)))
})

test_that("vector save/load helpers", {
  e <- new.env()
  made <- .save_object("v", c(1, 2), character(), e)
  made <- .save_object("v", c(3, 4), made, e)
  expect_equal(e$v, c(3, 4))
  e$mine <- 1
  expect_error(.save_object("mine", 2, made, e))
  expect_error(.save_object("", 2, made, e))
  e$df <- data.frame(a = 1:3, s = "x")
  expect_equal(.load_vector("df$a", e)[["df$a"]], c(1, 2, 3))
  expect_equal(.load_vector(" v ", e)$v, c(3, 4))
  for (bad in c("", "nope", "df$s", "df$zz", "v$a", "df")) expect_error(.load_vector(bad, e))
})
