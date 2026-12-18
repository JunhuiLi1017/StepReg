## Interaction terms, model hierarchy (argument 'hierarchy') and grouped terms
## (argument 'group')

selected_terms <- function(res) {
  out <- list()
  for (st in attr(res, "nonhidden")) {
    for (m in names(res[[st]])) {
      out[[paste(st, m, sep = "/")]] <- attr(terms(formula(res[[st]][[m]])), "term.labels")
    }
  }
  out
}

## same canonical term names whatever order R gives the variables of a term
canon <- function(x) vapply(strsplit(x, ":", fixed = TRUE), function(p) paste(sort(p), collapse = ":"), character(1))

sim_data <- function(n = 200, seed = 2026) {
  set.seed(seed)
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n),
                  A = factor(sample(c("a", "b", "c"), n, TRUE)))
  d$y <- 1 + 0.5 * d$x1 + 0.8 * d$x2 + 1.2 * d$x1 * d$x2 + rnorm(n)
  d$yb <- as.integer(d$y > median(d$y))
  d
}

both_paths_terms <- function(...) {
  fast <- selected_terms(stepwise(...))
  old <- getOption("StepReg.fast")
  options(StepReg.fast = FALSE)
  on.exit(options(StepReg.fast = old))
  slow <- selected_terms(stepwise(...))
  list(fast = fast, slow = slow)
}

strategies <- c("forward", "backward", "bidirection", "subset")

test_that("interactions of two continuous variables are accepted", {
  d <- sim_data()[, c("y", "x1", "x2", "x3")]
  for (f in list(y ~ x1 * x2, y ~ x1 + x2 + x1:x2, y ~ (x1 + x2 + x3)^2, y ~ .^2)) {
    r <- both_paths_terms(formula = f, data = d, type = "linear",
                          strategy = strategies, metric = c("AIC", "SL"))
    expect_equal(r$fast, r$slow)
    ## the true model x1 + x2 + x1:x2 is always selected (AIC may add x3)
    for (tm in r$fast) expect_true(all(c("x1", "x2", "x1:x2") %in% canon(tm)))
  }
})

test_that("three-way terms do not depend on the order of their variables", {
  d <- sim_data()
  r1 <- selected_terms(stepwise(y ~ x1:x2:A, data = d, type = "linear", strategy = "forward", metric = "AIC"))
  r2 <- selected_terms(stepwise(y ~ x1:A:x2, data = d, type = "linear", strategy = "forward", metric = "AIC"))
  expect_equal(canon(r1[[1]]), canon(r2[[1]]))
})

test_that("removal of a term spanned by a higher-order term does not fail (#4)", {
  d <- sim_data()
  r <- both_paths_terms(formula = y ~ x1 * x2 * A, data = d, type = "linear",
                        strategy = c("backward", "bidirection"), metric = c("SL", "AIC"))
  expect_equal(r$fast, r$slow)
  expect_true(all(vapply(r$fast, function(tm) all(c("x1", "x2") %in% tm), logical(1))))
})

test_that("hierarchy = 'single' keeps the lower-order terms of an interaction", {
  ## y depends on the product only; the variables have non-zero means, so the
  ## interaction alone fits well and is chosen without a hierarchy
  set.seed(7)
  d <- data.frame(x1 = rnorm(200) + 2, x2 = rnorm(200) + 3, x3 = rnorm(200))
  d$y <- 0.8 * d$x1 * d$x2 + rnorm(200)
  none <- selected_terms(stepwise(y ~ x1 * x2 + x3, data = d, type = "linear",
                                  strategy = c("forward", "bidirection"), metric = "SL"))
  expect_true(all(vapply(none, function(tm) "x1:x2" %in% canon(tm) && !("x1" %in% tm), logical(1))))
  r <- both_paths_terms(formula = y ~ x1 * x2 + x3, data = d, type = "linear",
                        strategy = strategies, metric = c("SL", "AIC"), hierarchy = "single")
  expect_equal(r$fast, r$slow)
  for (tm in r$fast) {
    if ("x1:x2" %in% canon(tm)) expect_true(all(c("x1", "x2") %in% tm))
  }
})

test_that("hierarchy = 'single' for nested effects needs the factor, not the continuous margin", {
  d <- sim_data()
  ## x1:A without x1 is allowed, without A it is not
  expect_no_error(stepwise(y ~ A + x1:A, data = d, type = "linear", strategy = "forward",
                           metric = "AIC", hierarchy = "single"))
  expect_error(stepwise(y ~ x1 + x1:A, data = d, type = "linear", strategy = "forward",
                        metric = "AIC", hierarchy = "single"), "missing: A for x1:A")
  expect_error(stepwise(y ~ x1 + x1:x2, data = d, type = "linear", strategy = "forward",
                        metric = "AIC", hierarchy = "single"), "missing: x2 for x1:x2")
  expect_error(stepwise(y ~ x1 * x2, data = d, type = "linear", strategy = "forward",
                        metric = "AIC", hierarchy = "single", include = "x1:x2"),
               "must be in 'include' too")
  r <- both_paths_terms(formula = yb ~ x1 * x2 * A, data = d, type = "logit",
                        strategy = strategies, metric = c("SL", "AIC"), hierarchy = "single")
  expect_equal(r$fast, r$slow)
})

test_that("grouped terms enter together and are tested jointly", {
  d <- sim_data()
  g <- list(c("x1", "x2", "x1:x2"))
  res <- stepwise(y ~ x1 * x2 + x3, data = d, type = "linear", strategy = "forward",
                  metric = "SL", group = g)
  ov <- res$overview$forward$SL
  expect_true("x1+x2+x1:x2" %in% ov$EffectEntered)
  ## the entry test of the group is the 3-df partial F test
  p_ref <- anova(lm(y ~ 1, d), lm(y ~ x1 * x2, d))[2, "Pr(>F)"]
  p_grp <- res$detail$forward$SL
  p_grp <- p_grp$value[p_grp$variable == "x1+x2+x1:x2" & p_grp$step == 2]
  expect_equal(as.numeric(p_grp), p_ref, tolerance = 1e-10)
  expect_true("grouped terms" %in% res$argument$Parameter)
  for (tm in selected_terms(stepwise(y ~ x1 * x2 + x3, data = d, type = "linear",
                                     strategy = strategies, metric = c("SL", "AIC"), group = g))) {
    expect_true(all(c("x1", "x2", "x1:x2") %in% canon(tm)) || !any(c("x1", "x2") %in% tm))
  }
  ## removal of a group in a glm is a joint Wald test
  fit <- glm(yb ~ x3 + x1 * x2, data = d, family = binomial)
  b <- coef(fit)[c("x1", "x2", "x1:x2")]
  W <- as.numeric(crossprod(b, solve(vcov(fit)[names(b), names(b)], b)))
  st <- StepReg:::getAnovaStat("remove", intercept = "1", include = NULL, fit_full = fit,
                               type = "logit", test_method = "Rao",
                               labels = c("x3", "x1+x2+x1:x2"),
                               groups = list("x1+x2+x1:x2" = c("x1", "x2", "x1:x2")))
  expect_equal(unname(st$pic["x1+x2+x1:x2"]), pchisq(W, 3, lower.tail = FALSE), tolerance = 1e-10)
})

test_that("invalid groups are reported", {
  d <- sim_data()
  expect_error(stepwise(y ~ x1 * x2, data = d, group = list(c("x1", "x4"))), "not found: x4")
  expect_error(stepwise(y ~ x1 * x2 + x3, data = d, group = list(c("x1", "x2"), c("x2", "x3"))),
               "only one group")
  expect_error(stepwise(y ~ x1 * x2, data = d, group = list(c("x1", "x2")), include = "x1"),
               "all or none")
})

test_that("interactions work for the other model types", {
  set.seed(11)
  n <- 300
  d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n),
                  A = factor(sample(c("a", "b", "c"), n, TRUE)),
                  st = factor(sample(1:2, n, TRUE)))
  eta <- 0.3 * d$x1 + 0.4 * d$x2 + 0.5 * d$x1 * d$x2
  d$cnt <- rpois(n, exp(0.5 + 0.5 * eta))
  d$nb <- MASS::rnegbin(n, exp(0.5 + 0.5 * eta), theta = 2)
  d$gm <- rgamma(n, shape = 5, rate = 5 / exp(0.5 + 0.3 * eta))
  d$time <- rexp(n, exp(eta))
  d$status <- rbinom(n, 1, 0.8)
  cases <- list(list(cnt ~ x1 * x2 + x3 + A + x1:A, "poisson"),
                list(gm ~ x1 * x2 + x3 + A + x1:A, "gamma"),
                list(nb ~ x1 * x2 + x3 + A + x1:A, "negbin"),
                list(Surv(time, status) ~ x1 * x2 + x3 + A + x1:A, "cox"),
                list(Surv(time, status) ~ x1 * x2 + x3 + A + x1:A + strata(st), "cox"))
  for (cs in cases) {
    for (opt in list(list(), list(hierarchy = "single"), list(group = list(c("x1", "x2", "x1:x2"))))) {
      res <- do.call(stepwise, c(list(formula = cs[[1]], data = d, type = cs[[2]],
                                      strategy = strategies, metric = c("SL", "AIC")), opt))
      expect_s3_class(res, "StepReg")
    }
  }
})

test_that("performance() without a test set returns NULL with a message", {
  res <- stepwise(mpg ~ wt * hp, data = mtcars, type = "linear", strategy = "forward", metric = "AIC")
  expect_message(p <- performance(res), "test_ratio")
  expect_null(p)
  res <- stepwise(mpg ~ wt * hp, data = mtcars, type = "linear", strategy = "forward", metric = "AIC", test_ratio = 0.25)
  expect_s3_class(performance(res), "data.frame")
})
