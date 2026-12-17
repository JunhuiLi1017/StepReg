# Test how StepReg (>= 1.6.8) handles interaction terms in the formula
# Dependencies: R >= 4.3, StepReg 1.6.8 (GitHub source)
library(StepReg)

## ---- simulated test data ----
set.seed(2026)
n  <- 100
df <- data.frame(
  x1 = round(rnorm(n), 3),                        # continuous
  x2 = round(rnorm(n), 3),                        # continuous
  x3 = round(rnorm(n), 3),                        # continuous, pure noise
  A  = factor(sample(c("a", "b"), n, TRUE))      # factor
)
# true model contains a continuous x continuous interaction
df$y <- round(1 + 0.5 * df$x1 + 0.8 * df$x2 + 1.2 * df$x1 * df$x2 + rnorm(n), 3)

## ---- helper: run stepwise and report OK / error ----
tst <- function(f, d = df) {
  r <- tryCatch({
    suppressWarnings(stepwise(f, data = d, type = "linear",
                              strategy = "forward", metric = "AIC"))
    "OK"
  }, error = function(e) paste("ERROR:", conditionMessage(e)))
  cat(sprintf("%-24s %s\n", deparse(f), substr(gsub("\n", " ", r), 1, 90)))
}

## ---- formulas a user might write ----
tst(y ~ x1 * x2)              # ERROR: two continuous variables
tst(y ~ x1 + x2 + x1:x2)      # ERROR: same as above
tst(y ~ (x1 + x2 + x3)^2)     # ERROR
tst(y ~ .^2)                  # ERROR
tst(y ~ x1 * A)               # OK: A is a factor
tst(y ~ x1 + x1:A)            # OK: continuous nested within factor
tst(y ~ x1:x2:A)              # OK: factor is the last variable
tst(y ~ x1:A:x2)              # ERROR: same term, factor in the middle
tst(y ~ x1 * x2 * A)          # ERROR: expansion contains x1:x2

## ---- workaround: product column + include ----
df$x1_x2 <- df$x1 * df$x2
fit <- stepwise(y ~ x1 + x2 + x3 + x1_x2, data = df, type = "linear",
                strategy = "forward", metric = "AIC", include = c("x1", "x2"))
print(fit)

## coefficients should match lm with a native interaction term
print(coef(lm(y ~ x1 * x2, data = df)))
