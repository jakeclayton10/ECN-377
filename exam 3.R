# =====================================================================
#  ECN 377  EXAM III CALCULATOR  (simple version)
#
#  HOW TO USE
#   1. Run the two "library" lines once at the start.
#   2. Find the block that matches your question (list below).
#      Cmd+F the code, e.g.  #T1
#   3. Change ONLY the lines marked  # <- CHANGE
#   4. Highlight the block, Cmd+Enter. Read the ANSWER line.
#
#  BLOCKS
#   #P1  Var(aX + b)                     #T1  t-statistic (typed numbers)
#   #P2  E / Var from a probability table #T2  critical value c
#   #P3  R^2 from SSE and SSR             #T3  p-value from a t-stat
#   #D1  mean / sd of a variable          #T4  confidence interval (typed)
#   #D2  run a regression (R^2, table)    #T5  DATASET TEST: t, p, c, CI
#   #C1  change in y-hat (typed coefs)    #O1  formula 3.23 (typed)
#   #C2  dataset: predicted y / % change  #O2  dataset: b2 * d1
#   #C3  log-log % change (dataset)       #S1  se(b_j) typed / #S2 R_j^2 dataset
#   #C4  mean of y (point of means)       #T0  degrees of freedom (typed)
#   #U1  rescaling x or y (new slope)
#   CONCEPTS at the very bottom (multiple choice answers)
# =====================================================================

if (!require(wooldridge)) install.packages("wooldridge")
library(wooldridge)


# ---------------------------------------------------------------------
# #P1  Var(aX + b) = a^2 * Var(X)      (the + b never matters)
#      GIVEN: Var(X) and an expression like 3X + 5.
#      HOW:   square the number in front of X, multiply by Var(X). Ignore the + 5.
# ---------------------------------------------------------------------
VarX <- 4      # <- CHANGE  Var(X)
a    <- 3      # <- CHANGE  the number in front of X
a^2 * VarX     # ANSWER


# ---------------------------------------------------------------------
# #P2  E[X] and Var(X) from a probability table
#      GIVEN: a table of x values and their probabilities.
#      HOW:   E[X] = sum of x*p. Var(X) = sum of (x - E[X])^2 * p.
# ---------------------------------------------------------------------
x <- c(4, 8, 13)         # <- CHANGE  the x values
p <- c(0.2, 0.2, 0.6)    # <- CHANGE  the probabilities
EX <- sum(x * p)
EX                       # ANSWER: E[X]
sum((x - EX)^2 * p)      # ANSWER: Var(X)


# ---------------------------------------------------------------------
# #P3  R^2 = SSE / (SSE + SSR)     (always between 0 and 1)
#      GIVEN: SSE (explained) and SSR (residual).
#      HOW:   SST = SSE + SSR, then R^2 = SSE / SST.
# ---------------------------------------------------------------------
SSE <- 67      # <- CHANGE  explained sum of squares
SSR <- 122     # <- CHANGE  residual sum of squares
SSE / (SSE + SSR)   # ANSWER


# ---------------------------------------------------------------------
# #D1  Mean / sd of a variable, and mean within a group
#      GIVEN: a dataset and "what is the mean / sample sd of ___".
#      HOW:   mean() or sd() on dataset$variable. For a group, put the
#             condition in [ ] (e.g. married == 1).
# ---------------------------------------------------------------------
mean(wage1$wage)                       # <- CHANGE dataset$variable  (mean)
sd(wage1$educ)                         # <- CHANGE dataset$variable  (sd)
mean(wage1$wage[wage1$married == 1])   # <- CHANGE  mean among married = 1


# ---------------------------------------------------------------------
# #D2  Run a regression: coefficients, std errors, t, p, R^2
#      GIVEN: a dataset and a model like y = b0 + b1 x + u.
#      HOW:   lm(y ~ x, data = ...), then read R^2 or the table from summary().
# ---------------------------------------------------------------------
reg <- lm(math10 ~ lnchprg, data = meap93)   # <- CHANGE formula and data
summary(reg)                 # full table (Estimate, Std. Error, t value, Pr(>|t|))
summary(reg)$r.squared       # ANSWER: R^2
df.residual(reg)             # degrees of freedom (n - K - 1)


# ---------------------------------------------------------------------
# #C1  Change in y-hat from typed coefficients
#      GIVEN: an equation like y-hat = 9 + 2x1 - 0.5x2 and how much each x changes.
#      HOW:   multiply each slope by its change and add (intercept drops out).
#             If the left side is log(y), multiply by 100 for a percent.
#      Level y:  change = b1*dx1 + b2*dx2
#      log(y):   % change = 100 * (b1*dx1 + b2*dx2)
#      A FALL is a negative number. Keep minus signs on coefficients.
# ---------------------------------------------------------------------
b1 <- 2;    dx1 <- 6     # <- CHANGE
b2 <- -0.5; dx2 <- -6    # <- CHANGE
b1*dx1 + b2*dx2          # ANSWER if y is in levels
100 * (b1*dx1 + b2*dx2)  # ANSWER if the model is log(y)


# ---------------------------------------------------------------------
# #C2  Dataset: predicted value, and % change when x's change
#      GIVEN: a dataset, a log(wage) model, and either values for each x
#             (prediction) or how much some x's change (% change).
#      HOW:   prediction = exp(predicted log y). % change = 100 * sum(slope * change).
# ---------------------------------------------------------------------
reg <- lm(log(wage) ~ educ + exper + tenure, data = wage1)   # <- CHANGE
b <- coef(reg); b

# Predicted y. log(y) model -> wrap in exp() to get dollars.
exp(predict(reg, data.frame(educ = 9, exper = 39, tenure = 1)))   # <- CHANGE values. ANSWER ($)

# % change when several x's change (log(y) model): 100 * sum(b * change)
100 * (b["educ"]*3 + b["tenure"]*2)    # <- CHANGE names and changes. ANSWER (%)
# (Level y model: drop the 100 *)


# ---------------------------------------------------------------------
# #C3  Log-log model: % change in y = slope * % change in x
#      GIVEN: a log(y) ~ log(x) model and "x rises by 24%".
#      HOW:   run it, multiply the slope (an elasticity) by the % change.
# ---------------------------------------------------------------------
reg <- lm(log(price) ~ log(nox), data = hprice2)   # <- CHANGE
coef(reg)[2] * 24                                  # <- CHANGE 24 = % change in x. ANSWER (%)


# ---------------------------------------------------------------------
# #C4  Mean of y from the point of means
#      GIVEN: an equation y-hat = b0 + b1 x1 + b2 x2 and the means of x1, x2.
#      HOW:   plug the means into the equation (the OLS line passes through them).
# ---------------------------------------------------------------------
b0 <- 1.8;  b1 <- -0.6;  b2 <- 1.7     # <- CHANGE coefficients
x1bar <- 3.9;  x2bar <- 12.8           # <- CHANGE means
b0 + b1*x1bar + b2*x2bar               # ANSWER: ybar


# ---------------------------------------------------------------------
# #U1  Rescaling: new slope when x or y changes units
#      GIVEN: a slope and "x (or y) measured in ___ instead".
#      HOW:   x multiplied by c -> slope / c.   y multiplied by c -> slope * c.
#             decimal -> percent multiplies x by 100; percent -> decimal divides by 100.
# ---------------------------------------------------------------------
slope <- 67     # <- CHANGE
slope / 100     # ANSWER if x goes decimal -> percent (x times 100)
slope * 100     # ANSWER if x goes percent -> decimal (x divided by 100)
# y in thousands -> dollars (y times 1000): slope * 1000
# t-stats, p-values and R^2 do not change.


# ---------------------------------------------------------------------
# #T0  Degrees of freedom = n - K - 1
#      GIVEN: n (observations) and K (independent variables, not the intercept).
#      HOW:   subtract K and then 1 from n.
# ---------------------------------------------------------------------
n <- 26    # <- CHANGE
K <- 4     # <- CHANGE
n - K - 1  # ANSWER


# ---------------------------------------------------------------------
# #T1  t-statistic = (estimate - null) / se
#      GIVEN: an estimate, its se, and H0: beta = some number.
#      HOW:   subtract the H0 number from the estimate, divide by se.
# ---------------------------------------------------------------------
est  <- 1.36   # <- CHANGE estimate
se   <- 0.27   # <- CHANGE standard error
null <- 2      # <- CHANGE the number in H0 (usually 0)
(est - null) / se    # ANSWER


# ---------------------------------------------------------------------
# #T2  Critical value c
#      GIVEN: df, the level (5%, 1%), and the direction of H1.
#      HOW:   one-sided uses qt(1 - alpha); two-sided uses qt(1 - alpha/2).
#             If H1 is "< 0", c is negative.
#      Pick the line that matches H1. "<" alternative = NEGATIVE c.
# ---------------------------------------------------------------------
df    <- 47      # <- CHANGE df
alpha <- 0.05    # <- CHANGE level (0.05, 0.01, ...)
qt(1 - alpha, df)       # ANSWER if H1: beta > 0
-qt(1 - alpha, df)      # ANSWER if H1: beta < 0
qt(1 - alpha/2, df)     # ANSWER if H1: beta != 0  (two-sided)


# ---------------------------------------------------------------------
# #T3  p-value from a t-statistic
#      GIVEN: a t-stat, df, and the direction of H1.
#      HOW:   two-sided = 2 x the tail beyond |t|. One-sided = one tail.
#      Reject H0 if p < alpha.
# ---------------------------------------------------------------------
t  <- -2.21     # <- CHANGE t-stat
df <- 1530      # <- CHANGE df
2 * (1 - pt(abs(t), df))   # ANSWER if two-sided (!=)
1 - pt(t, df)              # ANSWER if H1: beta > 0
pt(t, df)                  # ANSWER if H1: beta < 0


# ---------------------------------------------------------------------
# #T4  Confidence interval from typed numbers:  est +/- c * se
#      GIVEN: estimate, se, df, and a confidence level (95% or 99%).
#      HOW:   c = qt(1 - (1 - level)/2, df), then estimate minus/plus c * se.
# ---------------------------------------------------------------------
est   <- 0.30    # <- CHANGE
se    <- 0.09    # <- CHANGE
df    <- 100     # <- CHANGE
level <- 0.95    # <- CHANGE (0.95 or 0.99)
c <- qt(1 - (1 - level)/2, df)
est - c * se     # ANSWER: lower bound
est + c * se     # ANSWER: upper bound
# A null value OUTSIDE the interval is rejected; INSIDE is not.


# ---------------------------------------------------------------------
# #T5  DATASET TEST (k401k-style questions): run once, read what you need
#      GIVEN: a dataset, a model, a variable, and H0: beta = some number.
#      HOW:   run the regression, t = (estimate - H0 number)/se, then p-value,
#             critical value, and CI all come from the same estimate, se and df.
# ---------------------------------------------------------------------
reg  <- lm(prate ~ mrate + age + totemp, data = k401k)   # <- CHANGE
v    <- "mrate"      # <- CHANGE variable being tested
null <- 6.6          # <- CHANGE number in H0 (usually 0)

summary(reg)$coefficients               # whole table
est <- coef(reg)[v]
se  <- summary(reg)$coefficients[v, 2]
df  <- df.residual(reg)
t   <- (est - null) / se
t                                       # ANSWER: t-statistic
2 * (1 - pt(abs(t), df))                # ANSWER: p-value, two-sided
1 - pt(t, df)                           # p-value if H1: beta > null
pt(t, df)                               # p-value if H1: beta < null
qt(1 - 0.01, df)                        # critical value: one-sided 1%  (<- change 0.01)
qt(1 - 0.05/2, df)                      # critical value: two-sided 5% (<- change 0.05)
confint(reg, v, level = 0.95)           # ANSWER: 95% CI (lower, upper)
confint(reg, v, level = 0.99)           # ANSWER: 99% CI
# Reject if p < alpha.  "Enter 1 if reject, 0 if not."
# Null inside the CI -> fail to reject at that level; outside -> reject.


# ---------------------------------------------------------------------
# #O1  Formula (3.23):  simple = multiple + b2 * d1
#      GIVEN: the multiple-regression slopes b1, b2 and d1 (slope of X2 on X1).
#      HOW:   simple slope = b1 + b2 * d1. (Given the simple slope, subtract instead.)
# ---------------------------------------------------------------------
b1_multiple <- -1.52   # <- CHANGE
b2          <- -0.57   # <- CHANGE
d1          <- 0.56    # <- CHANGE
b1_multiple + b2 * d1  # ANSWER: simple slope b1-tilde
# Given the SIMPLE slope instead, the multiple slope = simple - b2 * d1
# Bias = b2 * d1


# ---------------------------------------------------------------------
# #O2  Dataset: b2_hat * d1_tilde
#      GIVEN: a dataset, Y, the included X1 and the omitted X2.
#      HOW:   run Y ~ X1 + X2 (take X2's coef = b2), run X2 ~ X1 (take the
#             slope = d1), multiply them.
#      b2 = X2's coef in the multiple regression
#      d1 = slope from regressing X2 on X1
# ---------------------------------------------------------------------
multi <- lm(voteA ~ log(expendA) + prtystrA, data = vote1)   # <- CHANGE Y ~ X1 + X2
delta <- lm(prtystrA ~ log(expendA), data = vote1)           # <- CHANGE X2 ~ X1
coef(multi)[3] * coef(delta)[2]                              # ANSWER


# ---------------------------------------------------------------------
# #S1  se(b_j) = sigma-hat / sqrt( SST_j * (1 - R_j^2) )
#      GIVEN: sigma-hat, SST_j and R_j^2.
#      HOW:   multiply SST_j by (1 - R_j^2), square root it, divide sigma-hat by that.
# ---------------------------------------------------------------------
sigma <- 36.2   # <- CHANGE sigma-hat
SSTj  <- 612    # <- CHANGE SST_j
Rj2   <- 0.19   # <- CHANGE R_j^2
sigma / sqrt(SSTj * (1 - Rj2))   # ANSWER


# ---------------------------------------------------------------------
# #S2  Dataset R_j^2: regress X_j on the OTHER x's, take R^2
#      GIVEN: a dataset, the full model, and which X_j.
#      HOW:   regress X_j on all the OTHER x's in the model (not y), take R^2.
#      Model log(wage) ~ educ + exper + tenure, X_j = educ:
# ---------------------------------------------------------------------
summary(lm(educ ~ exper + tenure, data = wage1))$r.squared   # <- CHANGE. ANSWER


# =====================================================================
# CONCEPTS (multiple choice)
# =====================================================================
# WHY t, NOT NORMAL: se uses sigma-hat (an estimate that varies sample
#   to sample) instead of the true sigma.
# alpha = 0.05 MEANS: if H0 is true, 5% chance the test rejects it.
# p-VALUE: reject if p < alpha.  p = 0.04 -> reject at 5%, not at 1%.
#   "Significant at 5% but not 1%" = p between 0.01 and 0.05.
# p AND CI: p = 0.02 -> 0 is NOT in the 95% CI but IS in the 99% CI.
#   99% CI is wider. Inside 99% -> fail to reject at 1%.
#   Outside 95% -> reject at 5%.
# CHOOSING H1: "does X raise y" -> beta > 0. "do SMALLER classes raise
#   scores" -> beta < 0. "any effect" -> beta != 0.
# Var(b_j) SMALLER: smaller sigma^2, X_j less related to other x's
#   (R_j^2 near 0), more variation in X_j. NOT the size of beta_j.
# MLR3 VIOLATED: one x is an exact combo of others
#   (age = educ + exper + 6). High-but-not-perfect correlation is fine.
# OVB: ability raises wage (+) and goes with more education (+) -> UPWARD.
#   Sign of bias = sign(b2) x sign(correlation of X1 and X2).
# LOG TABLE: level-level dy = b*dx | level-log dy = (b/100)*%dx
#            log-level %dy = 100*b*dx | log-log %dy = b*%dx


# =====================================================================
# THINGS TO KNOW FOR THE EXAM  (read-only notes, nothing to run)
# =====================================================================
#
# --- ANSWER FORMAT ----------------------------------------------------
# * Keep coefficients UNROUNDED in R; round only the final answer (2 decimals).
# * "Give a percent" -> type 12.34, not 0.1234.
# * Answers can be negative. A FALL in x is a negative change.
# * Sanity checks: R^2 is 0 to 1. Variance and se are positive. p is 0 to 1.
#   A CI always contains the estimate. If your answer breaks one, recheck.
# * After the exam you can email your R script for partial credit, so put a
#   comment like  # Q12  above the code you use for each question.
#
# --- READING summary(reg) ---------------------------------------------
# * Columns: Estimate | Std. Error | t value | Pr(>|t|).
# * The t value and p-value there are ONLY for H0: beta = 0, TWO-sided.
#   Different null (beta = 6.6) or one-sided H1 -> compute it yourself (#T5).
# * One-sided p = half the two-sided p, IF t has the sign H1 predicts.
#   If t has the wrong sign (e.g. H1: beta > 0 but t < 0), never reject.
# * "Residual standard error" = sigma-hat; "on ___ degrees of freedom" = df.
# * df = n - K - 1  (K = number of x's, not counting the intercept).
# * A coefficient showing NA = perfect collinearity (MLR3 broken).
#
# --- CRITICAL VALUES (large df, memorize as a check) --------------------
#               10%      5%      1%
#   one-sided   1.28    1.645    2.33
#   two-sided   1.645   1.96     2.58
# * Small df -> c is a bit bigger (e.g. df = 20, 5% one-sided: 1.72).
# * H1: beta < 0 -> c is NEGATIVE; reject if t < -c.
#
# --- DECISION RULES (all three always agree) --------------------------
# * Reject H0 if |t| > c (two-sided), t > c (H1 >), t < -c (H1 <).
# * Reject H0 if p < alpha.
# * Two-sided: reject H0: beta = v if v is OUTSIDE the (1 - alpha) CI.
# * Reject at 1% -> also reject at 5% and 10%.
#   Fail to reject at 5% -> also fail at 1%.
# * Say "fail to reject", never "accept" H0.
# * Statistically significant is not the same as a big effect. A tiny
#   coefficient can be significant in a huge sample.
#
# --- CHOOSING THE ALTERNATIVE -----------------------------------------
# * "Does X raise/increase y?" -> H1: beta > 0.
# * "Does X lower y?" / "Do SMALLER classes raise scores?" -> H1: beta < 0.
# * "Does X affect y?" / "Is there any effect?" -> H1: beta != 0.
# * Decide H1 from the QUESTION, before you look at the estimate.
#
# --- LOGS AND UNITS ---------------------------------------------------
# * Log on y -> the answer is a PERCENT. Log on x -> the change in x is a PERCENT.
#   log-level: %dy = 100*b*dx   log-log: %dy = b*%dx   level-log: dy = b/100*%dx
# * Predict y from a log(y) model: exp(predicted log y). Never round first.
# * In predict(), type RAW x values; R takes log(sqrft) itself.
# * Percent vs percentage POINT: roe going 10 -> 15 is +5 points.
# * Rescaling: x times c -> slope / c.   y times c -> slope * c.
#   decimal -> percent (x times 100): slope / 100   (67 -> 0.67)
#   percent -> decimal (x / 100):     slope * 100   (0.251 -> 25.1)
#   Rescaling never changes t-stats, p-values or R^2.
#
# --- WHAT MAKES se / Var(b_j) BIGGER -----------------------------------
# * Bigger sigma^2 (noisier errors), smaller n, less spread in X_j
#   (smaller SST_j), X_j more correlated with other x's (R_j^2 near 1).
# * The true size of beta_j does NOT matter.
# * Bigger se -> smaller |t| -> harder to reject, wider CI.
#
# --- OMITTED-VARIABLE BIAS --------------------------------------------
# * Simple slope = multiple slope + b2 * d1   (formula 3.23).
# * Bias sign = sign(effect of omitted var on y) x sign(its correlation with X1).
#     (+)(+) or (-)(-) -> UPWARD     (+)(-) or (-)(+) -> DOWNWARD
# * No bias if the omitted var doesn't affect y OR is uncorrelated with X1.
# * Big n or high R^2 does NOT fix it.
#
# --- ASSUMPTIONS ------------------------------------------------------
# * MLR1 linear in parameters | MLR2 random sample | MLR3 no perfect
#   collinearity | MLR4 E[U|X] = 0 | MLR5 constant error variance |
#   MLR6 errors normal.
# * MLR1-4 -> OLS unbiased.  + MLR5 -> Gauss-Markov: OLS is BLUE (smallest
#   variance).  + MLR6 -> t-statistics follow an exact t distribution.
# * MLR3 broken by an exact combo (age = educ + exper + 6, total = A + B,
#   feet and meters) or n <= K. High-but-not-perfect correlation is fine.
# * MLR4 broken by an omitted variable that affects y AND is correlated
#   with an x (ability & educ) -> x is "endogenous" -> bias.
#
# --- OLS FACTS THAT ARE ALWAYS TRUE (with an intercept) -----------------
# * Residuals average 0.  Cov(each X_j, residuals) = 0.
# * The line passes through the means: ybar = b0 + b1*x1bar + ...
# * NOT true: Cov(Y, residuals) = 0;  "residuals add up to SSR"
#   (they add to 0; their SQUARES add to SSR).
#
# --- R GOTCHAS --------------------------------------------------------
# * Dataset is k401k (not 401k). Variable names are case-sensitive.
# * Get a coefficient by name: coef(reg)["mrate"]; its se:
#   summary(reg)$coefficients["mrate", 2].
# * Missing values: use na.rm = TRUE in mean()/sd(); nobs(reg) is the n the
#   regression actually used (can be less than nrow()).
# * If R says "object not found", run library(wooldridge) again or check spelling.