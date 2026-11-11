# =====================================================================
#  ECN 377  EXAM II CALCULATOR
#  How to use: find the section, change the "PLUG IN" lines, then select
#  that block and run it (Ctrl/Cmd+Enter). Answers print rounded to the
#  hundredths; R keeps everything unrounded until the last step.
#
#  SECTIONS
#   0  Probability tables, Var rules, sample stats   (before Exam I)
#   1  Simple regression by hand (residuals, SSR, R^2, point of means)
#   2  Units and functional form (rescaling, logs, exp())
#   3  Var / sd / se of the slope in SIMPLE regression
#   4  Multiple regression predictions and changes
#   5  Omitted-variable bias  (3.23 both directions, sign table)
#   6  Var / se in MULTIPLE regression  (SST_j, R_j^2, df = n-K-1)
#   7  ONE-SHOT DATASET TOOLBOX  (any lm(): prints every piece)
#   8  Concept cheat sheet (multiple choice answers)
# =====================================================================

if (!require(wooldridge)) install.packages("wooldridge")
library(wooldridge)

r2 <- function(label, x) cat(label, "=", format(round(x, 2), nsmall = 2), "\n")
r4 <- function(label, x) cat(label, "=", format(round(x, 4), nsmall = 4), "\n")


# =====================================================================
# 0. PROBABILITY TABLES AND SAMPLE STATS
# =====================================================================

# ---- 0a. ONE variable from a probability table: E, Var, SD ----------
x0 <- c(1, 2, 3, 4)          # PLUG IN values of X
p0 <- c(0.1, 0.2, 0.3, 0.4)  # PLUG IN probabilities (must sum to 1)

EX0  <- sum(x0 * p0)
VX0  <- sum((x0 - EX0)^2 * p0)
r2("sum of p (should be 1)", sum(p0))
r2("E[X]", EX0); r2("Var(X)", VX0); r2("SD(X)", sqrt(VX0))
# Missing probability? It's 1 - sum(the others).


# ---- 0b. Given E[X] and E[X^2]  ->  Var, SD, then a linear transform --
EX_b  <- 5     # PLUG IN E[X]
EX2_b <- 61    # PLUG IN E[X^2]
a_b   <- 3     # PLUG IN a in  aX + b
b_b   <- -7    # PLUG IN b in  aX + b   (b never affects Var or SD)

VX_b <- EX2_b - EX_b^2
r2("Var(X) = E[X^2] - E[X]^2", VX_b)
r2("E[aX + b]", a_b * EX_b + b_b)
r2("Var(aX + b) = a^2 Var(X)", a_b^2 * VX_b)
r2("SD(aX + b) = |a| SD(X)", abs(a_b) * sqrt(VX_b))
# Reverse: E[X^2] = Var(X) + E[X]^2


# ---- 0c. Var(aX + bY) with a covariance ------------------------------
VX_c <- 5      # PLUG IN Var(X)
VY_c <- 3      # PLUG IN Var(Y)
CXY  <- -0.3   # PLUG IN Cov(X,Y)   (if given Cor: CXY <- cor * sqrt(VX_c*VY_c))
a_c  <- 2      # PLUG IN a
b_c  <- -2     # PLUG IN b   (2X - 2Y -> b = -2)

r2("Var(aX + bY)", a_c^2 * VX_c + b_c^2 * VY_c + 2 * a_c * b_c * CXY)
r2("Cor(X,Y)", CXY / sqrt(VX_c * VY_c))
r2("Cov(aX, bY) = ab Cov", a_c * b_c * CXY)


# ---- 0d. JOINT distribution table -> E, Var, Cov, Cor ----------------
xj <- c(2, 3, 5, 8)           # PLUG IN X in each row
yj <- c(9, 9, 3, 8)           # PLUG IN Y in each row
pj <- c(0.2, 0.3, 0.4, 0.1)   # PLUG IN P in each row

EXj <- sum(xj * pj); EYj <- sum(yj * pj)
VXj <- sum((xj - EXj)^2 * pj); VYj <- sum((yj - EYj)^2 * pj)
CVj <- sum((xj - EXj) * (yj - EYj) * pj)
r2("E[X]", EXj); r2("E[Y]", EYj); r2("Var(X)", VXj); r2("Var(Y)", VYj)
r2("Cov(X,Y)", CVj); r2("Cor(X,Y)", CVj / sqrt(VXj * VYj))
r2("E[XY]", sum(xj * yj * pj))
# Conditional mean E[Y | X = val]:
val_j <- 3   # PLUG IN
r2("E[Y | X = val]", sum(yj[xj == val_j] * pj[xj == val_j]) / sum(pj[xj == val_j]))


# ---- 0e. Sample mean / sd, overall and within a group ----------------
dat0 <- wage1      # PLUG IN dataset
v0   <- "wage"     # PLUG IN variable
g0   <- "female"   # PLUG IN group variable
gv0  <- 1          # PLUG IN group value

r2("sample mean", mean(dat0[[v0]])); r2("sample sd", sd(dat0[[v0]]))
r2("mean in group", mean(dat0[[v0]][dat0[[g0]] == gv0]))
r2("sd in group",   sd(dat0[[v0]][dat0[[g0]] == gv0]))
r2("mean outside group", mean(dat0[[v0]][dat0[[g0]] != gv0]))
r2("n (rows)", nrow(dat0))
# Hand-typed numbers instead: mean(c(...)); sd(c(...))


# =====================================================================
# 1. SIMPLE REGRESSION BY HAND
# =====================================================================

# ---- 1a. Given x and y vectors: everything --------------------------
x1 <- c(2, 3, 5, 7, 10)     # PLUG IN x
y1 <- c(2, 5, 12, 7, 5)     # PLUG IN y
obs1 <- 3                   # PLUG IN which observation's residual / fitted value

b1_1 <- sum((x1 - mean(x1)) * (y1 - mean(y1))) / sum((x1 - mean(x1))^2)
b0_1 <- mean(y1) - b1_1 * mean(x1)
fit1 <- b0_1 + b1_1 * x1
u1   <- y1 - fit1
SST1 <- sum((y1 - mean(y1))^2); SSR1 <- sum(u1^2); SSE1 <- sum((fit1 - mean(y1))^2)
r4("slope b1", b1_1); r4("intercept b0", b0_1)
r2("fitted value of obs", fit1[obs1]); r2("RESIDUAL of obs", u1[obs1])
r2("sum of residuals (always 0)", sum(u1))
r2("sum x*uhat (always 0)", sum(x1 * u1))
r2("SST", SST1); r2("SSE", SSE1); r2("SSR", SSR1); r2("R^2", SSE1 / SST1)
r2("sigma-hat = sqrt(SSR/(n-2))", sqrt(SSR1 / (length(x1) - 2)))
r2("se(b1)", sqrt(SSR1 / (length(x1) - 2)) / sqrt(sum((x1 - mean(x1))^2)))
# Same thing with lm():  summary(lm(y1 ~ x1))


# ---- 1b. Missing residual (residuals sum to 0) -----------------------
known_u <- c(1.4, -0.3, -0.2, 0.1, -0.3)   # PLUG IN the residuals you have
r2("missing residual", -sum(known_u))
# Same trick works for missing x*uhat terms: sum(x*uhat) = 0.


# ---- 1c. SST / SSE / SSR / R^2 bookkeeping ----------------------------
#  SST = SSE + SSR ;  R^2 = SSE/SST = 1 - SSR/SST ;  SST = (n-1) * S_y^2
#  Fill in what you KNOW, leave the rest NA. It solves the rest.
SST_c <- NA     # PLUG IN
SSE_c <- 128    # PLUG IN  (explained)
SSR_c <- NA     # PLUG IN  (residual)
R2_c  <- 0.33   # PLUG IN
n_c   <- NA     # PLUG IN n   (only needed with S_y^2)
Sy2_c <- NA     # PLUG IN sample variance of y   (use sd^2 if given sd)

if (is.na(SST_c) && !is.na(n_c) && !is.na(Sy2_c)) SST_c <- (n_c - 1) * Sy2_c
for (i in 1:3) {
  if (is.na(SST_c) && !is.na(SSE_c) && !is.na(SSR_c)) SST_c <- SSE_c + SSR_c
  if (is.na(SST_c) && !is.na(SSE_c) && !is.na(R2_c))  SST_c <- SSE_c / R2_c
  if (is.na(SST_c) && !is.na(SSR_c) && !is.na(R2_c))  SST_c <- SSR_c / (1 - R2_c)
  if (is.na(SSE_c) && !is.na(SST_c) && !is.na(R2_c))  SSE_c <- R2_c * SST_c
  if (is.na(SSR_c) && !is.na(SST_c) && !is.na(SSE_c)) SSR_c <- SST_c - SSE_c
  if (is.na(SSE_c) && !is.na(SST_c) && !is.na(SSR_c)) SSE_c <- SST_c - SSR_c
  if (is.na(R2_c)  && !is.na(SST_c) && !is.na(SSE_c)) R2_c  <- SSE_c / SST_c
}
r2("SST", SST_c); r2("SSE", SSE_c); r2("SSR", SSR_c); r2("R^2", R2_c)


# ---- 1d. Point of means: ybar = b0 + b1*xbar  (solve for any one) ----
b0_d <- 2     # PLUG IN intercept   (NA if unknown)
b1_d <- 1.8   # PLUG IN slope       (NA if unknown)
xb_d <- 12    # PLUG IN xbar        (NA if unknown)
yb_d <- NA    # PLUG IN ybar        (NA if unknown)

if (is.na(yb_d)) r2("ybar", b0_d + b1_d * xb_d)
if (is.na(b0_d)) r2("intercept b0", yb_d - b1_d * xb_d)
if (is.na(b1_d)) r2("slope b1", (yb_d - b0_d) / xb_d)
if (is.na(xb_d)) r2("xbar", (yb_d - b0_d) / b1_d)
# Slope from summary stats: b1 = Cov(x,y)/Var(x) = Cor * (S_y / S_x)


# ---- 1e. Residual / fitted value of row k in a dataset ---------------
dat1e <- wage1           # PLUG IN dataset
f1e   <- wage ~ tenure   # PLUG IN formula
row1e <- 12              # PLUG IN row number

reg1e <- lm(f1e, data = dat1e)
print(coef(reg1e))
r2("actual y of row", model.response(model.frame(reg1e))[row1e])
r2("fitted value of row", fitted(reg1e)[row1e])
r2("RESIDUAL of row", resid(reg1e)[row1e])
# NOTE: for log(y) models these are in LOG units.


# =====================================================================
# 2. UNITS AND FUNCTIONAL FORM
# =====================================================================

# ---- 2a. Rescaling (level y) ------------------------------------------
#   y multiplied by c  -> slope * c, intercept * c, R^2 same
#   x multiplied by c  -> slope / c, intercept same, R^2 same
#   (x DIVIDED by c is x multiplied by 1/c -> slope * c)
b0_2 <- 3.36     # PLUG IN intercept
b1_2 <- 0.05     # PLUG IN slope
cy   <- 1000     # PLUG IN multiplier on y  (1 if y unchanged; thousands->dollars = 1000)
cx   <- 1        # PLUG IN multiplier on x  (1 if x unchanged; x/1000 -> 1/1000)

cat("--- LEVEL y ---\n")
r2("new slope", b1_2 * cy / cx); r2("new intercept", b0_2 * cy)
cat("--- LOG y (log(y) ~ x or log(x)) ---\n")
r2("new intercept = b0 + log(cy)", b0_2 + log(cy))
r2("new slope (log y, level x) = b1 / cx", b1_2 / cx)
cat("   log-log: slope NEVER changes from rescaling; intercept gets + log(cy) - b1*log(cx)\n")
r2("log-log new intercept", b0_2 + log(cy) - b1_2 * log(cx))
cat("--- LEVEL y, LOG x ---\n")
r2("new slope = b1 * cy", b1_2 * cy)
r2("new intercept = (b0 - b1*log(cx)) * cy", (b0_2 - b1_2 * log(cx)) * cy)


# ---- 2b. Functional form: one change in x ----------------------------
#   level-level  y ~ x           : dy  = b1 * dx
#   level-log    y ~ log(x)      : dy  = (b1/100) * %dx
#   log-level    log(y) ~ x      : %dy = 100 * b1 * dx
#   log-log      log(y) ~ log(x) : %dy = b1 * %dx
b_2b    <- 0.07          # PLUG IN slope
form_2b <- "log-level"   # PLUG IN "level-level","level-log","log-level","log-log"
chg_2b  <- 3             # PLUG IN change in x (units, or % for log x). FALL = negative

if (form_2b == "level-level") r2("dy (units)", b_2b * chg_2b)
if (form_2b == "level-log")   r2("dy (units)", b_2b / 100 * chg_2b)
if (form_2b == "log-level")  {r2("%dy (approx)", 100 * b_2b * chg_2b)
                               r2("%dy (exact)", 100 * (exp(b_2b * chg_2b) - 1))}
if (form_2b == "log-log")    {r2("%dy (approx)", b_2b * chg_2b)
                               r2("%dy (exact)", 100 * ((1 + chg_2b/100)^b_2b - 1))}
# Units of x changed (e.g. slope per MONTH, want per YEAR): chg_2b <- 12


# ---- 2c. Functional form from a DATASET ------------------------------
dat2c <- ceosal1                 # PLUG IN dataset
f2c   <- log(salary) ~ roe       # PLUG IN formula (one x)
form2c <- "log-level"            # PLUG IN form
chg2c <- 5                       # PLUG IN change in x (units or %)

reg2c <- lm(f2c, data = dat2c); b2c <- coef(reg2c)[2]
r4("slope (unrounded shown to 4)", b2c)
if (form2c == "level-level") r2("dy (units)", b2c * chg2c)
if (form2c == "level-log")   r2("dy (units)", b2c / 100 * chg2c)
if (form2c == "log-level")   r2("%dy", 100 * b2c * chg2c)
if (form2c == "log-log")     r2("%dy", b2c * chg2c)


# ---- 2d. Predict y in LEVELS from a log(y) model ---------------------
#   y-hat = exp( predicted log(y) )   (don't round before exp)
b0_2d <- 0.6     # PLUG IN intercept
b1_2d <- 0.07    # PLUG IN slope
x_2d  <- 10      # PLUG IN x value  (for log-log, type the x itself; it logs it)
loglog_2d <- FALSE   # PLUG IN TRUE if log-log

lp <- b0_2d + b1_2d * ifelse(loglog_2d, log(x_2d), x_2d)
r2("predicted log(y)", lp); r2("predicted y = exp()", exp(lp))
# Going the other way: x needed to reach y-target in log-level: (log(y) - b0)/b1


# =====================================================================
# 3. VAR / SD / SE OF THE SLOPE  (SIMPLE regression)
#    Var(b1) = sigma^2 / SST_X ;  SST_X = (n-1) S_X^2 = sum((x-xbar)^2)
#    sigma-hat = sqrt(SSR/(n-2)) ;  se(b1) = sigma-hat / sqrt(SST_X)
# =====================================================================
# Fill in what you have; leave the rest NA.
n3     <- 10     # PLUG IN n
xvec3  <- NA     # PLUG IN c(x values) if given the x's, else NA
SSTX3  <- 28     # PLUG IN SST_X directly (NA if not given)
SX3    <- NA     # PLUG IN sample SD of X  (NA if not given)
SX2_3  <- NA     # PLUG IN sample VARIANCE of X (NA if not given)
sig3   <- NA     # PLUG IN sigma (true) or sigma-hat (NA if not given)
sig2_3 <- NA     # PLUG IN sigma^2 (NA if not given)
SSR3   <- 804    # PLUG IN SSR (NA if not given)

if (!all(is.na(xvec3))) { SSTX3 <- sum((xvec3 - mean(xvec3))^2); n3 <- length(xvec3) }
if (is.na(SSTX3) && !is.na(SX3))   SSTX3 <- (n3 - 1) * SX3^2
if (is.na(SSTX3) && !is.na(SX2_3)) SSTX3 <- (n3 - 1) * SX2_3
if (is.na(sig2_3) && !is.na(sig3)) sig2_3 <- sig3^2
if (is.na(sig2_3) && !is.na(SSR3)) sig2_3 <- SSR3 / (n3 - 2)
r2("SST_X", SSTX3)
r2("sigma^2 (or sigma-hat^2 = SSR/(n-2))", sig2_3)
r2("sigma (or sigma-hat)", sqrt(sig2_3))
r2("Var(b1)", sig2_3 / SSTX3)
r2("sd(b1) / se(b1)", sqrt(sig2_3 / SSTX3))

# ---- 3b. Sample k times as large -> sd / sqrt(k); Var / k ------------
sd3b <- 0.38   # PLUG IN current sd(b1)  (or Var: divide by k instead)
k3b  <- 16     # PLUG IN k
r2("new sd(b1)", sd3b / sqrt(k3b)); r2("new Var(b1) (if sd3b were Var)", sd3b / k3b)
#  sigma doubles -> sd doubles.  SST_X 1/k as big -> sd * sqrt(k).
#  Need sd(b1) to fall to target: k = (sd_old / sd_target)^2


# ---- 3c. Dataset: sigma-hat, SST_X, se(b1) by hand -------------------
dat3c <- wage1          # PLUG IN dataset
f3c   <- wage ~ educ    # PLUG IN formula (one x)

reg3c <- lm(f3c, data = dat3c); xv3c <- model.matrix(reg3c)[, 2]
n3c <- nobs(reg3c); SSR3c <- sum(resid(reg3c)^2); SSTX3c <- sum((xv3c - mean(xv3c))^2)
r2("n", n3c); r2("SSR", SSR3c); r2("sigma-hat", sqrt(SSR3c / (n3c - 2)))
r2("SST_X", SSTX3c); r2("S_X^2", var(xv3c))
r2("se(b1) by hand", sqrt(SSR3c / (n3c - 2)) / sqrt(SSTX3c))
r2("se(b1) from summary (check)", summary(reg3c)$coefficients[2, 2])


# =====================================================================
# 4. MULTIPLE REGRESSION: PREDICTIONS AND CHANGES
# =====================================================================

# ---- 4a. Hand-typed coefficients ------------------------------------
b4    <- c(1.8, 0.039, -0.037)  # PLUG IN c(intercept, b1, b2, ...)
x4    <- c(10, 5)               # PLUG IN c(x1, x2, ...) for a prediction
dx4   <- c(2, 3)                # PLUG IN c(dx1, dx2, ...) for a change (falls negative)
logy4 <- TRUE                   # PLUG IN TRUE if y is log(y)

pred4 <- b4[1] + sum(b4[-1] * x4); chg4 <- sum(b4[-1] * dx4)
if (!logy4) { r2("y-hat", pred4); r2("change in y-hat", chg4) }
if (logy4)  { r2("predicted log(y)", pred4); r2("predicted y = exp()", exp(pred4))
              r2("%dy approx = 100*sum(b*dx)", 100 * chg4)
              r2("%dy exact", 100 * (exp(chg4) - 1)) }
# Point of means: ybar = b0 + sum(b * xbar)  -> put the means in x4.
# Solve for a missing intercept: b0 = ybar - sum(b * xbar)


# ---- 4b. Dataset: prediction, change, prediction at the means --------
dat4 <- wage1                                         # PLUG IN dataset
f4   <- log(wage) ~ educ + exper + tenure             # PLUG IN formula
new4 <- data.frame(educ = 12, exper = 10, tenure = 3) # PLUG IN values for prediction
chg4b <- c(exper = 2, tenure = 1)                     # PLUG IN c(var = change, ...)
logy4b <- TRUE                                        # PLUG IN TRUE if y is log(y)

reg4 <- lm(f4, data = dat4); print(round(coef(reg4), 4))
p4 <- predict(reg4, newdata = new4)
c4 <- sum(coef(reg4)[names(chg4b)] * chg4b)
if (!logy4b) { r2("predicted y", p4); r2("change in predicted y", c4) }
if (logy4b)  { r2("predicted log(y)", p4); r2("predicted y in levels = exp()", exp(p4))
               r2("%dy approx", 100 * c4); r2("%dy exact", 100 * (exp(c4) - 1)) }
# Prediction at the sample means of every x (= mean of y-hat):
mf4 <- model.frame(reg4)
r2("prediction at means of x's", mean(fitted(reg4)))
r2("mean of y (level-level models: same number)", mean(model.response(mf4)))
# Two people compared (difference in predictions):
#   predict(reg4, data.frame(...A...)) - predict(reg4, data.frame(...B...))


# =====================================================================
# 5. OMITTED-VARIABLE BIAS
#    (3.23)  b1_tilde = b1_hat + b2_hat * d1_tilde
#    Bias(b1_tilde) = beta2 * d1_tilde
# =====================================================================

# ---- 5a. Solve 3.23 for ANY one missing piece (put NA there) --------
b1t <- -0.33   # PLUG IN simple slope      b1_tilde
b1h <- NA      # PLUG IN multiple slope    b1_hat
b2h <- 1.47    # PLUG IN multiple slope on X2 (or true beta2)
d1t <- 0.89    # PLUG IN slope of X2 on X1  d1_tilde

if (is.na(b1t)) r2("b1_tilde (simple)",   b1h + b2h * d1t)
if (is.na(b1h)) r2("b1_hat (multiple)",   b1t - b2h * d1t)
if (is.na(b2h)) r2("b2_hat",             (b1t - b1h) / d1t)
if (is.na(d1t)) r2("d1_tilde",           (b1t - b1h) / b2h)
if (!is.na(b2h) && !is.na(d1t)) r2("bias = b2 * d1", b2h * d1t)
# d1_tilde from summary stats: d1 = Cov(X1,X2)/Var(X1) = Cor * S_X2/S_X1


# ---- 5b. Dataset: all three regressions + check ---------------------
dat5 <- bwght      # PLUG IN dataset
y5   <- "bwght"    # PLUG IN Y
x1_5 <- "cigs"     # PLUG IN included X1
x2_5 <- "faminc"   # PLUG IN omitted X2

simple5 <- lm(as.formula(paste(y5, "~", x1_5)), data = dat5)
multi5  <- lm(as.formula(paste(y5, "~", x1_5, "+", x2_5)), data = dat5)
delta5  <- lm(as.formula(paste(x2_5, "~", x1_5)), data = dat5)
r4("simple slope b1_tilde", coef(simple5)[x1_5])
r4("multiple slope b1_hat", coef(multi5)[x1_5])
r4("b2_hat (X2 in multiple)", coef(multi5)[x2_5])
r4("d1_tilde (X2 on X1)", coef(delta5)[x1_5])
r2("b2_hat * d1_tilde", coef(multi5)[x2_5] * coef(delta5)[x1_5])
r2("check: simple - multiple", coef(simple5)[x1_5] - coef(multi5)[x1_5])
r2("simple slope", coef(simple5)[x1_5]); r2("multiple slope", coef(multi5)[x1_5])
# For log y: wrap y5 like  y5 <- "log(wage)"


# ---- 5c. Direction of the bias (two-legged table) -------------------
#                      corr(X1,X2) > 0     corr(X1,X2) < 0
#        beta2 > 0     UPWARD (overstate)  DOWNWARD (understate)
#        beta2 < 0     DOWNWARD            UPWARD
#   Either one is 0 -> NO bias.
b2_sign   <- +1   # PLUG IN +1 if omitted var RAISES Y, -1 if LOWERS
corr_sign <- -1   # PLUG IN +1 if moves WITH X1, -1 if moves OPPOSITE
s5 <- b2_sign * corr_sign
cat("bias direction:", ifelse(s5 > 0, "UPWARD (overstates)",
                              ifelse(s5 < 0, "DOWNWARD (understates)", "none")), "\n")
# Upward bias = estimate is too HIGH (true effect = estimate - bias).


# =====================================================================
# 6. VAR / SE IN MULTIPLE REGRESSION
#    Var(b_j) = sigma^2 / [ SST_j (1 - R_j^2) ]
#    sigma-hat = sqrt( SSR / (n - K - 1) )      df = n - K - 1
#    se(b_j)  = sigma-hat / sqrt( SST_j (1 - R_j^2) )
#    R_j^2 = R^2 from regressing X_j on the OTHER x's
# =====================================================================

# ---- 6a. Hand-typed numbers (leave unknowns NA) ---------------------
n6     <- 100   # PLUG IN n
K6     <- 3     # PLUG IN K (number of x's, NOT counting intercept)
SSR6   <- 450   # PLUG IN SSR           (NA if given sigma / sigma-hat)
sig6   <- NA    # PLUG IN sigma or sigma-hat (NA if given SSR)
SSTj6  <- 60    # PLUG IN SST_j         (NA if given S_j)
Sj6    <- NA    # PLUG IN sample SD of X_j   (NA if given SST_j or variance)
Sj2_6  <- NA    # PLUG IN sample VARIANCE of X_j
Rj2_6  <- 0.4   # PLUG IN R_j^2 (0 in simple regression)

if (is.na(sig6))   sig6  <- sqrt(SSR6 / (n6 - K6 - 1))
if (is.na(SSTj6) && !is.na(Sj6))   SSTj6 <- (n6 - 1) * Sj6^2
if (is.na(SSTj6) && !is.na(Sj2_6)) SSTj6 <- (n6 - 1) * Sj2_6
r2("df = n - K - 1", n6 - K6 - 1)
r2("sigma-hat", sig6); r2("sigma-hat^2", sig6^2)
r2("SST_j", SSTj6); r2("SST_j(1 - R_j^2)", SSTj6 * (1 - Rj2_6))
r2("VIF = 1/(1 - R_j^2)", 1 / (1 - Rj2_6))
r2("Var(b_j)", sig6^2 / (SSTj6 * (1 - Rj2_6)))
r2("se(b_j)", sig6 / sqrt(SSTj6 * (1 - Rj2_6)))
# Reverse problems:
#   given se, find R_j^2:  1 - (sig/se)^2 / SST_j
#   given se, find SST_j:  (sig/se)^2 / (1 - R_j^2)
#   given se, find sigma:  se * sqrt(SST_j (1 - R_j^2))
se_given <- NA   # PLUG IN a se to reverse-solve (else NA)
if (!is.na(se_given)) {
  r2("R_j^2 implied", 1 - (sig6 / se_given)^2 / SSTj6)
  r2("SST_j implied", (sig6 / se_given)^2 / (1 - Rj2_6))
  r2("sigma implied", se_given * sqrt(SSTj6 * (1 - Rj2_6)))
}


# ---- 6b. Dataset: se(b_j) piece by piece, checked vs summary --------
dat6 <- gpa1                       # PLUG IN dataset
f6   <- colGPA ~ ACT + hsGPA       # PLUG IN formula
xj6  <- "hsGPA"                    # PLUG IN which X_j

reg6 <- lm(f6, data = dat6); X6 <- model.matrix(reg6)[, -1, drop = FALSE]
n6b <- nobs(reg6); K6b <- ncol(X6); SSR6b <- sum(resid(reg6)^2)
sig6b <- sqrt(SSR6b / (n6b - K6b - 1))
xjv <- X6[, xj6]; SSTj6b <- sum((xjv - mean(xjv))^2)
others <- X6[, colnames(X6) != xj6, drop = FALSE]
Rj2_6b <- if (ncol(others) == 0) 0 else summary(lm(xjv ~ others))$r.squared
r2("n", n6b); r2("K", K6b); r2("df", n6b - K6b - 1)
r2("SSR", SSR6b); r2("sigma-hat", sig6b)
r2("SST_j", SSTj6b); r4("R_j^2", Rj2_6b)
r2("se(b_j) by hand", sig6b / sqrt(SSTj6b * (1 - Rj2_6b)))
r2("se(b_j) from summary (check)", summary(reg6)$coefficients[xj6, 2])
r2("Var(b_j)", sig6b^2 / (SSTj6b * (1 - Rj2_6b)))


# =====================================================================
# 7. ONE-SHOT DATASET TOOLBOX
#    Set data + formula, run, read off whatever the question asks for.
# =====================================================================
dat7 <- wage1                          # PLUG IN dataset
f7   <- wage ~ educ + exper + tenure   # PLUG IN formula
# Subset first if needed, e.g.  dat7 <- wage1[wage1$female == 1, ]

reg7 <- lm(f7, data = dat7); s7 <- summary(reg7)
X7 <- model.matrix(reg7)[, -1, drop = FALSE]; y7 <- model.response(model.frame(reg7))
n7 <- nobs(reg7); K7 <- ncol(X7); SSR7 <- sum(resid(reg7)^2); SST7 <- sum((y7 - mean(y7))^2)
cat("\nCOEFFICIENTS (estimate, std. error):\n"); print(round(s7$coefficients[, 1:2], 4))
r2("n", n7); r2("K", K7); r2("df = n-K-1", n7 - K7 - 1)
r2("SST", SST7); r2("SSE", SST7 - SSR7); r2("SSR", SSR7)
r4("R^2", s7$r.squared); r4("adj R^2", s7$adj.r.squared)
r2("sigma-hat", sqrt(SSR7 / (n7 - K7 - 1))); r2("mean of y", mean(y7))
cat("\nPer-variable pieces:\n")
for (v in colnames(X7)) {
  xv <- X7[, v]; oth <- X7[, colnames(X7) != v, drop = FALSE]
  Rj <- if (ncol(oth) == 0) 0 else summary(lm(xv ~ oth))$r.squared
  cat(sprintf("  %-12s mean=%.2f  SST_j=%.2f  R_j^2=%.4f  VIF=%.2f  se(by hand)=%.4f\n",
              v, mean(xv), sum((xv - mean(xv))^2), Rj, 1/(1 - Rj),
              sqrt(SSR7/(n7-K7-1)) / sqrt(sum((xv - mean(xv))^2) * (1 - Rj))))
}
# Residual of row k:  resid(reg7)[k]      Fitted:  fitted(reg7)[k]
# Coefficient by name: coef(reg7)["educ"]
# Perfect collinearity: R reports NA for the dropped variable.


# =====================================================================
# 8. CONCEPT CHEAT SHEET  (multiple choice)
# =====================================================================
# OLS ALGEBRA (always true, with an intercept):
#   residuals sum/average to 0; Cov(each X_j, residuals) = 0; sum x*uhat = 0;
#   line passes through the point of means; SST = SSE + SSR.
#   NOT true: Cov(Y, residuals) = 0; residuals are 0 in big samples;
#             residuals add up to SSR (they add to 0; their SQUARES add to SSR).
#   The OLS line = residuals sum to 0 AND the SMALLEST sum of squared residuals.
#
# UNBIASED (E[b1] = beta1): averaged over many samples b1 equals beta1.
#   Individual estimates still vary (Var > 0).
# SMALLER VARIANCE is better: estimates land closer to beta1 sample to sample.
#
# Var(b1) = sigma^2/SST_X  (simple)   Var(b_j) = sigma^2/[SST_j(1-R_j^2)]
#   BIGGER with: larger sigma^2, smaller n, X bunched together, higher R_j^2
#                (X_j more correlated with the other x's = multicollinearity)
#   SMALLER with: larger n, more spread in X, smaller sigma^2, lower R_j^2
#   Doesn't matter: the true slope beta1 or intercept beta0.
#
# ASSUMPTIONS
#   SLR3/MLR3: X varies; no perfect collinearity. Fails if: all X identical,
#     one X = exact linear combo of others (totexpend = A + B; income in $ and
#     in $1000s; male + female = 1 with intercept), or n < K + 1.
#     High-but-not-perfect correlation does NOT violate it (just raises Var).
#     R reports NA for the dropped variable.
#   SLR4/MLR4 (E[U|X]=0): fails when an omitted factor in U affects Y AND is
#     correlated with X (ability & educ; income & class size) -> biased, endogenous.
#     NOT caused by: units, small n, high correlation among included x's.
#   SLR5/MLR5 homoskedasticity: Var(U|X) constant. Spread growing with X ->
#     fails; OLS still UNBIASED but Var formula is wrong.
#   Gauss-Markov: under MLR1-MLR5, OLS is BLUE = smallest variance among
#     linear unbiased estimators.
#   Why not add every variable: can raise variance (higher R_j^2) and can
#     cause perfect collinearity. Irrelevant variables do NOT cause bias.
#
# OMITTED-VARIABLE BIAS: none if beta2 = 0 OR X2 uncorrelated with X1.
#   Large n / high R^2 do NOT remove it.
#   Class size & family income: income raises scores (+), richer districts have
#     SMALLER classes (-) -> (+)(-) = biased DOWNWARD (more negative than true).
#   Ability & educ: (+)(+) -> UPWARD.   Land quality & fertilizer: UPWARD.
#   Tutoring & prior ability: ability raises scores (+), low-ability kids get
#     more tutoring (-) -> DOWNWARD (understates tutoring).
#   Story reading: multiple slope = effect holding X2 fixed; the difference
#   (simple - multiple = b2*d1) is X2's effect "riding along".
#
# UNITS: y*c -> slope*c, intercept*c.  x*c -> slope/c.  R^2 never changes.
#   log(y) with y*c -> only intercept changes (+ log c); slope same.
#   log-log: slope (elasticity) never changes with units.
#
# LOG READINGS
#   level-log   y = b0 + b1 log(x): 1% rise in x -> y changes b1/100 units
#   log-level   log(y) = b0 + b1 x: 1 unit rise in x -> y changes 100*b1 %
#   log-log     log(y) = b0 + b1 log(x): 1% rise in x -> y changes b1 %
#
# POPULATION vs SAMPLE: mu_Y, beta1, sigma are fixed numbers; Ybar, b1,
#   sigma-hat are random variables (change sample to sample).
# Var(X + b) = Var(X); Var(aX) = a^2 Var(X); E[aX + b] = aE[X] + b.
