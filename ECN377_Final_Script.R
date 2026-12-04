# ===========================================================================
#  ECN 377 FINAL -- Brecken's script, by TOPIC, written Dr. Loh's way
#  Fri Dec 4  *  open notes, open R  *  round answers to 2 decimals
# ---------------------------------------------------------------------------
#  HOW TO USE
#   1. Run the 3 setup lines below the chapter list. The last one must print
#      5.896103 (5.90). If it doesn't, the data isn't loading -- fix that first.
#   2. A DATA question, or numbers to compute? Use the TEMPLATE list just below.
#   3. A CONCEPT question ("which is correct", "what does it mean")? Ctrl/Cmd + F
#      a word or two from it. The first hit is the chapter list; press Enter and
#      you jump to that chapter. Keep pressing Enter to step through it.
#      Landed somewhere odd? Ctrl + Home (Mac: Cmd + Up) jumps to the top of the
#      file; search again from there. "CHAPTER 7 --" (2 dashes) skips the
#      chapter list: it hits this line, then Enter -> chapter 7's header.
#      On a Mac, two spaces in a row can turn into ". " -- type single spaces.
#   4. Every chapter: WATCH OUT -> RULES -> CONCEPT QUESTIONS (his real exam,
#      problem set and quiz questions with the right answer) -> RECIPES.
#
#  TEMPLATE LIST -- what does the question ASK FOR?  Then Ctrl/Cmd + F that
#  template's name and number exactly as written below: the first hit is this
#  list, press Enter -> the template itself.
#  In the template: change the <<< lines, click inside the code, press
#  Cmd + Option + T (Windows: Ctrl + Alt + T), read the answer with that name.
#    mean, average, sd, how many, mean within a group, share ...... TEMPLATE 01
#    slope, intercept, R2, % of the variation, residual, df ........ TEMPLATE 02
#    predicted value (in dollars when log(y)) ...................... TEMPLATE 03
#    change in predicted y, "by about what percent" ................ TEMPLATE 04
#    t-statistic, test whether, critical value, reject? ............ TEMPLATE 05
#    p-value (two-sided or one-sided) .............................. TEMPLATE 06
#    confidence interval, lower or upper bound ..................... TEMPLATE 07
#    left out / omitted variable, b2-hat * delta1, biased up/down .. TEMPLATE 08
#    se by hand, sigma-hat, Rj2, SST_j, degrees of freedom ......... TEMPLATE 09
#    NO DATA: numbers given -> t, critical value, p-value, CI ...... TEMPLATE 10
#    NO DATA: predicted y, changes, %, y-bar, (3.23), SST, units ... TEMPLATE 11
#    NO DATA: probability table, sd of a list, se, k times data .... TEMPLATE 12
#    a CI is given: is a number inside it? reject? -> CHAPTER 8, search: inside the interval
#  GAME PLAN
#   Pass 1: everything you can do in about 2 minutes; 45 seconds max looking
#   something up, then mark it and move on. Pass 2: the skipped ones.
#   Last 5 minutes: NOTHING BLANK. Keep unrounded numbers in R; round only the
#   final answer. Last 2 minutes: File > Save, upload if he asks.
#
#  CHAPTERS -- the first hit for any word below; press Enter to go there
#   CHAPTER 1  BASICS: MEANS, STANDARD DEVIATIONS, CORRELATION, PERCENTS
#        sample mean, average, mean of, among, standard deviation,
#        sample variance, covariance, correlation, percent change,
#        percentage point, population, sample, type of data, cross section,
#        cross-section, time series, time-series, panel, causation,
#        confounder, ceteris paribus, how many, share
#   CHAPTER 2  PROBABILITY: TABLES, E[X], Var(X), RULES, CONDITIONAL
#        probability, probabilities, takes the values, expected value, E[X],
#        E[X^2], Var(aX, joint, independent, conditional, E[Y |, given X,
#        fair coin, equally likely
#   CHAPTER 3  OLS LINE AND FIT: SLOPE, RESIDUALS, R-SQUARED
#        OLS slope, OLS intercept, OLS line, least squares, fitted,
#        residual, over-predicted, under-predicted, sum of squared, SST,
#        SSE, SSR, total sum, explained sum, R-squared, R2, R^2, variation,
#        point of means, sample mean of y, error term, dependent variable,
#        intercept parameter
#   CHAPTER 4  PREDICTIONS AND CHANGES: LOGS, PERCENTS, UNITS
#        predicted value, predicted wage, predicted salary, predicted y,
#        how much does, about what percent, log, log-level, log-log,
#        level-log, elasticity, exp(, in dollars, what does the,
#        measured as a decimal, measured in percent, instead of thousands,
#        rescal, rises by, falls by
#   CHAPTER 5  ASSUMPTIONS AND BIAS: MLR1-6, OMITTED VARIABLE BIAS
#        unbiased, biased, bias, assumption, MLR, SLR, perfect collinearity,
#        collinear, endogenous, exogenous, zero conditional mean, E[U,
#        omitted, omit, left out, leaves out, leaving out, upward, downward,
#        overstate, understate, delta, (3.23), 3.23, Table 3.2,
#        simple-regression slope, multiple-regression slope, 1000 samples,
#        many samples
#   CHAPTER 6  STANDARD ERRORS: se, SIGMA-HAT, DEGREES OF FREEDOM
#        standard error, se(, sd(b, sd(beta, Var(b, Var(beta,
#        variance of the, sigma-hat, sigma hat, SST_j, SSTj, SST_X, SSTx,
#        Rj2, R_j, degrees of freedom, df, times as large, BLUE,
#        Gauss-Markov, best linear, smaller variance,
#        Residual standard error
#   CHAPTER 7  T-STATISTICS AND T-TESTS
#        t-statistic, t statistic, t-stat, t stat, t value, t-test,
#        hypothes, test whether, H0, H1, null, alternative, reject,
#        critical value, significance level, significant, alpha, one-sided,
#        two-sided, Type I, t distribution, normality, simulation, reduce
#   CHAPTER 8  P-VALUES AND CONFIDENCE INTERVALS
#        p-value, p value, Pr(>|t|), smallest significance,
#        confidence interval, confint, interval, 95%, 99%, 90%, lower bound,
#        upper bound, wider, narrower, lie in, lies in, inside the interval,
#        outside the interval, in the interval, both intervals,
#        neither interval
#   CHAPTER 9  TEMPLATES FOR DATA AND NUMBERS QUESTIONS
#        templates for data
#   ANSWERS    # Q1 - # Q40 near the bottom.   DRILL: 8 practice questions
# ==========================================================================

library(wooldridge)        # if this errors: install.packages("wooldridge")
options(scipen = 10)       # print 0.0041, not 4.1e-03
data("wage1"); mean(wage1$wage)   # CHECK: 5.896103 means your data works


# ==========================================================================
#  CHAPTER 1 -- BASICS: MEANS, STANDARD DEVIATIONS, CORRELATION, PERCENTS
#  SEARCH WORDS: sample mean, average, mean of, among, standard deviation,
#                sample variance, covariance, correlation, percent change,
#                percentage point, population, sample, type of data,
#                cross section, cross-section, time series, time-series, panel,
#                causation, confounder, ceteris paribus, how many, share
# ==========================================================================
# WATCH OUT
#  Load the data first (data("hprice1")), and spell the variable exactly as the
#    question does. mean(d$x) and sd(d$x) are one-liners -- don't overthink them.
#  Sample variance divides by n - 1 (var() and sd() already do).
#  Percent change = (new - old) / old * 100. Percentage POINTS = new - old.
# RULES
#  Population = the whole group; its numbers (mu, beta) are FIXED.
#  Sample = what you observe; anything from it (Y-bar, b-hat, se) is RANDOM --
#    it changes from sample to sample. Y-bar estimates the population mean mu;
#    the sample variance and covariance estimate the population ones.
#  Cross section: many units at one time (wage1). Time series: one unit over
#    time. Panel: the same units over time. Pooled: a new sample each year.
#  Correlation is not causation: a confounder (ability, city size) drives both.
#  Ceteris paribus = holding everything else fixed.
#  sd = sqrt(variance). Correlation = cov / (sd_x * sd_y): between -1 and 1, NO
#    units. Covariance changes with units.
#  Mean of a 0/1 variable = the share of 1s (mean(wage1$female) = 0.48 -> 48%).
# CONCEPT QUESTIONS -- his real questions with the right answer, then a few rules
#  Q: "A company's closing stock price, recorded every trading day from 2015 to
#     2024, is..."  [Exam I Q1]
#     -> time-series data
#  Q: "wage1 is 526 workers in 1976. What type of data?"
#     -> cross-section
#  Q: "A researcher uses the sample mean Y-bar to estimate the population mean
#     mu_Y. Which is correct?"  [Exam II Q1]
#     -> Y-bar is a random variable that changes from sample to sample, while mu_Y
#        is a fixed number.
#  Q: "Across U.S. cities, more police goes with more crime. Which statement is
#     best?"  [Exam I Q2]
#     -> The correlation alone can't show police cause crime; bigger cities have
#        more of both.
#  Q: "Average wage rises with education. Does that prove school raises pay?"
#     -> No: a confounder like ability can raise both school and pay.
#  Q: "Unemployment falls from 5% to 4%. Select all that are correct."  [Exam I
#     Q3]
#     -> It fell by 1 percentage point. | It fell by 20%.   (select all)
#  Q: "Correlation after changing units (dollars -> thousands)?"
#     -> Unchanged: correlation has no units. Covariance does change.
#  Q: "What does mean(wage1$female) return?"
#     -> 0.48 = the SHARE of the sample with female = 1 (48% women).

# --- RECIPE: mean of a list (numbers given) -------------------------------
# Q: "Find the sample mean of ..."   "the first is 43 and the other 17 are all 2"
#    "A set of 10 numbers adds up to 200. What is their mean?"
x <- c(43, rep(2, 17))     # rep(2, 17) = seventeen 2s
mean(x)                    # 4.28   (= sum(x) / length(x))
200 / 10                   # sum / how many = 20

# --- RECIPE: sample variance, sd, covariance, correlation of lists ---------
# Q: "Find the sample standard deviation of x = (15, 18, 6, 7, 12)"
#    "sample variance"   "sample covariance"   "sample correlation"
x <- c(15, 18, 6, 7, 12)
var(x)                     # 26.3
sd(x)                      # 5.13
x <- c(2, 4, 5, 8, 10)
y <- c(8, 9, 3, 4, 5)
cov(x, y)                  # -4.8
cor(x, y)                  # -0.58

# --- RECIPE: correlation from a covariance and spreads ---------------------
# Q: "sample covariance S_xy = 11, sd S_x = 3, sample variance S_y^2 = 64.
#    Find the sample correlation"
Sxy <- 11
Sx  <- 3
Sy  <- sqrt(64)            # a VARIANCE was given -> take sqrt first
Sxy / (Sx * Sy)            # 0.46

# --- RECIPE: percent change vs percentage points ---------------------------
# Q: "rises from 3.4% to 4.5%. Percent change?"   "percentage-point change"
old <- 3.4
new <- 4.5
(new - old) / old * 100    # 32.35  percent change
new - old                  # 1.1    percentage-point change

# --- RECIPE: WITH DATA -- mean, sd, a group's mean, a share, n -------------
# Q: "Data: hprice1 ... What is the sample mean house price?"
#    "Data: hprice1 ... sample standard deviation of sqrft"
#    "Data: wage1 ... sample mean hourly wage among women (female = 1)"
#    "mean hourly wage among married workers? Among unmarried workers?"
#    "average wage among workers with exactly 16 years of education"
#    "What number does mean(wage1$female) return, and what does it mean?"
#    "How many workers are in the wage1 sample?"
data("hprice1")
mean(hprice1$price)                     # 293.55
sd(hprice1$sqrft)                       # 577.19
data("wage1")
mean(wage1$wage[wage1$female == 1])     # women only: 4.59  ([ ] keeps those rows)
mean(wage1$wage[wage1$married == 1])    # married: 6.57
mean(wage1$wage[wage1$married == 0])    # unmarried: 4.84
mean(wage1$wage[wage1$educ == 16])      # exactly 16 years: 8.04
mean(wage1$female)                      # 0.48 = share female (48% of workers)
nrow(wage1)                             # n = 526


# ==========================================================================
#  CHAPTER 2 -- PROBABILITY: TABLES, E[X], Var(X), RULES, CONDITIONAL
#  SEARCH WORDS: probability, probabilities, takes the values, expected value,
#                E[X], E[X^2], Var(aX, joint, independent, conditional, E[Y |,
#                given X, fair coin, equally likely
# ==========================================================================
# WATCH OUT
#  A table: weight by p -> sum(x * p). NEVER var() / sd() / mean() on a table.
#  A VARIANCE given -> sqrt for the sd. An SD given -> square it for the variance.
#  Var(aX + b) = a^2 Var(X): the + b drops out and the a gets SQUARED.
# RULES
#  E[X] = sum(x * p).  E[X^2] = sum(x^2 * p).  Var(X) = E[X^2] - E[X]^2.  sd = sqrt.
#  E[aX + bY + c] = aE[X] + bE[Y] + c.   sd(aX + b) = |a| sd(X).
#  Var(aX + bY) = a^2 Var(X) + b^2 Var(Y) + 2ab Cov(X, Y).
#  Independent -> Cov = 0.  Cov = E[XY] - E[X]E[Y].  Cor = Cov / (sdX sdY)
#  E[Y | X = x] = the average of Y in the X = x group.  E[X | X] = X.
#  Var(Y | X = x) = the spread of Y inside that group.
# CONCEPT QUESTIONS -- his real questions with the right answer, then a few rules
#  Q: "New cars sold in the U.S.: which is larger?"  [Exam I Q7]
#     -> E[price | Rolls-Royce]
#  Q: "U.S. residents: which is larger?"  [Exam I Q8]
#     -> Var(income | age 40)
#  Q: "Which is larger: E[ | ] or Var( | )?"
#     -> Compare the groups: E[price | Rolls-Royce] > E[price | Toyota]; incomes
#        spread more at age 40 than at age 10.

# --- RECIPE: E[X], E[X^2], Var, sd from a probability table ---------------
# Q: "X takes the values 0, 6 and 8 with probabilities 0.4, 0.4 and 0.2.
#    Find Var(X)"   "Find E[X]"   "Find the standard deviation of X"
x <- c(0, 6, 8)
p <- c(0.4, 0.4, 0.2)      # must add to 1
EX   <- sum(x * p)
EX2  <- sum(x^2 * p)
VarX <- EX2 - EX^2
c(EX = EX, EX2 = EX2, VarX = VarX, sdX = sqrt(VarX))   # 4, 27.2, 11.2, 3.35
# Q: "A fair coin gives 10 on heads and 2 on tails"  -> p <- c(0.5, 0.5)
#    "takes the values 2, 4, 5, each with probability 1/3" -> p <- rep(1/3, 3)
x <- c(2, 4, 5)
p <- rep(1/3, 3)
sum(x * p)                 # E[X] = 3.67

# --- RECIPE: rules for aX + b and aX + bY ----------------------------------
# Q: "E[X] = 5 and E[X^2] = 37. Find the sd of 4X - 4"
#    "Var(X) = 10, Var(Y) = 4, Cov(X, Y) = -3.4. Find Var(2X - 2Y)"
#    "E[X] = 4, E[Y] = 3, E[XY] = 14. Find Cov(X, Y)"   "X and Y independent"
EX <- 5; EX2 <- 37
VarX <- EX2 - EX^2         # 12
4 * sqrt(VarX)             # sd(4X - 4) = 13.86 (the -4 drops out)
a <- 2; b <- -2; VarX <- 10; VarY <- 4; CovXY <- -3.4
a^2 * VarX + b^2 * VarY + 2 * a * b * CovXY   # Var(2X - 2Y) = 83.2
14 - 4 * 3                 # Cov = E[XY] - E[X]E[Y] = 2
2 / (2 * 5)                # Cor = Cov / (sdX * sdY), with sdX = 2, sdY = 5: 0.2
3 + 4                      # independent: Var(X + Y) = Var(X) + Var(Y) = 7

# --- RECIPE: correlation from a joint table (x, y, probability rows) -------
# Q: "joint probability table ... Find Cor(X, Y)"   "Find Cov(X, Y)"
xj <- c(2, 4, 5, 8)
yj <- c(11, 2, 6, 8)
pj <- c(0.1, 0.4, 0.3, 0.2)
EX <- sum(xj * pj); EY <- sum(yj * pj)
Cov <- sum(xj * yj * pj) - EX * EY
sdX <- sqrt(sum(xj^2 * pj) - EX^2)
sdY <- sqrt(sum(yj^2 * pj) - EY^2)
c(Cov = Cov, Cor = Cov / (sdX * sdY))      # Cov = 1.23, Cor = 0.23

# --- RECIPE: conditional expectation from a table --------------------------
# Q: "Given X = x, Y takes 9, 22, 30 with probabilities 0.5, 0.3, 0.2.
#    Find E[3Y + 6 | X = x]"
y <- c(9, 22, 30)
p <- c(0.5, 0.3, 0.2)
EY <- sum(y * p)
c(EY = EY, answer = 3 * EY + 6)            # 17.1, and 57.3


# ==========================================================================
#  CHAPTER 3 -- OLS LINE AND FIT: SLOPE, RESIDUALS, R-SQUARED
#  SEARCH WORDS: OLS slope, OLS intercept, OLS line, least squares, fitted,
#                residual, over-predicted, under-predicted, sum of squared,
#                SST, SSE, SSR, total sum, explained sum, R-squared, R2, R^2,
#                variation, point of means, sample mean of y, error term,
#                dependent variable, intercept parameter
# ==========================================================================
# WATCH OUT
#  Residual = ACTUAL - FITTED (y - y-hat), not the other way around.
#  "% of the variation explained" = 100 * R2.
#  A tiny printed number like -5.4e-14 means 0.
# RULES
#  Y = b0 + b1 X + U: b0 = intercept PARAMETER, b1 = slope PARAMETER, U = error term.
#  OLS = the line with the smallest sum of SQUARED residuals (they also sum to 0).
#  b1-hat = S_xy / S_x^2 = cov(x, y) / var(x).   b0-hat = y-bar - b1-hat * x-bar.
#  Fitted y-hat = b0 + b1 x.  Residual u-hat = y - y-hat.
#    u-hat > 0: UNDER-predicted (line too low).  u-hat < 0: OVER-predicted.
#  ALWAYS: residuals sum to 0; sum(x * u-hat) = 0; the line passes through the
#    point of means (x-bar, y-bar): plug in the means -> y-bar.
#  NOT always: sum(y * u-hat) = 0; every residual is 0.
#  SST = SSE + SSR.  R2 = SSE / SST = 1 - SSR / SST, between 0 and 1;
#    R2 = 1 only when every point is on the line.  SST = (n - 1) * var(y).
#  A low R2 is normal and doesn't make the slope wrong. Units never change R2.
# CONCEPT QUESTIONS -- his real questions with the right answer, then a few rules
#  Q: "In Y = beta0 + beta1X + U, beta0 is the..."  [Exam I Q4]
#     -> intercept parameter
#  Q: "Four lines through the same data. Sum of residuals / sum of |residuals| /
#     sum of squared residuals: A 0, 3.80, 3.30 * B 0, 3.20, 2.40 * C -0.50, 3.30,
#     2.55 * D 1.00, 3.00, 3.00. Which is the OLS line?"  [Exam I Q11]
#     -> Line B
#  Q: "Observation i has fitted value y-hat = 12 and residual u-hat = -3. Which
#     is correct?"  [Exam I Q6]
#     -> y = 9, and OLS over-predicted it
#  Q: "Fitted y-hat = 8.57, actual y = 12 (residual +3.43)"
#     -> Under-predicted
#  Q: "Every observation lies exactly on the OLS line (and the y's aren't all
#     equal). Then..."  [Exam I Q9]
#     -> SSR = 0 and R2 = 1
#  Q: "House price on square footage has R2 = 0.62. Which is correct?"  [Exam I
#     Q10]
#     -> 62% of the sample variation in price is explained by square footage.
#  Q: "After OLS with an intercept, which always hold? Select all."  [Quiz 10 Q4]
#     -> The residuals average 0. | The line passes through the point of means. |
#        Each Xj has zero sample covariance with the residuals.   (select all)
#  Q: "In Y = beta0 + beta1 X + U, the dependent variable / U is..."
#     -> Y (left side) is dependent. U = everything else that affects Y (the error
#        term).

# --- RECIPE: OLS from short lists (numbers given) --------------------------
# Q: "x = (2, 4, 5, 8, 10) and y = (8, 9, 3, 4, 5). Find the OLS slope"
#    "find the OLS intercept"   "residual of the third observation"
#    "fit the OLS line and predict y at x = 6"
x <- c(2, 4, 5, 8, 10)
y <- c(8, 9, 3, 4, 5)
reg <- lm(y ~ x)
reg$coefficients           # intercept 8.53, slope -0.47 (= cov(x, y) / var(x))
predict(reg, data.frame(x = 6))   # y-hat at x = 6: 5.71
x <- c(2, 3, 4, 5, 8)
y <- c(12, 11, 3, 7, 9)
reg <- lm(y ~ x)
reg$residuals[3]           # residual of observation 3: -5.57 (actual - fitted)
reg$fitted.values[3]       # its fitted value: 8.57

# --- RECIPE: slope and intercept from summary numbers ----------------------
# Q: "S_xy = 6 and S_x^2 = 3. Find the OLS slope"
#    "y-bar = 10.5, x-bar = 3, slope 2. Find the OLS intercept"
#    "When x increases by 7, y increases by 39. Find the slope"
6 / 3                      # b1-hat = S_xy / S_x^2 = 2
10.5 - 2 * 3               # b0-hat = y-bar - b1-hat * x-bar = 4.5
39 / 7                     # slope = change in y / change in x = 5.57

# --- RECIPE: OLS facts that always hold ------------------------------------
# Q: "b0 = 4, b1 = 1.2 and x-bar = 10. Sample mean of y?"
#    "sample means of the independent variables are ... What is y-bar?"
#    "Four of the five residuals are ... Find the fifth"   "Compute sum x * u-hat"
4 + 1.2 * 10               # y-bar = b0 + b1 * x-bar = 16
7.9 + 1.1 * 10.4 - 0.4 * 13.3    # with two x's: 14.02
-sum(c(-0.3, -2.4, -1.8, -2.5))  # missing residual = minus the sum of the rest: 7
# sum(x * residuals) = 0 always

# --- RECIPE: SST, SSE, SSR, R2 ---------------------------------------------
# Q: "n = 25 and the sample variance of y is 22. Find SST"
#    "SSE = 122 and R2 = 0.22. Find SSR"   "what percent of the variation"
n <- 25; vary <- 22
(n - 1) * vary             # SST = 528
SSE <- 122; R2 <- 0.22
SST <- SSE / R2            # because R2 = SSE / SST
c(SST = SST, SSR = SST - SSE)   # 554.55, SSR = 432.55

# --- RECIPE: WITH DATA -- slope, R2, residual, SSR, SST, point of means ----
# Q: "Data: wage1. Regress wage on tenure. What is the slope?"
#    "What percent of the variation in wage does tenure explain?"
#    "What is the OLS residual of the worker in row 12?"
data("wage1")
reg <- lm(wage ~ tenure, data = wage1)
reg$coefficients                       # slope 0.18
summary(reg)$r.squared * 100           # % explained: 12.03
reg$residuals[2]                       # row 2 residual: -2.11
reg$residuals[12]                      # row 12 residual: 3.14
# Q: "What is the sum of squared residuals for wage on educ?"  "R2 = 1 - SSR / SST"
reg <- lm(wage ~ educ, data = wage1)
SSR <- sum(reg$residuals^2)
SST <- sum((wage1$wage - mean(wage1$wage))^2)
c(SSR = SSR, SST = SST, R2 = 1 - SSR / SST)   # 5980.68, 7160.41, R2 = 0.16
summary(reg)$r.squared                        # check: the same 0.16
# Q: "predicted colGPA at ACT = mean(gpa1$ACT) and hsGPA = mean(gpa1$hsGPA)"
data("gpa1")
reg <- lm(colGPA ~ ACT + hsGPA, data = gpa1)
predict(reg, data.frame(ACT = mean(gpa1$ACT), hsGPA = mean(gpa1$hsGPA)))   # 3.06
mean(gpa1$colGPA)                      # the same 3.06: the line passes through the means


# ==========================================================================
#  CHAPTER 4 -- PREDICTIONS AND CHANGES: LOGS, PERCENTS, UNITS
#  SEARCH WORDS: predicted value, predicted wage, predicted salary,
#                predicted y, how much does, about what percent, log,
#                log-level, log-log, level-log, elasticity, exp(, in dollars,
#                what does the, measured as a decimal, measured in percent,
#                instead of thousands, rescal, rises by, falls by
# ==========================================================================
# WATCH OUT
#  log-log: %dy = b * %dx.   NO x 100   (slope 0.31 -> 0.31%, not 31%)
#  log-level: %dy = 100 * b * dx.   YES x 100.   level-log: dy = (b / 100) * %dx
#  Plug each change in WITH its sign. y-hat = 8 + 2.2 x1 - 0.5 x2, x1 up 3,
#    x2 up 4 -> 2.2*3 + (-0.5)*4 = 4.6.  A FALL is a negative change.
#  exp() only when the LEFT side is log(y). Predicted wage in DOLLARS needs exp().
#  predict() with log(x) inside the formula: give it the RAW x (sales = 5000);
#    R takes the log itself.
#  Use unrounded coefficients: b <- reg$coefficients, then b[2], b[3] ...
# RULES
#  Each slope = the change in y-hat when that x rises by 1, holding the OTHER x's
#    fixed (ceteris paribus).
#  Change: dy-hat = b1 dx1 + b2 dx2 (the "giraffe"); an x held fixed has dx = 0.
#  Logs -- find where they are:
#    level-level  y on x            x +1  -> y +b1
#    log-level    log(y) on x       x +1  -> y +100 * b1 %
#    level-log    y on log(x)       x +1% -> y +b1 / 100
#    log-log      log(y) on log(x)  x +1% -> y +b1 %      (ELASTICITY)
#  Units: y times c -> b0 and b1 both times c. x times c -> b1 divided by c.
#    percent -> decimal is x / 100, so the slope is TIMES 100.
#    decimal -> percent is x * 100, so the slope is DIVIDED by 100.
#  Rescaling a LOGGED variable never changes the slopes. R2 never changes.
# CONCEPT QUESTIONS -- his real questions with the right answer, then a few rules
#  Q: "log(salary)-hat = 4.6 + 0.31*log(sales). The 0.31 means..."  [Exam II Q3]
#     -> 1% more sales -> about 0.31% more predicted salary
#  Q: "price-hat = 40 + 15*log(sqrft), price in $1000s. The 15 means..."  [Exam
#     II Q2]
#     -> 1% more square feet -> about +0.15 thousand dollars
#  Q: "(c) In a log-log model, the slope is called..."
#     -> an elasticity
#  Q: "colGPA-hat = 1.29 + 0.0094*ACT + 0.453*hsGPA. The 0.453 means..."  [Exam
#     II Q6]
#     -> 1 more point of hsGPA -> +0.453 predicted colGPA, holding ACT fixed
#  Q: "In wage = b0 + b1 educ + b2 exper, what does b1 measure?"
#     -> The change in predicted wage from 1 more year of educ, HOLDING exper
#        FIXED.
#  Q: "What does the 8 mean in score-hat = 50 + 8 log(income)?"
#     -> level-log: 1% more income -> about 8/100 = 0.08 more points.

# --- RECIPE: change in y-hat, and % changes (numbers given) ----------------
# Q: "If x1 rises by 3 and x2 rises by 4, by how much does y-hat change?"
#    "By about what percent does predicted y change when x rises by 3?"
#    "log-log ... x rises by 12%"   "a 1% rise in ..."   "falls by 3"
b1 <- 2.2; b2 <- -0.5      # slopes from the question (keep the signs)
dx1 <- 3; dx2 <- 4         # changes (held fixed = 0; a FALL is negative)
b1 * dx1 + b2 * dx2        # level y: 4.6
b1 <- 0.045; b2 <- -0.031; dx1 <- 1; dx2 <- 4
100 * (b1 * dx1 + b2 * dx2)   # log(y) on the left: -7.9 %
100 * 0.081 * 3            # log-level, x up 3: 24.3 %
0.95 * 12                  # log-log, x up 12%: 11.4 %
(20 / 100) * 10            # level-log, salary-hat = 50 + 20 log(sales), sales up 10%: +2
0.31 * 10                  # log-log, 0.31 log(sales), sales up 10%: 3.1 %

# --- RECIPE: predicted value from given coefficients -----------------------
# Q: "Find the predicted value y-hat at x1 = 14 and x2 = 20"
8 + 3.8 * 14 + 1.4 * 20    # 89.2
exp(0.284 + 0.092 * 16 + 0.0041 * 4 + 0.022 * 2)   # log(y) model -> dollars: 6.15
                                                   # (6.16 with unrounded b's)

# --- RECIPE: units (rescaling) ---------------------------------------------
# Q: "If roe were measured as a decimal instead (0.15 means 15%), what would
#    the slope be?"   "unemployment rate measured as a decimal has slope 124. If
#    it were measured in percent instead"   "salary in dollars instead of thousands"
15.04 * 100                # percent -> decimal: slope TIMES 100 = 1504
124 / 100                  # decimal -> percent: slope DIVIDED by 100 = 1.24
data("ceosal1")
lm(salary ~ sales, data = ceosal1)$coefficients[2] * 1000   # y times 1000: 15.47

# --- RECIPE: WITH DATA -- predictions and % changes ------------------------
# Q: "Regress log(wage) on educ, exper and numdep ... What is the predicted
#    hourly wage, in dollars, of a worker with educ = 8, exper = 3, numdep = 3?"
#    "Use the unrounded coefficients from R"
data("wage1")
reg <- lm(log(wage) ~ educ + exper + numdep, data = wage1)
exp(predict(reg, data.frame(educ = 8, exper = 3, numdep = 3)))   # 2.85
# Q: "By about what percent does predicted wage change when education rises by
#    3 years and experience rises by 6 years, holding numdep fixed?"
b <- reg$coefficients      # b[2] educ, b[3] exper, b[4] numdep
100 * (b[2] * 3 + b[3] * 6)            # 36.15 %
# Q: "Regress wage on educ, exper and tenure. Predicted hourly wage of a worker
#    with 14 years of education, 10 of experience and 5 of tenure?" (plain y: NO
#    exp)   "by how much does the predicted wage change when tenure rises by 3"
reg <- lm(wage ~ educ + exper + tenure, data = wage1)
predict(reg, data.frame(educ = 14, exper = 10, tenure = 5))      # 6.58
reg$coefficients[4] * 3                                          # 0.51
# Q: "Regress colGPA on ACT and hsGPA. Predicted college GPA of a student with
#    ACT 22 and hsGPA 3.8?"
data("gpa1")
reg <- lm(colGPA ~ ACT + hsGPA, data = gpa1)
predict(reg, data.frame(ACT = 22, hsGPA = 3.8))                  # 3.22
# Q: "Regress log(salary) on log(sales). By about what percent does predicted
#    salary change when sales rise by 23%?"
data("ceosal1")
reg <- lm(log(salary) ~ log(sales), data = ceosal1)
reg$coefficients[2] * 23               # log-log: 5.90 %
# Q: "Regress log(salary) on log(sales) and roe. Predicted salary of a CEO whose
#    firm has sales of 5,000 ($5 billion) and an roe of 15?"
#    "% change when return on equity rises by 10 points, holding sales fixed"
reg <- lm(log(salary) ~ log(sales) + roe, data = ceosal1)
exp(predict(reg, data.frame(sales = 5000, roe = 15)))   # 1067.66 ($1000s)
                                       # RAW sales = 5000 -- R takes the log
100 * reg$coefficients[3] * 10         # roe +10: 17.87 %


# ==========================================================================
#  CHAPTER 5 -- ASSUMPTIONS AND BIAS: MLR1-6, OMITTED VARIABLE BIAS
#  SEARCH WORDS: unbiased, biased, bias, assumption, MLR, SLR,
#                perfect collinearity, collinear, endogenous, exogenous,
#                zero conditional mean, E[U, omitted, omit, left out,
#                leaves out, leaving out, upward, downward, overstate,
#                understate, delta, (3.23), 3.23, Table 3.2,
#                simple-regression slope, multiple-regression slope,
#                1000 samples, many samples
# ==========================================================================
# WATCH OUT
#  Bias needs BOTH legs: the left-out x2 (1) affects y AND (2) moves with x1.
#  Signs in (3.23): b1-hat = b1-tilde - b2-hat * delta1. Plug in with signs.
# RULES
#  MLR.1 linear in parameters | MLR.2 random sample | MLR.3 no PERFECT collinearity
#  MLR.4 E[U | x's] = 0 (zero conditional mean) | MLR.5 Var(U | x's) = sigma^2
#  (homoskedasticity) | MLR.6 U normal. (SLR.1-SLR.5: the same for one x.)
#  MLR.1-4 -> UNBIASED (Thm 2.1 / 3.1): over many samples b-hat AVERAGES to beta.
#    NOT: every sample hits beta. NOT: zero variance.
#  MLR.1-5 -> the variance formulas (CHAPTER 6). MLR.1-6 -> the tests (CHAPTER 7).
#  MLR.3 BREAKS: a total next to its parts (total = online + store); one variable
#    in two units (sq ft and sq m); fewer observations than coefficients.
#    R then prints NA for one coefficient.
#  MLR.3 FINE: x's correlated but not perfectly (study and sleep hours).
#  MLR.4 FAILS (x is ENDOGENOUS, OLS biased): something in U affects y AND moves
#    with x -- ability/educ, family income/class size, land quality/fertilizer.
#  SLR.3: the x's can't all be the same value.
#  A "wrong sign" (lunch program lowers scores) usually means a confounder.
#  OMITTED-VARIABLE BIAS -- (3.23): b1-tilde (simple, x2 left out) =
#    b1-hat (multiple) + b2-hat * delta1, with delta1 = slope from regressing
#    x2 (left out) on x1 (kept).   Bias = beta2 * delta1.
#    Table 3.2: (+)(+) UP   (-)(-) UP   (+)(-) DOWN   (-)(+) DOWN
#    UP = overstates. DOWN = understates (more negative).
#  No bias if beta2 = 0 OR x1 and x2 are uncorrelated. Big n / high R2 don't fix it.
#  Stories: wage~educ, ability out (+)(+) UP | price~bedrooms, sqft out (+)(+) UP |
#    scores~class size, income out (+)(-) DOWN | wage~educ, exper out (+)(-) DOWN
#  His demo: estimates from 1000 samples center on the truth; something in U
#    that moves with x shifts the whole cloud (bias).
# CONCEPT QUESTIONS -- his real questions with the right answer, then a few rules
#  Q: "Under MLR.1-4, E[beta1-hat] = beta1. That means..."  [Exam II Q4]
#     -> Over many samples, the estimates average out to beta1.
#  Q: "In yield = beta0 + beta1fertilizer + U, land quality is in U, and farmers
#     put more fertilizer on better land. Then..."  [Exam I Q5]
#     -> the zero conditional mean assumption fails: the average of U changes with
#        fertilizer
#  Q: "E[U | X] = 0 says..."
#     -> The average of the other factors in U is the same whatever X is.
#  Q: "score = beta0 + beta1classsize + U. Family income is in U, raises scores,
#     and is correlated with class size. Which is correct?"  [Exam II Q8]
#     -> MLR.4 fails, so class size is endogenous.
#  Q: "score = beta0 + beta1hours + U, ability in U. Abler students study more
#     (not perfectly). Which is correct?"  [PS 13 Q22]
#     -> MLR.4 fails: ability is in U and moves with hours.
#  Q: "Which regression violates MLR.3, so OLS can't estimate it?"  [Exam II Q7]
#     -> savings on food, nonfood and total spending, where total = food + nonfood
#  Q: "Which violate MLR.3? Select all."  [Quiz 10 Q6]
#     -> profit on online, store and total sales (total = online + store) | 3
#        independent variables on 3 observations | price on size in square feet and
#        in square meters   (select all)
#  Q: "A left-out x2 raises y (beta2 > 0) and is positively correlated with x1.
#     The simple slope on x1 is..."  [Quiz 10 Q10]
#     -> biased upward
#  Q: "Test scores on class size, leaving out family income. Income raises
#     scores; richer districts have smaller classes. The simple slope is..."  [Quiz
#     10 Q11]
#     -> biased downward (more negative than the true effect)
#  Q: "House price on bedrooms, leaving out square footage. Bigger houses sell
#     for more; houses with more bedrooms are bigger. The bedrooms slope is most
#     likely..."  [Exam II Q9]
#     -> biased upward
#  Q: "Left-out x2: beta2 > 0 and delta1 > 0"
#     -> Biased up
#  Q: "Left-out x2: beta2 > 0 and delta1 < 0"
#     -> Biased down
#  Q: "When is there no omitted-variable bias?"
#     -> When beta2 = 0 or the two x's are uncorrelated
#  Q: "R reports NA for a coefficient (vote1: totexpend = expendA + expendB)"
#     -> Perfect collinearity (MLR3 broken): R dropped that variable.
#  Q: "Why not just add every variable we can find?"
#     -> Extra x's can make the estimates noisier (bigger variance) and can even
#        break MLR3.
#  Q: "Simple cigs slope -0.51 vs -0.46 holding faminc fixed: which reading?"
#     -> -0.46 = the effect of smoking holding income fixed; the other -0.05 is
#        income riding along (the bias).
#  Q: "1000 samples, OLS unbiased: which is correct?"
#     -> The 1000 estimates AVERAGE to beta1. Not every one equals beta1.

# --- RECIPE: omitted-variable bias (numbers given) -------------------------
# Q: "The simple regression gives b1-tilde = 1.72. The multiple regression gives
#    b2-hat = 0.59, and the slope from regressing X2 on X1 is delta1 = 0.43.
#    Find the multiple-regression slope b1-hat"
bt1 <- 1.72; b2 <- 0.59; d1 <- 0.43
bt1 - b2 * d1              # b1-hat = 1.47
-0.92 - (-1.32) * (-0.34)  # with negatives: b1-hat = -1.37
# Q: "Find the simple-regression slope b1-tilde" (b1-hat = 0.5, b2-hat = 1.2,
#    delta1 = 0.3)
0.5 + 1.2 * 0.3            # b1-tilde = b1-hat + b2-hat * delta1 = 0.86
# Q: "beta2 = 6.61 ... delta1 = 0.52. What is the bias of the simple-regression
#    slope?"   "beta2 = 4.2, delta1 = 0.6. Bias if ability is omitted?"
6.61 * 0.52                # bias = beta2 * delta1 = 3.44 (positive -> UP)
4.2 * 0.6                  # 2.52

# --- RECIPE: WITH DATA -- the bias piece b2-hat * delta1 -------------------
# Q: "The simple regression of wage on educ leaves out IQ. Run
#    lm(wage ~ educ + IQ) and lm(IQ ~ educ). Compute b2-hat * delta1"
data("wage2")
reg <- lm(wage ~ educ + IQ, data = wage2)          # multiple regression
d1 <- lm(IQ ~ educ, data = wage2)$coefficients[2] # left-out x on the kept x
reg$coefficients[3] * d1                          # 18.16 (positive -> UP)
data("hprice1")
reg <- lm(price ~ bdrms + sqrft, data = hprice1)
reg$coefficients[3] * lm(sqrft ~ bdrms, data = hprice1)$coefficients[2]   # 46.83
# Q: "wage1: lm(wage ~ educ + exper) and lm(exper ~ educ). Compute b2-hat *
#    delta1. Which way does leaving out exper push the educ slope?"
data("wage1")
reg <- lm(wage ~ educ + exper, data = wage1)
reg$coefficients[3] * lm(exper ~ educ, data = wage1)$coefficients[2]   # -0.10 -> DOWN
# Q: "bwght: slope on cigs alone? Holding faminc fixed? Compute b2-hat * delta1"
data("bwght")
lm(bwght ~ cigs, data = bwght)$coefficients[2]     # simple: -0.51
reg <- lm(bwght ~ cigs + faminc, data = bwght)
reg$coefficients[2]                                # holding faminc fixed: -0.46
reg$coefficients[3] * lm(faminc ~ cigs, data = bwght)$coefficients[2]   # -0.05
                                                   # = simple minus multiple


# ==========================================================================
#  CHAPTER 6 -- STANDARD ERRORS: se, SIGMA-HAT, DEGREES OF FREEDOM
#  SEARCH WORDS: standard error, se(, sd(b, sd(beta, Var(b, Var(beta,
#                variance of the, sigma-hat, sigma hat, SST_j, SSTj, SST_X,
#                SSTx, Rj2, R_j, degrees of freedom, df, times as large, BLUE,
#                Gauss-Markov, best linear, smaller variance,
#                Residual standard error
# ==========================================================================
# WATCH OUT
#  k times the data -> sd / sqrt(k):  9x the data -> divide by 3, not by 9.
#  The SD of X given -> square it: SST_X = (n - 1) * S_X^2.
#  The Rj2 regression has NO y in it: x_j on the OTHER x's.
# RULES
#  SLR: Var(b1-hat) = sigma^2 / SST_X, sd = sigma / sqrt(SST_X), SST_X = (n-1) S_X^2
#    = sum((x - mean(x))^2)
#  MLR: Var(bj-hat) = sigma^2 / (SST_j (1 - Rj2))
#  BIGGER when: sigma^2 is bigger | SST_j is smaller (small n, x bunched) | Rj2 near 1
#  NO effect: the size of the true beta, the intercept.
#  n times k -> sd divided by sqrt(k).  (His demo: 4x the data -> half the spread;
#    double sigma -> double the spread.)
#  df = n - K - 1 (K = number of x's).  sigma-hat = sqrt(SSR / df) = R's
#    "Residual standard error".  E[sigma-hat^2] = sigma^2 (Thm 3.3).
#  se = sigma-hat / sqrt(SST_j (1 - Rj2)). The sd uses the TRUE sigma; the se uses
#    sigma-hat (it's our estimate of the sd).
#  Rj2 = R2 from regressing x_j on the OTHER x's.
#  Gauss-Markov: under MLR.1-5 OLS is BLUE. "Best" = smallest variance among
#    all linear unbiased estimators.
# CONCEPT QUESTIONS -- his real questions with the right answer, then a few rules
#  Q: "Holding everything else fixed, which make Var(betaj-hat) larger? Select
#     all."  [Exam II Q5]
#     -> Xj more related to the other x's (Rj2 near 1) | Less variation in Xj
#        (smaller SSTj) | A larger error variance sigma^2   (select all)
#  Q: "sigma^2 rises. Var(b1-hat)..."
#     -> goes up
#  Q: "n grows (SST_X grows). Var(b1-hat)..."
#     -> goes down
#  Q: "X barely varies. Var(b1-hat)..."
#     -> goes up
#  Q: "Gauss-Markov says OLS is BLUE. "Best" means..."  [Exam II Q10]
#     -> OLS has the smallest variance among all linear unbiased estimators.
#  Q: "log(wage) on educ, exper, tenure. You want se of the tenure coefficient.
#     Which regression gives Rj2?"  [Exam II Q11]
#     -> tenure on educ and exper
#  Q: "Why prefer an unbiased estimator with a smaller variance?"
#     -> Its estimates land closer to beta from sample to sample, so one estimate
#        is more reliable.
#  Q: "Degrees of freedom?"
#     -> df = n - K - 1 (K = number of x's).

# --- RECIPE: sd / se of a slope in simple regression -----------------------
# Q: "A simple regression on n = 15 observations has sigma-hat = 6.8, and the
#    sample standard deviation of X is 0.6. Find se(b1-hat)"
n <- 15; sighat <- 6.8; sdX <- 0.6
SSTx <- (n - 1) * sdX^2    # square the SD
sighat / sqrt(SSTx)        # 3.03
# Q: "uses the five values x = (2, 4, 5, 8, 10) and has sigma-hat = 3.1"
x <- c(2, 4, 5, 8, 10)
3.1 / sqrt(sum((x - mean(x))^2))   # SST_x from the list: 0.49
# Q: "If the sample were 9 times as large ... what would sd(b1-hat) be?"
#    "4 times as large"   "how many times as large to bring 0.84 down to 0.28?"
6.77 / sqrt(9)             # 2.26  (divide by sqrt(9) = 3)
0.84 / sqrt(4)             # 0.42
(0.84 / 0.28)^2            # 9 times as large

# --- RECIPE: sigma-hat, df, se by hand (numbers given) ---------------------
# Q: "K = 2 independent variables, n = 50 observations, SSR = 3,565. Find the
#    standard error of the regression, sigma-hat"   "K = 3, n = 181: df?"
n <- 50; K <- 2; SSR <- 3565
df <- n - K - 1
c(df = df, sighat = sqrt(SSR / df))    # 47, 8.71
181 - 3 - 1                            # df = 177
# Q: "sigma-hat = 35.2, SST_j = 185, Rj2 = 0.43. Find se(bj-hat)"
35.2 / sqrt(185 * (1 - 0.43))          # 3.43

# --- RECIPE: WITH DATA -- df, sigma-hat, Rj2, se by hand -------------------
# Q: "How many degrees of freedom does this regression have?"
#    "Compute the standard error of the regression, sigma-hat = sqrt(SSR/(n-K-1))"
#    "find Rj2, the R2 that enters se(bj-hat)"   "standard error by hand"
data("wage2")
reg <- lm(wage ~ educ + exper + IQ, data = wage2)
reg$df.residual                                   # df = n - K - 1 = 931
summary(reg)$sigma                                # sigma-hat = 370.76
SSTj <- sum((wage2$educ - mean(wage2$educ))^2)    # total variation in educ
Rj2 <- summary(lm(educ ~ exper + IQ, data = wage2))$r.squared   # educ on the OTHER x's
Rj2                                               # 0.39
summary(reg)$sigma / sqrt(SSTj * (1 - Rj2))       # se(educ) by hand: 7.06
summary(reg)$coefficients[2, 2]                   # check: the same 7.06
# Q: "gpa1: lm(colGPA ~ hsGPA + ACT). With Xj = ACT find sigma-hat, Rj2 and
#    se(bj-hat) to four decimals; check it against s[3, 2]"
data("gpa1")
reg <- lm(colGPA ~ hsGPA + ACT, data = gpa1)
SSTj <- sum((gpa1$ACT - mean(gpa1$ACT))^2)
Rj2 <- summary(lm(ACT ~ hsGPA, data = gpa1))$r.squared          # 0.12
c(sighat = summary(reg)$sigma, Rj2 = Rj2,
  se = summary(reg)$sigma / sqrt(SSTj * (1 - Rj2)))             # 0.34, 0.12, 0.0108
# Q: "wage1, log(wage) on educ, exper, tenure: Rj2 for tenure"
data("wage1")
summary(lm(tenure ~ educ + exper, data = wage1))$r.squared      # 0.26
# Q: "ceosal1: reg <- lm(salary ~ roe). Compute the standard error by hand from
#    sigma-hat and SST_x"
data("ceosal1")
reg <- lm(salary ~ roe, data = ceosal1)
summary(reg)$sigma / sqrt(sum((ceosal1$roe - mean(ceosal1$roe))^2))   # 11.12


# ==========================================================================
#  CHAPTER 7 -- T-STATISTICS AND T-TESTS
#  SEARCH WORDS: t-statistic, t statistic, t-stat, t stat, t value, t-test,
#                hypothes, test whether, H0, H1, null, alternative, reject,
#                critical value, significance level, significant, alpha,
#                one-sided, two-sided, Type I, t distribution, normality,
#                simulation, reduce
# ==========================================================================
# WATCH OUT
#  One-sided test: CHECK THE SIDE FIRST. A big t on the wrong side never rejects.
#  H1: beta < a -> c is NEGATIVE: qt(alpha, df).
#  The "t value" column tests beta = 0 ONLY. For beta = 1: (b - 1) / se.
#  WITH DATA OR GIVEN NUMBERS: use the TEMPLATE list at the top of the file.
#  Keep the unrounded b and se for (b - a) / se -- rounding first can flip it.
# RULES
#  t = estimate / se = how many standard errors b-hat is from 0.
#  WHY t, NOT NORMAL: (b - beta) / sd would be normal (Thm 4.1, needs MLR.6), but
#    we only have the se, which uses sigma-hat -- an ESTIMATE that changes sample
#    to sample. That makes fatter tails: a t with df = n - K - 1 (Thm 4.2).
#  AS n GROWS: b-hat bunches tighter around beta; t keeps its width and looks
#    more and more like the normal N(0,1).
#  H0 is always beta = a (usually 0). H1 comes from the question's words:
#    "raise / increase / positive / more than"  -> H1: beta > a
#    "reduce / lower / hurt / less than"        -> H1: beta < a
#    "affect / any effect / differ / is it a"   -> H1: beta != a
#  alpha = P(reject H0 when H0 is true) = the Type I error rate.
#  WHICH c:  H1: beta > a  -> reject if t > c,    c = qt(1 - alpha, df)
#            H1: beta < a  -> reject if t < c,    c = qt(alpha, df)  (negative)
#            H1: beta != a -> reject if |t| > c,  c = qt(1 - alpha/2, df)
#    5%: qt(0.95, df) / qt(0.05, df) / qt(0.975, df)
#    1%: qt(0.99, df) / qt(0.01, df) / qt(0.995, df)
#  The two-sided c is bigger (alpha split into two tails).
#  Reject at 1% -> also reject at 5%. Rejecting at 5% says nothing about 1%.
#  Fail to reject is NOT "H0 is true" -- just not enough evidence against it.
#  "Statistically significant at the 1% level" = reject H0 at alpha = 0.01.
#  STEPS: 1) H1 from the words  2) t  3) c  4) compare, then say it in words.
#  His demos: when H0 is true, t piles up near 0 and a 5% test rejects about 5%
#    of the time; under an alternative t drifts away from 0, more as n grows.
#    A one-sided test (beta > 0) never catches a slope going the other way.
# CONCEPT QUESTIONS -- his real questions with the right answer, then a few rules
#  Q: "(betaj-hat - betaj)/sd is N(0,1), but (betaj-hat - betaj)/se has a t
#     distribution. Why?"  [PS 13 Q1]
#     -> The se replaces the unknown sigma with sigma-hat, which varies from sample
#        to sample.
#  Q: "In the Day 22 simulation, what happened as n grew?"  [PS 13 Q2]
#     -> beta-hat concentrated around the true beta1, while t kept its width and
#        looked more and more like N(0,1).
#  Q: "What null hypothesis does R's t value column test?"
#     -> beta = 0
#  Q: "What does alpha = 0.05 mean?"  [PS 13 Q10]
#     -> If H0 is true, there's a 5% chance the test rejects it.
#  Q: "Does job training reduce the scrap rate? H1 for the training coefficient:"
#     [PS 14 Q1]
#     -> beta1 < 0
#  Q: "H1: beta > 0 at 5%, c = 1.71, and t = 1.52. Conclusion?"  [PS 13 Q7]
#     -> Fail to reject, because t < c.
#  Q: "H1: beta < 0 at 5%, c = -1.70. One researcher gets t = -2.10, another t =
#     -1.20."  [PS 13 Q9]
#     -> Reject for -2.10; fail to reject for -1.20.
#  Q: "H1: beta > 0, c = 1.68, t = -3.0"
#     -> Fail to reject H0
#  Q: "You reject H0 in favor of beta > 0 at 1%. With the same t and df, at
#     5%..."  [PS 14 Q11]
#     -> you also reject: the 5% critical value is smaller
#  Q: "Two-sided 5% c = 2.02 (df = 40). Bigger or smaller than one-sided 1.68?"
#     -> Bigger: only 2.5% in each tail, so it sits farther out
#  Q: "df = 60: c = -1.67 against beta < 0 and 2.00 against beta != 0. t =
#     -1.80."  [PS 14 Q8]
#     -> Reject against beta < 0, fail to reject against beta != 0.
#  Q: "df = 40: c = 1.68 against beta > 0 and 2.02 against beta != 0. t = -2.50."
#     [PS 14 Q9]
#     -> Fail against beta > 0, reject against beta != 0.
#  Q: "df = 100: two-sided c = 1.98 (5%) and 2.63 (1%). t = 2.30."  [PS 14 Q10]
#     -> Significant at 5% but not at 1%.
#  Q: "A classmate tests H0: beta = 1 by comparing |t value| from summary() with
#     c. What's wrong?"  [PS 14 Q12]
#     -> The t value is beta-hat/se, which tests beta = 0. For beta = 1 they need
#        (beta-hat - 1)/se.
#  Q: "You fail to reject H0: beta = 0 against beta != 0 at 5%. That means..."
#     [PS 14 Q13]
#     -> The data don't give strong enough evidence that beta != 0; beta could
#        still differ from 0.
#  Q: "Does X raise / reduce / affect Y? What is H1?"
#     -> raise -> beta > 0. reduce -> beta < 0. affect / any effect -> beta != 0.
#  Q: "t = __ and c = __: conclusion?"
#     -> One-sided: right side only (t > c) or left only (t < c). Two-sided: |t| >
#        c. Then say it in words.

# --- RECIPE: the t-statistic (numbers given) -------------------------------
# Q: "b-hat = 0.54 with se = 0.05. Find t"   "Compute the t-statistic for
#    H0: beta = 0"   "b-hat = 2.5, se = 0.19. t for H0: beta = 2"
b <- 2.5; se <- 0.19; a <- 2   # a = the number in H0 (0 unless it says otherwise)
t <- (b - a) / se
t                          # 2.63
-1.53 / 1.02               # H0: beta = 0 -> t = estimate / se = -1.5

# --- RECIPE: critical values -----------------------------------------------
# Q: "critical value for H1: beta > 0 at the 5% level, df = 14"
#    "H1: beta < 0 ... df = 26"   "two-sided 5% critical value, df = 16"
qt(0.95, df = 14)          # H1: beta > a, 5%:  1.76  -> reject if t > c
qt(0.05, df = 26)          # H1: beta < a, 5%: -1.71  -> reject if t < c
qt(0.975, df = 16)         # H1: beta != a, 5%: 2.12  -> reject if |t| > c
qt(0.995, df = 18)         # two-sided 1%:      2.88

# --- RECIPE: the decision ---------------------------------------------------
# Q: "H1: beta > 0 at 5%, c = 1.71, t = 1.52. Conclusion?"
#    "c = -1.67 against beta < 0 and 2.00 against beta != 0. t = -1.80"
t <- 1.52; c <- 1.71
t > c                      # FALSE -> fail to reject   (H1: beta > a)
t <- -1.80
t < -1.67                  # TRUE  -> reject against beta < 0
abs(t) > 2.00              # FALSE -> fail to reject against beta != 0

# --- RECIPE: WITH DATA -- t, c, decision (his Examples 4.1-4.5) -----------
# Q: "Regress log(wage) on educ, exper and tenure. Test whether experience has
#    a positive effect at the 5% level"   "t-statistic for tenure"
data("wage1")
reg <- lm(log(wage) ~ educ + exper + tenure, data = wage1)
s <- summary(reg)$coefficients
s                          # rows: 1 intercept, then the x's in formula order
                           # cols: 1 Estimate, 2 Std. Error, 3 t value, 4 p (CHAPTER 8)
s[3, 3]                    # exper t = 2.39
qt(0.95, df = reg$df.residual)   # c = 1.65 -> 2.39 > 1.65: reject
qt(0.99, df = reg$df.residual)   # 1% c = 2.33 -> reject at 1% too
s[4, 3]                    # tenure t = 7.13
# Q: "Do larger schools do worse? (meap93: math10 on totcomp, staff, enroll)"
data("meap93")
reg <- lm(math10 ~ totcomp + staff + enroll, data = meap93)
s <- summary(reg)$coefficients
s[4, 3]                    # enroll t = -0.92
qt(0.05, df = reg$df.residual)   # c = -1.65 -> -0.92 is not below: fail to reject
# Q: "bwght: bwght on cigs and faminc. t for cigs; its 1% critical value
#    against H1: beta < 0"
data("bwght")
reg <- lm(bwght ~ cigs + faminc, data = bwght)
s <- summary(reg)$coefficients
s[2, 3]                    # cigs t = -5.06
qt(0.01, df = reg$df.residual)   # c = -2.33 -> -5.06 < -2.33: reject
# Q: "gpa1: colGPA on hsGPA, ACT, skipped. Two-sided test at 5%"
data("gpa1")
reg <- lm(colGPA ~ hsGPA + ACT + skipped, data = gpa1)
s <- summary(reg)$coefficients
s[4, 3]                    # skipped t = -3.20
qt(0.975, df = reg$df.residual)  # c = 1.98 -> |-3.20| > 1.98: reject
# Q: "sleep75: sleep on totwrk, educ, age. t for educ"
data("sleep75")
reg <- lm(sleep ~ totwrk + educ + age, data = sleep75)
summary(reg)$coefficients[3, 3]  # educ t = -1.89
# Q: "Does crime rise more than one-for-one with enrollment? H0: beta = 1"
#    (campus: log(crime) on log(enroll))
data("campus")
reg <- lm(log(crime) ~ log(enroll), data = campus)
s <- summary(reg)$coefficients
t <- (s[2, 1] - 1) / s[2, 2]     # NOT the t value column (that tests 0)
t                          # 2.46
qt(0.95, df = reg$df.residual)   # c = 1.66 -> reject
# Q: "hprice1: log(price) on log(assess). t for H0: beta1 = 1"
data("hprice1")
reg <- lm(log(price) ~ log(assess), data = hprice1)
s <- summary(reg)$coefficients
(s[2, 1] - 1) / s[2, 2]          # t = 0.22 (unrounded b and se!)
# Q: "Is the nox elasticity -1?" (hprice2, two-sided)
data("hprice2")
reg <- lm(log(price) ~ log(nox) + log(dist) + rooms + stratio, data = hprice2)
s <- summary(reg)$coefficients
(s[2, 1] - (-1)) / s[2, 2] # t = 0.40
qt(0.975, df = reg$df.residual)  # c = 1.96 -> fail to reject


# ==========================================================================
#  CHAPTER 8 -- P-VALUES AND CONFIDENCE INTERVALS
#  SEARCH WORDS: p-value, p value, Pr(>|t|), smallest significance,
#                confidence interval, confint, interval, 95%, 99%, 90%,
#                lower bound, upper bound, wider, narrower, lie in, lies in,
#                inside the interval, outside the interval, in the interval,
#                both intervals, neither interval
# ==========================================================================
# -------------------------------------------------------------------------
# IS a IN THE CONFIDENCE INTERVAL? REJECT OR NOT? -- step by step
#   Questions like: "The 95% CI is [-0.30, 0.10]. Which conclusions about
#   two-sided tests at the 5% level are correct?"  "Does 0 lie in the 95%
#   confidence interval? In the 99% confidence interval?"
#  1. Match the CI to its test:  95% CI <-> two-sided test at 5%
#                                99% CI <-> two-sided test at 1%
#                                90% CI <-> two-sided test at 10%
#  2. a = the number after "H0: beta =" (usually 0). Several H0's? Do each one.
#  3. Is a between the lower bound and the upper bound?
#        INSIDE  -> FAIL TO REJECT H0: beta = a   (a is a believable value)
#        OUTSIDE -> REJECT H0: beta = a           (a is not believable)
#     Picture:  -0.30 [=======0=======] 0.10       0.2
#                        inside                  outside
#  4. Not sure? R checks it: lower < a & a < upper   (TRUE = inside)
-0.30 < 0 & 0 < 0.10           # TRUE  -> 0 is inside   -> fail to reject beta = 0
-0.30 < 0.2 & 0.2 < 0.10       # FALSE -> 0.2 is outside -> reject beta = 0.2
#
# P-VALUE -> REJECT? -> IS 0 IN THE CI?  (one table answers all three)
#   p-value             reject H0: beta = 0?     is 0 in the CI?
#   p < 0.01            at 1% AND at 5%          in neither (outside 95% and 99%)
#   0.01 < p < 0.05     at 5% only               NOT in the 95%, IS in the 99%
#   p > 0.05            at neither               in both
#  Example: p = 0.03 is the middle row -> reject at 5%, not at 1%;
#    0 is not in the 95% CI, but it is in the 99% CI.
#  Why: the 99% CI is WIDER (bigger c), so it can reach 0 when the 95% CI can't.
#  "Reject at 1% but not at 5%" is NEVER right: 1% is the stricter level.
#
# BUILDING THE CI FROM NUMBERS (b-hat, se, df given)
#   lower = b - c * se     upper = b + c * se
#   c = qt(0.975, df) for 95%,  qt(0.995, df) for 99%,  qt(0.95, df) for 90%.
#   Use the df in the question (df = 28 -> c = 2.05, NOT 1.96). 1.96 only if given.
1.37 - qt(0.975, 28) * 0.63    # lower = 0.08
1.37 + qt(0.975, 28) * 0.63    # upper = 2.66
# -------------------------------------------------------------------------
# WATCH OUT
#  Reject if p < alpha.
#  The Pr(>|t|) column is for beta = 0 only. For beta = a: t first, then p.
#  WITH DATA OR GIVEN NUMBERS: use the TEMPLATE list at the top of the file.
# RULES
#  p-value = the smallest alpha at which you would reject H0.
#  A small p is strong evidence against H0. p = 0.03: reject at 5%, not at 1%.
#  a = 0: read column 4, Pr(>|t|), of summary(reg)$coefficients.
#  Any other a: t = (b - a) / se, then p = 2 * (1 - pt(abs(t), df))  (two-sided).
#    One-sided: H1: beta > a -> 1 - pt(t, df);  H1: beta < a -> pt(t, df).
#  CI = b-hat +/- c * se, c = qt(1 - alpha/2, df).  R: confint(reg, level = 0.95).
#  a INSIDE the 95% CI -> fail to reject H0: beta = a (two-sided 5%). OUTSIDE -> reject.
#  One CI gives the two-sided test result for EVERY a at once.
#  A 99% CI is WIDER than a 95% CI (bigger c). More data -> narrower (smaller se).
#  p < 0.05 for H0: beta = 0  <->  0 is outside the 95% CI.
# CONCEPT QUESTIONS -- his real questions with the right answer, then a few rules
#  Q: "(a) p = 0.03 for H0: beta = 0. Reject at 5%? At 1%?"
#     -> Reject at 5%, not at 1%
#  Q: "95% CI = (0.10, 0.50). Reject H0: beta = 0 at 5%?"
#     -> Reject: 0 is outside the CI
#  Q: "Same CI (0.10, 0.50): H0: beta = 0.2?"
#     -> Fail to reject: 0.2 is inside
#  Q: "Same CI (0.10, 0.50): H0: beta = 0.6?"
#     -> Reject: 0.6 is outside
#  Q: "Why is a 99% CI wider than a 95% CI?"
#     -> Its c is bigger: qt(0.995, df) > qt(0.975, df)
#  Q: "What is a p-value?"
#     -> The smallest significance level at which you'd reject H0. Small p = strong
#        evidence against H0.

# --- RECIPE: p-value (numbers given) ---------------------------------------
# Q: "t = 2.46 with df = 95. Find the two-sided p-value"   "p-value for H0: beta = 1"
t <- 2.46; df <- 95
2 * (1 - pt(abs(t), df))   # two-sided p = 0.016
1 - pt(t, df)              # one-sided, H1: beta > a: 0.008
pt(t, df)                  # one-sided, H1: beta < a

# --- RECIPE: confidence interval (numbers given) ---------------------------
# Q: "b-hat = 0.30, se = 0.10, c = 1.96. Find the 95% confidence interval"
#    "lower bound"   "upper bound"   "reject H0: beta = 0.2?"
b <- 0.30; se <- 0.10; c <- 1.96   # use the c the question gives, else qt(0.975, df)
c(lower = b - c * se, upper = b + c * se)   # 0.10 to 0.50
# 0 outside -> reject beta = 0;  0.2 inside -> fail to reject;  0.6 outside -> reject

# --- RECIPE: WITH DATA -- p-values and CIs ---------------------------------
# Q: "What is the p-value for skipped?"  "Reject at 5%? At 1%?"
data("gpa1")
reg <- lm(colGPA ~ hsGPA + ACT + skipped, data = gpa1)
s <- summary(reg)$coefficients
s[4, 4]                    # skipped p = 0.0017 -> reject at 5% and at 1%
s[3, 4]                    # ACT p = 0.17 -> fail to reject at both
# Q: "Two-sided p-value for H0: beta = 1" (campus)
data("campus")
reg <- lm(log(crime) ~ log(enroll), data = campus)
s <- summary(reg)$coefficients
t <- (s[2, 1] - 1) / s[2, 2]
2 * (1 - pt(abs(t), df = reg$df.residual))       # 0.016 -> reject at 5%, not 1%
# Q: "95% confidence interval for the coefficient on log(nox)"
data("hprice2")
reg <- lm(log(price) ~ log(nox) + log(dist) + rooms + stratio, data = hprice2)
confint(reg, level = 0.95)                        # log(nox): -1.18 to -0.72
confint(reg, level = 0.99)                        # 99%: wider
s <- summary(reg)$coefficients                    # by hand, same answer:
s[2, 1] + c(-1, 1) * qt(0.975, df = reg$df.residual) * s[2, 2]


# ==========================================================================
#  CHAPTER 9 -- TEMPLATES FOR DATA AND NUMBERS QUESTIONS
#  SEARCH WORDS: templates for data
# ==========================================================================
# Pick the template from the TEMPLATE list at the top of the file, by what the
# question ASKS FOR. Every template is complete: change its <<< lines and run it.

# ==========================================================================
#  TEMPLATE 01 -- MEAN, SD, HOW MANY, MEAN WITHIN A GROUP, SHARE
#  Exam: "Data: hprice1. What is the sample mean house price?"
#        "Data: wage1. What is the mean hourly wage among women (female = 1)?"
#        "sample standard deviation of sqrft"   "How many workers are in wage1?"
#  Change the <<< lines. Click inside the code. Cmd + Option + T runs it all
#  (Windows: Ctrl + Alt + T). Or select the code lines and Cmd + Return.
# ==========================================================================
data("hprice1")                         # <<< dataset
x <- hprice1$price                      # <<< dataset$variable
c(mean = mean(x), sd = sd(x), variance = var(x), n = length(x))
data("wage1")                           # <<< dataset (for a group question)
y <- wage1$wage                         # <<< dataset$variable to average
g <- wage1$female == 1                  # <<< the group: dataset$variable == value
c(mean_in_group = mean(y[g]), mean_not_in_group = mean(y[!g]), share_in_group = mean(g))
# READ: mean / sd / n.  Group: mean_in_group.  "share" / mean of a 0-1 variable: share_in_group.
# THIS EXAMPLE: mean price 293.55 (sd 102.71, n 88). Women 4.59, men 7.10, share 0.48.
#   sd of sqrft instead: x <- hprice1$sqrft -> sd 577.19

# ==========================================================================
#  TEMPLATE 02 -- SLOPE, INTERCEPT, R2, % OF VARIATION, RESIDUAL, FITTED, df, SIGMA-HAT
#  Exam: "Data: wage1. Regress wage on tenure. What is the slope?"
#        "What percent of the variation in wage does tenure explain?"
#        "What is the OLS residual of the worker in row 12?"
#  Change the <<< lines. Click inside the code. Cmd + Option + T runs it all
#  (Windows: Ctrl + Alt + T). Or select the code lines and Cmd + Return.
# ==========================================================================
data("wage1")                               # <<< dataset
reg <- lm(wage ~ tenure, data = wage1)      # <<< y ~ x's, data = (log only if it says log)
r <- 12                                     # <<< "the worker in row __"
reg$coefficients                            # (Intercept) = intercept, then each x = its slope
c(R2 = summary(reg)$r.squared, percent_explained = 100 * summary(reg)$r.squared,
  residual = reg$residuals[r], fitted = reg$fitted.values[r],
  df = reg$df.residual, sigma_hat = summary(reg)$sigma, SSR = sum(reg$residuals^2),
  n = length(reg$residuals))
# READ: slope = the number under the x's name. "% of the variation" = percent_explained.
#   residual = actual - fitted (negative = OVER-predicted, positive = UNDER-predicted).
# THIS EXAMPLE: slope 0.18, percent_explained 12.03, residual (row 12) 3.14

# ==========================================================================
#  TEMPLATE 03 -- PREDICTED VALUE (plain y, or in dollars when log(y))
#  Exam: "Data: wage1. Regress log(wage) on educ, exper and tenure. What is the
#        predicted hourly wage, in dollars, of a worker with 12 years of education,
#        10 years of experience and 2 years of tenure?"
#  Change the <<< lines. Click inside the code. Cmd + Option + T runs it all
#  (Windows: Ctrl + Alt + T). Or select the code lines and Cmd + Return.
# ==========================================================================
data("wage1")                                                # <<< dataset
reg <- lm(log(wage) ~ educ + exper + tenure, data = wage1)   # <<< y ~ x's, data =
p <- predict(reg, data.frame(educ = 12, exper = 10, tenure = 2))   # <<< every x = its value
c(prediction = p, in_dollars_if_log_y = exp(p))
# READ: plain y on the left -> prediction.  log(y) on the left -> in_dollars_if_log_y.
#   log(x) in the formula: still type the RAW x (sales = 5000). R takes the log.
# THIS EXAMPLE (log(wage)): in_dollars_if_log_y = 4.37

# ==========================================================================
#  TEMPLATE 04 -- CHANGE IN PREDICTED y: "by how much" / "by about what percent"
#  Exam: "Data: wage1. Regress log(wage) on educ, exper and tenure. By about what
#        percent does predicted wage change when education rises by 1 year and
#        tenure rises by 2 years, holding experience fixed?"
#  Change the <<< lines. Click inside the code. Cmd + Option + T runs it all
#  (Windows: Ctrl + Alt + T). Or select the code lines and Cmd + Return.
# ==========================================================================
data("wage1")                                                # <<< dataset
reg <- lm(log(wage) ~ educ + exper + tenure, data = wage1)   # <<< y ~ x's, data =
dx <- c(1, 0, 2)   # <<< ONE number per x, in the formula's order: its change
                   #     (held fixed = 0, a fall = negative, log(x) = its % change)
change <- sum(reg$coefficients[-1] * dx)
c(y_plain = change, percent_if_log_y = 100 * change,
  percent_if_log_y_and_log_x = change, y_plain_and_log_x = change / 100)
# READ by where the logs are:  y ~ x            -> y_plain (units of y)
#   log(y) ~ x            -> percent_if_log_y
#   log(y) ~ log(x)       -> percent_if_log_y_and_log_x (dx = the % change, 23% -> 23)
#   y ~ log(x)            -> y_plain_and_log_x            (dx = the % change)
# THIS EXAMPLE: percent_if_log_y = 13.62

# ==========================================================================
#  TEMPLATE 05 -- t-STATISTIC, CRITICAL VALUE, REJECT?  ("test whether")
#  Exam: "Data: wage1. Regress log(wage) on educ, exper and tenure. Test whether
#        experience has a positive effect on wage at the 5% level. What is the
#        t-statistic? The critical value? Do you reject H0?"
#  Change the <<< lines. Click inside the code. Cmd + Option + T runs it all
#  (Windows: Ctrl + Alt + T). Or select the code lines and Cmd + Return.
# ==========================================================================
data("wage1")                                                # <<< dataset
reg <- lm(log(wage) ~ educ + exper + tenure, data = wage1)   # <<< y ~ x's, data =
ROW <- 3   # <<< the x it asks about: 2 = 1st x after ~, 3 = 2nd x, 4 = 3rd x
A <- 0     # <<< the number after "H0: beta =" (no number given -> 0)
s <- summary(reg)$coefficients
df <- reg$df.residual
t <- (s[ROW, 1] - A) / s[ROW, 2]
c(t = t, df = df)
c(c_H1_greater_5 = qt(0.95, df), c_H1_greater_1 = qt(0.99, df),
  c_H1_less_5 = qt(0.05, df), c_H1_less_1 = qt(0.01, df),
  c_two_sided_5 = qt(0.975, df), c_two_sided_1 = qt(0.995, df))
c(reject_H1_greater_5 = t > qt(0.95, df), reject_H1_greater_1 = t > qt(0.99, df),
  reject_H1_less_5 = t < qt(0.05, df), reject_H1_less_1 = t < qt(0.01, df),
  reject_two_sided_5 = abs(t) > qt(0.975, df), reject_two_sided_1 = abs(t) > qt(0.995, df))
# READ: pick H1 from the words:
#   "positive" / "raise" / "increase" / "more than"   -> H1_greater
#   "negative" / "reduce" / "lower" / "less than"     -> H1_less
#   "affect" / "any effect" / "differ" / "!="         -> two_sided
#   _5 = at the 5% level, _1 = at 1%.  TRUE = reject H0.  FALSE = fail to reject.
# THIS EXAMPLE (exper, "positive", 5%): t = 2.39, c_H1_greater_5 = 1.65,
#   reject_H1_greater_5 TRUE -> reject H0.

# ==========================================================================
#  TEMPLATE 06 -- P-VALUE (two-sided or one-sided, H0: beta = 0 or any number)
#  Exam: "Data: campus. Regress log(crime) on log(enroll). Test H0: beta = 1 against
#        H1: beta != 1. What is the two-sided p-value? Do you reject at the 5% level?"
#  Change the <<< lines. Click inside the code. Cmd + Option + T runs it all
#  (Windows: Ctrl + Alt + T). Or select the code lines and Cmd + Return.
# ==========================================================================
data("campus")                                         # <<< dataset
reg <- lm(log(crime) ~ log(enroll), data = campus)     # <<< y ~ x's, data =
ROW <- 2   # <<< the x it asks about: 2 = 1st x after ~, 3 = 2nd x, 4 = 3rd x
A <- 1     # <<< the number after "H0: beta =" (no number given -> 0)
s <- summary(reg)$coefficients
df <- reg$df.residual
t <- (s[ROW, 1] - A) / s[ROW, 2]
c(t = t, p_two_sided = 2 * (1 - pt(abs(t), df)),
  p_H1_greater = 1 - pt(t, df), p_H1_less = pt(t, df))
# READ: "two-sided" / "!=" -> p_two_sided.  H1: beta > -> p_H1_greater.
#   H1: beta < -> p_H1_less.   Reject at 5% if p < 0.05.  Reject at 1% if p < 0.01.
# THIS EXAMPLE: t = 2.46, p_two_sided = 0.016 -> reject at 5% (not at 1%)

# ==========================================================================
#  TEMPLATE 07 -- CONFIDENCE INTERVAL (lower bound, upper bound)
#  Exam: "Data: hprice2. Regress log(price) on log(nox), log(dist), rooms and
#        stratio. Find the 95% confidence interval for the coefficient on log(nox)."
#  Change the <<< lines. Click inside the code. Cmd + Option + T runs it all
#  (Windows: Ctrl + Alt + T). Or select the code lines and Cmd + Return.
# ==========================================================================
data("hprice2")                                                         # <<< dataset
reg <- lm(log(price) ~ log(nox) + log(dist) + rooms + stratio, data = hprice2)   # <<< y ~ x's
ROW <- 2         # <<< the x it asks about: 2 = 1st x after ~, 3 = 2nd x ...
LEVEL <- 0.95    # <<< 0.95 for a 95% CI, 0.99 for 99%
ci <- confint(reg, level = LEVEL)
c(lower = ci[ROW, 1], upper = ci[ROW, 2])
# READ: lower and upper.  "Reject H0: beta = a?" -> a OUTSIDE [lower, upper] = reject,
#   inside = fail to reject (two-sided, 5% for a 95% CI).
# THIS EXAMPLE: lower -1.18, upper -0.72 (so beta = -1 is inside: fail to reject)

# ==========================================================================
#  TEMPLATE 08 -- OMITTED VARIABLE: b2-hat * delta1, BIASED UP OR DOWN
#  Exam: "Data: wage2. The simple regression of wage on educ leaves out IQ. Run
#        lm(wage ~ educ + IQ) and lm(IQ ~ educ). Compute b2-hat * delta1."
#  Change the <<< lines. Click inside the code. Cmd + Option + T runs it all
#  (Windows: Ctrl + Alt + T). Or select the code lines and Cmd + Return.
# ==========================================================================
data("wage2")                                        # <<< dataset
reg <- lm(wage ~ educ + IQ, data = wage2)            # <<< y ~ KEPT x + LEFT-OUT x
d1 <- lm(IQ ~ educ, data = wage2)$coefficients[2]    # <<< LEFT-OUT x ~ KEPT x
simple <- lm(wage ~ educ, data = wage2)$coefficients[2]   # <<< y ~ KEPT x
c(b2_hat = reg$coefficients[3], delta1 = d1, b2_times_delta1 = reg$coefficients[3] * d1,
  simple_slope = simple, multiple_slope = reg$coefficients[2])
# READ: b2_times_delta1 > 0 -> the simple slope is biased UP;  < 0 -> biased DOWN.
#   simple_slope = multiple_slope + b2_times_delta1   (formula 3.23)
# THIS EXAMPLE: b2_times_delta1 = 18.16 -> biased up

# ==========================================================================
#  TEMPLATE 09 -- STANDARD ERROR BY HAND: df, SIGMA-HAT, Rj2, SST_j, se
#  Exam: "Data: wage2. Run reg <- lm(wage ~ educ + exper + IQ). How many degrees
#        of freedom? Compute sigma-hat = sqrt(SSR/(n-K-1)). Find Rj2 for educ.
#        Compute se(b_educ) by hand and check it against summary(reg)."
#  Change the <<< lines. Click inside the code. Cmd + Option + T runs it all
#  (Windows: Ctrl + Alt + T). Or select the code lines and Cmd + Return.
# ==========================================================================
data("wage2")                                                   # <<< dataset
reg <- lm(wage ~ educ + exper + IQ, data = wage2)               # <<< the full regression
xj <- wage2$educ                                                # <<< dataset$(the x it asks about)
Rj2 <- summary(lm(educ ~ exper + IQ, data = wage2))$r.squared   # <<< that x ~ the OTHER x's
ROW <- 2                                                        # <<< that x's row (for the check)
SSTj <- sum((xj - mean(xj))^2)
sig <- summary(reg)$sigma
c(df = reg$df.residual, sigma_hat = sig, SSR = sum(reg$residuals^2), Rj2 = Rj2,
  SSTj = SSTj, se_by_hand = sig / sqrt(SSTj * (1 - Rj2)),
  se_from_R = summary(reg)$coefficients[ROW, 2])
# READ: df / sigma_hat / Rj2 / SSTj / se_by_hand (it should equal se_from_R).
# THIS EXAMPLE: df 931, sigma_hat 370.76, Rj2 0.39, se_by_hand 7.06

# ==========================================================================
#  TEMPLATE 10 -- NO DATA, NUMBERS GIVEN: t, CRITICAL VALUE, p-VALUE, CI
#  Exam: "b-hat = 2.5, se = 0.19, df = 60. Find the t-statistic for H0: beta = 2,
#        the two-sided 5% critical value, the p-value and the 95% CI."
#  Change the <<< lines. Click inside the code. Cmd + Option + T runs it all
#  (Windows: Ctrl + Alt + T). Or select the code lines and Cmd + Return.
# ==========================================================================
b <- 2.5     # <<< the estimate (b-hat)
se <- 0.19   # <<< its standard error
A <- 2       # <<< the number after "H0: beta =" (no number given -> 0)
df <- 60     # <<< degrees of freedom (n - K - 1)
t <- (b - A) / se   # <<< the question GIVES t? Replace this whole line: t <- (its number)
c(t = t,
  c_H1_greater_5 = qt(0.95, df), c_H1_less_5 = qt(0.05, df), c_two_sided_5 = qt(0.975, df),
  c_H1_greater_1 = qt(0.99, df), c_H1_less_1 = qt(0.01, df), c_two_sided_1 = qt(0.995, df),
  p_two_sided = 2 * (1 - pt(abs(t), df)), p_H1_greater = 1 - pt(t, df), p_H1_less = pt(t, df),
  CI95_lower = b - qt(0.975, df) * se, CI95_upper = b + qt(0.975, df) * se)
# The question GIVES t? Replace the t line with t <- 2.46.  It GIVES c? Use its c:
#   reject if t > c (H1: >), t < c (H1: <, c negative), |t| > c (two-sided).
# CI with a given c (like 1.96): b - c * se and b + c * se.
# THIS EXAMPLE: t = 2.63, c_two_sided_5 = 2.00, p_two_sided = 0.011, CI 2.12 to 2.88

# ==========================================================================
#  TEMPLATE 11 -- NO DATA: PREDICTED y, CHANGES, % CHANGES, y-bar, OVB, SST / R2, UNITS
#  Exam: "y-hat = 8 + 3.8 x1 + 1.4 x2. Predicted value at x1 = 14, x2 = 20?"
#        "If x1 rises by 3 and x2 rises by 4, by how much does y-hat change?"
#  Change the <<< lines. Click inside the code. Cmd + Option + T runs it all
#  (Windows: Ctrl + Alt + T). Or select the code lines and Cmd + Return.
# ==========================================================================
8 + 3.8 * 14 + 1.4 * 20          # predicted y-hat: plug in each x: 89.2
2.2 * 3 + (-0.5) * 4             # change, plain y: b1 * dx1 + b2 * dx2 (fall = minus): 4.6
100 * (0.045 * 1 + (-0.031) * 4) # % change, log(y) ~ x's: 100 * (b1 dx1 + b2 dx2): -7.9
0.95 * 12                        # % change, log(y) ~ log(x): b * (% change in x): 11.4
(20 / 100) * 10                  # change, y ~ log(x): (b / 100) * (% change in x): 2
exp(1.4 + 0.081 * 3)             # predicted y in units when log(y): exp(the prediction)
7.9 + 1.1 * 10.4 - 0.4 * 13.3    # y-bar = b0 + b1 * x1-bar + b2 * x2-bar: 14.02
-sum(c(-0.3, -2.4, -1.8, -2.5))  # the missing residual = minus the sum of the rest: 7
1.72 - 0.59 * 0.43               # (3.23): multiple slope = simple - b2 * delta1: 1.47
0.5 + 1.2 * 0.3                  # (3.23): simple slope = multiple + b2 * delta1: 0.86
6.61 * 0.52                      # bias = beta2 * delta1: 3.44 (+ up, - down)
(25 - 1) * 22                    # SST = (n - 1) * sample variance of y: 528
122 / 0.22 - 122                 # SSR = SST - SSE, with SST = SSE / R2: 432.55
15.04 * 100                      # x percent -> decimal: slope TIMES 100
124 / 100                        # x decimal -> percent: slope DIVIDED by 100
# y times c (thousands -> dollars: c = 1000): slope and intercept both TIMES c

# ==========================================================================
#  TEMPLATE 12 -- NO DATA: PROBABILITY TABLE, SD OF A LIST, se OF A SLOPE, k TIMES THE DATA
#  Exam: "X takes the values 0, 6 and 8 with probabilities 0.4, 0.4 and 0.2. Find Var(X)"
#        "n = 15, sigma-hat = 6.8, sample sd of X = 0.6. Find se(b1-hat)"
#  Change the <<< lines. Click inside the code. Cmd + Option + T runs it all
#  (Windows: Ctrl + Alt + T). Or select the code lines and Cmd + Return.
# ==========================================================================
x <- c(0, 6, 8)                  # <<< the values
p <- c(0.4, 0.4, 0.2)            # <<< their probabilities
EX <- sum(x * p); EX2 <- sum(x^2 * p)
c(EX = EX, EX2 = EX2, VarX = EX2 - EX^2, sdX = sqrt(EX2 - EX^2))   # 4, 27.2, 11.2, 3.35
v <- c(15, 18, 6, 7, 12)         # <<< a list of numbers
c(mean = mean(v), variance = var(v), sd = sd(v))                    # 11.6, 26.3, 5.13
6.8 / sqrt((15 - 1) * 0.6^2)     # se(b1-hat) = sigma-hat / sqrt((n - 1) * sd_x^2): 3.03
6.77 / sqrt(9)                   # k times the data: sd / sqrt(k): 2.26
sqrt(3565 / (50 - 2 - 1))        # sigma-hat = sqrt(SSR / (n - K - 1)): 8.71
35.2 / sqrt(185 * (1 - 0.43))    # se = sigma-hat / sqrt(SST_j * (1 - Rj2)): 3.43
(0.84 / 0.28)^2                  # how many times as large to cut sd 0.84 to 0.28: 9



# ===========================================================================
#  DRILL -- 8 data questions written the way he writes them. Use the TEMPLATE
#  list at the top. Answers, with the template and what to change, at the very
#  bottom of the file (search DRILL KEY).
# ===========================================================================
# D1. Data: hprice1 (price in $1000s, sqrft = square feet, bdrms = bedrooms).
#     Regress price on sqrft and bdrms. What is the t-statistic for bdrms?
# D2. Same regression: the lower bound of the 95% confidence interval for the
#     coefficient on sqrft (round to the hundredths).
# D3. Data: wage1. Regress log(wage) on educ, exper and tenure. Two-sided
#     p-value for H0: beta_tenure = 0.02. Reject at 5%?
# D4. Data: gpa1. Regress colGPA on hsGPA and ACT. Predicted college GPA of a
#     student with hsGPA = 3.2 and ACT = 25?
# D5. Data: ceosal1. Regress log(salary) on log(sales) and roe. Test H0:
#     beta_roe = 0 against H1: beta_roe > 0 at the 1% level: t, c, decision?
# D6. Data: wage1. Mean hourly wage among workers with exactly 12 years of
#     education (educ == 12)?
# D7. Data: bwght. Regress bwght on cigs and faminc. Find Rj2 for cigs.
# D8. Same bwght regression: what percent of the variation in birth weight do
#     cigs and faminc explain?


# ==========================================================================
#  ANSWERS -- copy a recipe under the question number, change it, run
# ==========================================================================
# Q1

# Q2

# Q3

# Q4

# Q5

# Q6

# Q7

# Q8

# Q9

# Q10

# Q11

# Q12

# Q13

# Q14

# Q15

# Q16

# Q17

# Q18

# Q19

# Q20

# Q21

# Q22

# Q23

# Q24

# Q25

# Q26

# Q27

# Q28

# Q29

# Q30

# Q31

# Q32

# Q33

# Q34

# Q35

# Q36

# Q37

# Q38

# Q39

# Q40


# DRILL KEY
# D1 TEMPLATE 05: data("hprice1"); lm(price ~ sqrft + bdrms, data = hprice1);
#    ROW <- 3 (bdrms = 2nd x); A <- 0.             -> t = 1.60
# D2 TEMPLATE 07: same two lines; ROW <- 2 (sqrft); LEVEL <- 0.95  -> lower = 0.10
# D3 TEMPLATE 06: data("wage1"); lm(log(wage) ~ educ + exper + tenure, data = wage1);
#    ROW <- 4 (tenure = 3rd x); A <- 0.02.  -> t = 0.67, p_two_sided = 0.50:
#    0.50 > 0.05, fail to reject
# D4 TEMPLATE 03: data("gpa1"); lm(colGPA ~ hsGPA + ACT, data = gpa1);
#    predict(reg, data.frame(hsGPA = 3.2, ACT = 25))  -> prediction = 2.97
# D5 TEMPLATE 05: data("ceosal1"); lm(log(salary) ~ log(sales) + roe, data = ceosal1);
#    ROW <- 3 (roe = 2nd x); A <- 0.  "> 0" -> H1_greater, 1% -> _1:
#    t = 4.52, c_H1_greater_1 = 2.34 (df 206), reject_H1_greater_1 TRUE: reject
# D6 TEMPLATE 01: y <- wage1$wage; g <- wage1$educ == 12  -> mean_in_group = 5.37
# D7 TEMPLATE 09: Rj2 <- summary(lm(cigs ~ faminc, data = bwght))$r.squared -> 0.03
# D8 TEMPLATE 02: data("bwght"); lm(bwght ~ cigs + faminc, data = bwght)
#    -> percent_explained = 2.98
