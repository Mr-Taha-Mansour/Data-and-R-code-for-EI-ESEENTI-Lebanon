# =============================================================================
#  Emotional intelligence (EI), entrepreneurial self-efficacy (ESE) and
#  entrepreneurial intention (ENTI) among business students in war-affected
#  Lebanon -- complete analysis and verification script
# -----------------------------------------------------------------------------
#  HOW TO USE THIS SCRIPT
#  * Open it in RStudio (inside the RStudio Project described in the guide).
#  * Run it ONE PART AT A TIME, in order: select the lines of a part and press
#    Ctrl+Enter (Windows) or Cmd+Enter (Mac). Read the output before moving on.
#  * Lines starting with # are comments: R ignores them. They explain the code.
#  * Results are printed in the Console (bottom-left pane). Part 10 saves all
#    tables, the figure and the full output in a folder called "outputs".
#  Software used for the manuscript: R 4.3, lavaan 0.6-17, semTools 0.5-6.
#  Newer versions may differ in the 3rd decimal; Part 9 allows for this.
# =============================================================================


# =============================================================================
# PART 0. SETUP  (about 1 minute)
# =============================================================================

# Install the packages ONCE per computer (remove the # at the start of the next
# line, run it, then put the # back). It downloads them from the internet.
# install.packages(c("lavaan", "semTools", "psych", "writexl"))

library(lavaan)     # structural equation modeling (CFA, SEM, mediation, groups)
library(semTools)   # reliability, AVE, HTMT, normality tests for lavaan models
library(psych)      # Harman's single-factor test (exploratory factor analysis)
library(writexl)    # saves tables to an Excel file

options(width = 120, scipen = 6)       # wider console output, no 1e-04 style numbers
dir.create("outputs", showWarnings = FALSE)   # folder for everything we save
tables <- list()                       # every results table is stored here for export

# Small helper functions used later (run them; they do not print anything)
alpha_of <- function(x) {              # Cronbach's alpha for a set of items
  k <- ncol(x); (k / (k - 1)) * (1 - sum(apply(x, 2, var)) / var(rowSums(x)))
}
std_paths <- function(fit, labels) {   # standardized estimates for labeled paths
  s <- standardizedSolution(fit)
  s <- s[s$label %in% labels, c("label", "lhs", "op", "rhs", "est.std", "se", "pvalue")]
  s[match(labels, s$label), ]
}
robust_fit <- function(fit) {          # robust fit indices for MLR models
  round(fitMeasures(fit, c("chisq.scaled", "df", "pvalue.scaled", "cfi.robust",
         "tli.robust", "rmsea.robust", "rmsea.ci.lower.robust",
         "rmsea.ci.upper.robust", "srmr", "bic")), 3)
}


# =============================================================================
# PART 1. IMPORT AND PREPARE THE DATA  (seconds)
# =============================================================================

d <- read.csv("data.csv", fileEncoding = "UTF-8-BOM")

dim(d)              # expected: 465 rows, 39 columns
names(d)            # the variable names (see the data dictionary in the guide)
head(d)             # the first six students
sum(is.na(d))       # number of missing values: expected 0
summary(d[, 1:25])  # every item should range from 1 to 5

# Item groups
SEA  <- paste0("SEA", 1:4);  OEA <- paste0("OEA", 1:4)
UOE  <- paste0("UOE", 1:4);  ROE <- paste0("ROE", 1:4)
EI   <- c(SEA, OEA, UOE, ROE)
ESE  <- paste0("ESE", 1:3);  ENTI <- paste0("ENTI", 1:6)
all_items <- c(EI, ESE, ENTI)

# Campus (branch) from the five dummy variables; Hadath = all dummies 0
d$campus <- "Hadath"
d$campus[d$C5_B2 == 1] <- "Achrafieh"
d$campus[d$C5_B3 == 1] <- "Tripoli"
d$campus[d$C5_B4 == 1] <- "Aley"
d$campus[d$C5_B5 == 1] <- "Nabatiyeh"
d$campus[d$C5_B6 == 1] <- "Rashaya"
table(d$campus)     # expected: Achrafieh 25, Aley 6, Hadath 205, Nabatiyeh 6, Rashaya 55, Tripoli 168

# War-exposure group and family financial support as named groups
d$exposure <- ifelse(d$campus %in% c("Hadath", "Nabatiyeh", "Rashaya"), "Higher", "Lower")
d$support  <- ifelse(d$C2_PFFR == 1, "Yes", "No")
table(d$exposure)   # expected: Higher 266, Lower 199
table(d$support)    # expected: No 308, Yes 157

# Scale scores (mean of the items, 1-5)
d$SEA_m  <- rowMeans(d[, SEA]);  d$OEA_m  <- rowMeans(d[, OEA])
d$UOE_m  <- rowMeans(d[, UOE]);  d$ROE_m  <- rowMeans(d[, ROE])
d$EI_m   <- rowMeans(d[, EI]);   d$ESE_m  <- rowMeans(d[, ESE])
d$ENTI_m <- rowMeans(d[, ENTI])


# =============================================================================
# PART 2. DESCRIPTIVES, RELIABILITY (ALPHA), CORRELATIONS, NORMALITY  (seconds)
# =============================================================================

desc_vars <- c("SEA_m", "OEA_m", "UOE_m", "ROE_m", "EI_m", "ESE_m", "ENTI_m",
               "C1_FEB", "C2_PFFR", "C3_PEE", "C4_Year", "C6_Gender", "C7_Age")
descriptives <- data.frame(
  variable = desc_vars,
  mean = round(sapply(d[, desc_vars], mean), 2),
  sd   = round(sapply(d[, desc_vars], sd), 2))
descriptives

alphas <- c(SEA = alpha_of(d[, SEA]), OEA = alpha_of(d[, OEA]),       # kept unrounded:
            UOE = alpha_of(d[, UOE]), ROE = alpha_of(d[, ROE]),       # rounding twice (3 then 2
            EI = alpha_of(d[, EI]), ESE = alpha_of(d[, ESE]),         # decimals) can shift the
            ENTI = alpha_of(d[, ENTI]))                               # last digit
round(alphas, 4)    # expected: .7384 .6864 .8368 .8654 .8361 .7750 .9085

correlations <- round(cor(d[, desc_vars]), 2)
correlations
corr.test(d[, desc_vars])$p[1:7, 1:7]   # p-values for the scale correlations

mean(d$ENTI_m > 3)  # share of students above the scale midpoint: expected .862

# Multivariate normality (Mardia). p < .05 = not normal -> use robust MLR estimation
mardiaSkew(d[, all_items])
mardiaKurtosis(d[, all_items])

tables$S11_descriptives <- cbind(descriptives, correlations)


# =============================================================================
# PART 3. MEASUREMENT MODEL (CONFIRMATORY FACTOR ANALYSIS)  (about 1 minute)
# =============================================================================

# Model syntax: "=~" means "is measured by". EI is a second-order factor.
measurement <- '
  SEA  =~ SEA1 + SEA2 + SEA3 + SEA4
  OEA  =~ OEA1 + OEA2 + OEA3 + OEA4
  UOE  =~ UOE1 + UOE2 + UOE3 + UOE4
  ROE  =~ ROE1 + ROE2 + ROE3 + ROE4
  ESE  =~ ESE1 + ESE2 + ESE3
  ENTI =~ ENTI1 + ENTI2 + ENTI3 + ENTI4 + ENTI5 + ENTI6
  EI   =~ SEA + OEA + UOE + ROE
'
# "~~" between two items = their residuals may correlate (shared wording)
enti_resid <- '
  ENTI1 ~~ ENTI2 + ENTI3
  ENTI2 ~~ ENTI3
'

# 3a. Initial model
cfa_initial <- cfa(measurement, data = d, estimator = "MLR")
robust_fit(cfa_initial)            # expected: chi2 658.57, CFI .911, TLI .900, RMSEA .062
modindices(cfa_initial, sort. = TRUE, maximum.number = 10)   # largest: ENTI1 ~~ ENTI2 (147.7)

# 3b. Final model with the three ENTI residual covariances
cfa_final <- cfa(paste(measurement, enti_resid), data = d, estimator = "MLR")
summary(cfa_final, fit.measures = TRUE, standardized = TRUE)
robust_fit(cfa_final)              # expected: chi2 451.21, df 265, CFI .958, TLI .952, RMSEA .043, SRMR .057

loadings <- standardizedSolution(cfa_final)
loadings <- loadings[loadings$op == "=~", c("lhs", "rhs", "est.std", "se", "pvalue")]
loadings                           # item loadings .42 to .91; second-order .71 .46 .64 .63

cr  <- compRelSEM(cfa_final)       # composite reliability of each first-order factor
ave <- AVE(cfa_final)              # average variance extracted
cr; ave                            # expected CR .75 .69 .84 .86 .78 .85 ; AVE .44 .37 .56 .62 .54 .61

# Reliability of the second-order EI factor (omega L2): the share of the variance of
# the four EI dimensions that the second-order factor explains
pe_cfa   <- parameterEstimates(cfa_final)
gamma    <- pe_cfa$est[pe_cfa$lhs == "EI" & pe_cfa$op == "=~"]
psi_EI   <- pe_cfa$est[pe_cfa$lhs == "EI" & pe_cfa$op == "~~" & pe_cfa$rhs == "EI"]
cov_dims <- lavInspect(cfa_final, "cov.lv")[c("SEA", "OEA", "UOE", "ROE"), c("SEA", "OEA", "UOE", "ROE")]
omega_EI <- sum(gamma)^2 * psi_EI / sum(cov_dims)
omega_EI                           # expected .708

first_order <- '
  SEA  =~ SEA1 + SEA2 + SEA3 + SEA4
  OEA  =~ OEA1 + OEA2 + OEA3 + OEA4
  UOE  =~ UOE1 + UOE2 + UOE3 + UOE4
  ROE  =~ ROE1 + ROE2 + ROE3 + ROE4
  ESE  =~ ESE1 + ESE2 + ESE3
  ENTI =~ ENTI1 + ENTI2 + ENTI3 + ENTI4 + ENTI5 + ENTI6
'
htmt_matrix <- htmt(first_order, data = d)
round(htmt_matrix, 2)              # discriminant validity: all values should be < .85 (max .65)

# 3c. Second-order vs four correlated EI dimensions
cfa_first <- cfa(paste(first_order, enti_resid), data = d, estimator = "MLR")
lavTestLRT(cfa_first, cfa_final, method = "satorra.bentler.2001")  # expected: diff 20.55, df 8, p .008
c(BIC_first_order = BIC(cfa_first), BIC_second_order = BIC(cfa_final))  # 26448 vs 26425

tables$S7_reliability <- data.frame(
  construct = c("SEA", "OEA", "UOE", "ROE", "EI (second-order)", "ESE", "ENTI"),
  items = c(4, 4, 4, 4, 16, 3, 6),
  mean = round(sapply(d[, c("SEA_m", "OEA_m", "UOE_m", "ROE_m", "EI_m", "ESE_m", "ENTI_m")], mean), 2),
  sd   = round(sapply(d[, c("SEA_m", "OEA_m", "UOE_m", "ROE_m", "EI_m", "ESE_m", "ENTI_m")], sd), 2),
  alpha = round(alphas[c("SEA", "OEA", "UOE", "ROE", "EI", "ESE", "ENTI")], 2),
  CR  = round(c(cr[c("SEA", "OEA", "UOE", "ROE")], omega_EI, cr[c("ESE", "ENTI")]), 2),
  AVE = round(c(ave[c("SEA", "OEA", "UOE", "ROE")], NA, ave[c("ESE", "ENTI")]), 2))
tables$S7_reliability
tables$S9_loadings <- loadings
tables$HTMT <- data.frame(construct = rownames(htmt_matrix), round(as.data.frame(htmt_matrix), 3))


# =============================================================================
# PART 4. COMMON METHOD VARIANCE CHECKS  (about 1 minute)
# =============================================================================

# 4a. Harman's single-factor test: share of variance of one unrotated factor
harman <- fa(d[, all_items], nfactors = 1, rotate = "none", fm = "minres")
harman$Vaccounted                  # "Proportion Var": expected .256 (below .50 = OK)

# 4b. All 25 items on ONE factor: should fit very badly
single <- cfa(paste("G =~", paste(all_items, collapse = " + ")), data = d, estimator = "MLR")
robust_fit(single)                 # expected CFI .473

# 4c. Unmeasured latent method factor (equal loadings, unrelated to the other factors)
base_model <- paste(measurement, enti_resid, '
  ESE  ~ a*EI
  ENTI ~ c*EI + b*ESE
  ind := a*b
')
method_factor <- paste0("M =~ ", paste(paste0("lm*", all_items), collapse = " + "),
                        "\n M ~~ 0*EI + 0*SEA + 0*OEA + 0*UOE + 0*ROE + 0*ESE + 0*ENTI")
m_base <- sem(base_model, data = d, estimator = "MLR")
m_ulmc <- sem(paste(base_model, method_factor), data = d, estimator = "MLR")
lavTestLRT(m_base, m_ulmc, method = "satorra.bentler.2001")   # expected: diff 1.55, p .213
cbind(without_method = std_paths(m_base, c("a", "b", "c", "ind"))$est.std,
      with_method    = std_paths(m_ulmc, c("a", "b", "c", "ind"))$est.std)  # ind .33 -> .20
mean(standardizedSolution(m_ulmc)$est.std[standardizedSolution(m_ulmc)$lhs == "M"]^2)  # ~ .10


# =============================================================================
# PART 5. STRUCTURAL MODEL AND HYPOTHESES H1-H4  (about 1 minute)
# =============================================================================

controls <- "C1_FEB + C2_PFFR + C3_PEE + C4_Year + C6_Gender + C7_Age + C5_B2 + C5_B3 + C5_B4 + C5_B5 + C5_B6"
structural <- paste0('
  ESE  ~ a*EI                 # H2
  ENTI ~ c*EI + b*ESE         # H1 (c) and H3 (b)
  ESE  ~ ', controls, '
  ENTI ~ ', controls, '
  EI   ~ ', controls, '        # lets EI be related to the background variables
  ind := a*b                  # H4: indirect effect
  tot := c + a*b              # total effect
')
final_model <- paste(measurement, enti_resid, structural)

sem_final <- sem(final_model, data = d, estimator = "MLR")
summary(sem_final, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
robust_fit(sem_final)              # expected: chi2 847.23, df 507, CFI .934, TLI .925, RMSEA .040, SRMR .051

pe_sem <- parameterEstimates(sem_final, standardized = TRUE)
hypotheses <- pe_sem[match(c("c", "a", "b", "ind", "tot"), pe_sem$label),
                     c("label", "est", "se", "pvalue", "std.all")]
hypotheses$hypothesis <- c("H1 EI->ENTI", "H2 EI->ESE", "H3 ESE->ENTI", "H4 indirect", "Total effect")
hypotheses                         # expected std.all .131 (p .164), .606, .485, .294, .425

all_paths <- parameterEstimates(sem_final, standardized = TRUE)
all_paths <- all_paths[all_paths$op %in% c("~", ":="),
                       c("lhs", "op", "rhs", "label", "est", "se", "pvalue", "std.all")]
all_paths                          # every path, including the control variables (Table S12)
inspect(sem_final, "r2")           # expected R2: ESE .452, ENTI .364, EI .20

tables$TableI_structural <- all_paths


# =============================================================================
# PART 6. BOOTSTRAPPED INDIRECT EFFECT  (10-30 minutes!)
# =============================================================================
# 5,000 resamples, as in the manuscript. To test the code quickly first, change
# 5000 to 500 (about 2 minutes), then run it again with 5000 for the final check.

n_boot <- 5000
set.seed(2026)                     # makes the random resampling repeatable
sem_boot <- sem(final_model, data = d, estimator = "ML", se = "bootstrap", bootstrap = n_boot)
boot_ci <- parameterEstimates(sem_boot, boot.ci.type = "bca.simple", standardized = TRUE)
boot_ci <- boot_ci[boot_ci$label %in% c("a", "b", "c", "ind", "tot"),
                   c("label", "est", "se", "ci.lower", "ci.upper", "std.all")]
boot_ci                            # expected ind: B .387, 95% BCa CI [.200, .704]

tables$Bootstrap_BCa <- boot_ci


# =============================================================================
# PART 7. ROBUSTNESS: ALTERNATIVE SPECIFICATIONS  (1-2 minutes)
# =============================================================================

# 7a. Restricted model: EI NOT allowed to relate to the controls (a common software
#     default), no ENTI residuals; compared with the same model with EI ~ controls
restricted_model <- paste0(measurement, '
  ESE  ~ a*EI
  ENTI ~ c*EI + b*ESE
  ESE  ~ ', controls, '
  ENTI ~ ', controls, '
  ind := a*b
')
sem_restricted  <- sem(restricted_model, data = d, estimator = "ML")
sem_unrestricted <- sem(paste(measurement, structural), data = d, estimator = "ML")
fitMeasures(sem_restricted, c("chisq", "df", "cfi", "tli", "rmsea", "srmr"))  # 1239.24, 521, CFI .873
anova(sem_restricted, sem_unrestricted) # expected: chi2 difference 64.56, df 11, p < .001
standardizedSolution(sem_restricted)[standardizedSolution(sem_restricted)$lhs == "ESE" &
                                   standardizedSolution(sem_restricted)$rhs == "C4_Year", ]  # year -.11, p .034

# 7b. Specifications side by side (Table S8)
no_controls <- paste(measurement, enti_resid, '
  ESE  ~ a*EI
  ENTI ~ c*EI + b*ESE
  ind := a*b
')
specs <- list(
  A_EI_unrelated_controls = list(model = restricted_model, est = "ML"),
  B_EI_on_controls        = list(model = paste(measurement, structural), est = "ML"),
  C_plus_ENTI_residuals   = list(model = final_model, est = "ML"),
  D_final_MLR             = list(model = final_model, est = "MLR"),
  E_no_controls           = list(model = no_controls, est = "MLR"))
sensitivity <- t(sapply(specs, function(s) {
  fit <- sem(s$model, data = d, estimator = s$est)
  fm <- if (s$est == "MLR") fitMeasures(fit, c("chisq.scaled", "df", "cfi.robust", "tli.robust", "rmsea.robust", "srmr"))
        else fitMeasures(fit, c("chisq", "df", "cfi", "tli", "rmsea", "srmr"))
  p <- std_paths(fit, c("a", "b", "c", "ind"))
  round(c(fm, a = p$est.std[1], b = p$est.std[2], c = p$est.std[3], ind = p$est.std[4]), 3)
}))
colnames(sensitivity)[1:6] <- c("chisq", "df", "CFI", "TLI", "RMSEA", "SRMR")
sensitivity

# 7c. F: the four EI dimensions as separate predictors (Table S13)
first_order_paths <- paste(first_order, enti_resid, '
  ESE  ~ a1*SEA + a2*OEA + a3*UOE + a4*ROE
  ENTI ~ c1*SEA + c2*OEA + c3*UOE + c4*ROE + b*ESE
  i_SEA := a1*b
  i_OEA := a2*b
  i_UOE := a3*b
  i_ROE := a4*b
')
sem_dims <- sem(first_order_paths, data = d, estimator = "MLR")
dims <- std_paths(sem_dims, c("a1", "a2", "a3", "a4", "c1", "c2", "c3", "c4", "b",
                              "i_SEA", "i_OEA", "i_UOE", "i_ROE"))
dims                               # expected: indirect via UOE .22 (p < .001), via OEA .08 (p .034)

tables$S8_sensitivity <- data.frame(specification = rownames(sensitivity), sensitivity)
tables$S13_EI_dimensions <- dims


# =============================================================================
# PART 8. EXPLORATORY MULTI-GROUP ANALYSES (RQ1 AND RQ2)  (3-5 minutes)
# =============================================================================

mm <- paste(measurement, enti_resid)
group_paths <- '
  ESE  ~ c(a1, a2)*EI
  ENTI ~ c(c1, c2)*EI + c(b1, b2)*ESE
  ind1 := a1*b1
  ind2 := a2*b2
  dind := ind1 - ind2
'
run_groups <- function(group_var, labels) {
  cat("\n================ Groups:", group_var, "(", labels[1], "vs", labels[2], ") ================\n")
  configural <- cfa(mm, d, group = group_var, group.label = labels, estimator = "MLR")
  metric     <- cfa(mm, d, group = group_var, group.label = labels, estimator = "MLR",
                    group.equal = "loadings")
  # Scalar: equal item intercepts. The second-order EI mean is fixed at zero in both
  # groups; without this the EI mean is not identified (lavaan warns that the vcov
  # matrix is not positive definite and the EI p-value is meaningless).
  scalar     <- cfa(paste(mm, "\nEI ~ 0*1\n"), d, group = group_var, group.label = labels,
                    estimator = "MLR", group.equal = c("loadings", "intercepts"))
  # Scalar + equal first-order EI factor intercepts: needed before second-order EI means
  # can be compared. The EI mean is then free in group 2.
  scalar_fo  <- cfa(paste(mm, "\nSEA + OEA + UOE + ROE ~ 0*1\nEI ~ c(0, NA)*1\n"), d,
                    group = group_var, group.label = labels, estimator = "MLR",
                    group.equal = c("loadings", "intercepts"))
  lrt <- lavTestLRT(configural, metric, scalar, scalar_fo, method = "satorra.bentler.2001")
  print(lrt)        # expected scalar df: 571; with first-order intercepts: 574
  inv <- sapply(list(configural = configural, metric = metric, scalar = scalar,
                     scalar_first_order_intercepts = scalar_fo), robust_fit)
  print(inv)

  paths <- sem(paste(mm, group_paths), d, group = group_var, group.label = labels,
               estimator = "MLR", group.equal = "loadings")
  est <- parameterEstimates(paths, standardized = TRUE)
  est <- est[est$label %in% c("a1", "a2", "b1", "b2", "c1", "c2", "ind1", "ind2", "dind"),
             c("label", "est", "se", "pvalue", "std.all")]
  print(est)
  wald <- t(sapply(c("a1 == a2", "b1 == b2", "c1 == c2"),
                   function(k) unlist(lavTestWald(paths, constraints = k)[c("stat", "p.value")])))
  print(round(wald, 3))

  # Latent means: group 2 compared with group 1 (fixed at 0), as Cohen's d,
  # from the model with equal first-order EI factor intercepts
  pe <- parameterEstimates(scalar_fo)
  n  <- lavInspect(scalar_fo, "nobs")
  d_values <- sapply(c("EI", "ESE", "ENTI"), function(f) {
    diff <- pe$est[pe$op == "~1" & pe$lhs == f & pe$group == 2]
    v1 <- pe$est[pe$op == "~~" & pe$lhs == f & pe$rhs == f & pe$group == 1]
    v2 <- pe$est[pe$op == "~~" & pe$lhs == f & pe$rhs == f & pe$group == 2]
    pooled_sd <- sqrt(((n[1] - 1) * v1 + (n[2] - 1) * v2) / (sum(n) - 2))
    c(d = diff / pooled_sd, p = pe$pvalue[pe$op == "~1" & pe$lhs == f & pe$group == 2])
  })
  print(round(d_values, 3))
  list(invariance = data.frame(model = colnames(inv), t(inv),
                              chisq_diff = c(NA, lrt[["Chisq diff"]][-1]),
                              df_diff = c(NA, lrt[["Df diff"]][-1]),
                              p_diff = c(NA, lrt[["Pr(>Chisq)"]][-1])), paths = est,
       wald = data.frame(test = rownames(wald), wald), latent_d = data.frame(stat = rownames(d_values), d_values))
}

rq1 <- run_groups("support",  c("Yes", "No"))        # family financial support
rq2 <- run_groups("exposure", c("Lower", "Higher"))  # campus exposure to the war

# Sensitivity: Hadath vs Tripoli only
dh <- subset(d, campus %in% c("Hadath", "Tripoli"))
ht <- sem(paste(mm, group_paths), dh, group = "campus", group.label = c("Hadath", "Tripoli"),
          estimator = "MLR", group.equal = "loadings")
lavTestWald(ht, constraints = "a1 == a2")   # expected: stat 3.04, p .081

for (k in names(rq1)) tables[[paste0("TableII_RQ1_", k)]] <- rq1[[k]]
for (k in names(rq2)) tables[[paste0("TableII_RQ2_", k)]] <- rq2[[k]]


# =============================================================================
# PART 9. AUTOMATIC VERIFICATION AGAINST THE MANUSCRIPT  (seconds)
# =============================================================================
# Each line compares your result with the value reported in the manuscript.
# PASS = same within the tolerance; CHECK = look more closely (see the guide).

get <- function(fit, lab, what = "est.std") std_paths(fit, lab)[[what]]
p1 <- parameterEstimates(sem_final, standardized = TRUE)
v <- function(name, obtained, expected, tol) data.frame(result = name,
       expected = expected, obtained = round(obtained, 3),
       status = ifelse(abs(obtained - expected) <= tol, "PASS", "CHECK"))
lrt_cf <- lavTestLRT(cfa_first, cfa_final, method = "satorra.bentler.2001")
lrt_mf <- lavTestLRT(m_base, m_ulmc, method = "satorra.bentler.2001")
lrt_rs <- anova(sem_restricted, sem_unrestricted)
w_ht   <- lavTestWald(ht, constraints = "a1 == a2")

verification <- rbind(
  v("Sample size",                          nrow(d), 465, 0),
  v("Initial CFA: robust CFI",              fitMeasures(cfa_initial, "cfi.robust"), .911, .003),
  v("Final CFA: scaled chi-square",         fitMeasures(cfa_final, "chisq.scaled"), 451.21, .5),
  v("Final CFA: robust CFI",                fitMeasures(cfa_final, "cfi.robust"), .958, .003),
  v("Final CFA: robust RMSEA",              fitMeasures(cfa_final, "rmsea.robust"), .043, .003),
  v("Alpha: ROE (Table S7 .87)",            alphas["ROE"], .865, .002),
  v("Alpha: ESE (Table S7 .77)",            alphas["ESE"], .775, .002),
  v("AVE: SEA",                             ave["SEA"], .438, .005),
  v("AVE: OEA",                             ave["OEA"], .368, .005),
  v("Omega: second-order EI",               omega_EI, .708, .01),
  v("HTMT: largest value",                  max(htmt_matrix[lower.tri(htmt_matrix)]), .652, .005),
  v("2nd- vs 1st-order: chi-square diff",   lrt_cf[2, "Chisq diff"], 20.55, .5),
  v("Harman: variance of first factor",     harman$Vaccounted[2, 1], .256, .003),
  v("Single-factor CFA: robust CFI",        fitMeasures(single, "cfi.robust"), .473, .005),
  v("Method factor: chi-square diff",       lrt_mf[2, "Chisq diff"], 1.55, .2),
  v("Method factor: indirect effect",       get(m_ulmc, "ind"), .204, .01),
  v("SEM: scaled chi-square",               fitMeasures(sem_final, "chisq.scaled"), 847.23, .5),
  v("SEM: robust CFI",                      fitMeasures(sem_final, "cfi.robust"), .934, .003),
  v("SEM: robust TLI",                      fitMeasures(sem_final, "tli.robust"), .925, .003),
  v("SEM: robust RMSEA",                    fitMeasures(sem_final, "rmsea.robust"), .040, .003),
  v("SEM: SRMR",                            fitMeasures(sem_final, "srmr"), .051, .003),
  v("H1 EI -> ENTI (beta)",                 get(sem_final, "c"), .131, .005),
  v("H1 EI -> ENTI (p)",                    p1$pvalue[p1$label == "c"], .164, .01),
  v("H2 EI -> ESE (beta)",                  get(sem_final, "a"), .606, .005),
  v("H3 ESE -> ENTI (beta)",                get(sem_final, "b"), .485, .005),
  v("H4 indirect effect (beta)",            get(sem_final, "ind"), .294, .005),
  v("Total effect (beta)",                  get(sem_final, "tot"), .425, .005),
  v("Prior education -> ENTI (beta)",       p1$std.all[p1$lhs == "ENTI" & p1$rhs == "C3_PEE"], .095, .005),
  v("R-squared ESE",                        inspect(sem_final, "r2")["ESE"], .452, .005),
  v("R-squared ENTI",                       inspect(sem_final, "r2")["ENTI"], .364, .005),
  v("Bootstrap indirect: BCa lower",        boot_ci$ci.lower[boot_ci$label == "ind"], .200, .03),
  v("Bootstrap indirect: BCa upper",        boot_ci$ci.upper[boot_ci$label == "ind"], .704, .05),
  v("Restricted model: chi-square",         fitMeasures(sem_restricted, "chisq"), 1239.24, .5),
  v("Restricted vs unrestricted: chi-sq diff",lrt_rs[2, "Chisq diff"], 64.56, .5),
  v("RQ1: Wald test a, p",                  rq1$wald$p.value[1], .809, .01),
  v("RQ1: scalar, chi-square diff (df 19)", rq1$invariance$chisq_diff[3], 22.03, .5),
  v("RQ1: latent d, EI (no vs yes)",        rq1$latent_d["d", "EI"], -.374, .01),
  v("RQ1: latent d, ESE (no vs yes)",       rq1$latent_d["d", "ESE"], -.36, .01),
  v("RQ2: Wald test a, chi-square",         rq2$wald$stat[1], 3.79, .05),
  v("RQ2: Wald test a, p",                  rq2$wald$p.value[1], .051, .005),
  v("RQ2: scalar, chi-square diff (df 19)", rq2$invariance$chisq_diff[3], 51.32, .5),
  v("RQ2: latent d, EI (higher vs lower)",  rq2$latent_d["d", "EI"], -.183, .01),
  v("RQ2: latent d, EI, p",                 rq2$latent_d["p", "EI"], .141, .01),
  v("RQ2: latent d, ESE (higher vs lower)", rq2$latent_d["d", "ESE"], -.38, .01),
  v("RQ2: latent d, ENTI (higher vs lower)",rq2$latent_d["d", "ENTI"], -.24, .01),
  v("Hadath vs Tripoli: Wald test a, p",    w_ht$p.value, .081, .005))
rownames(verification) <- NULL
verification
table(verification$status)         # ideally: all PASS

tables$Verification <- verification


# =============================================================================
# PART 10. SAVE TABLES, FIGURE AND FULL OUTPUT  (seconds)
# =============================================================================

# 10a. All tables in one Excel file (one sheet per table)
names(tables) <- substr(names(tables), 1, 31)       # Excel sheet names: max 31 characters
write_xlsx(tables, "outputs/Results_tables.xlsx")

# 10b. Figure 1: the structural model with the estimates from YOUR run
draw_model <- function(fit, cfa_fit) {   # paths from the SEM, loadings from the CFA
  s  <- standardizedSolution(fit)
  g  <- function(l) sprintf("%.2f", s$est.std[s$label == l])
  pv <- function(l) s$pvalue[s$label == l]
  st <- function(l) ifelse(pv(l) < .001, "***", ifelse(pv(l) < .01, "**", ifelse(pv(l) < .05, "*", " (n.s.)")))
  sc <- standardizedSolution(cfa_fit)
  ld <- sc[sc$lhs == "EI" & sc$op == "=~", ]   # second-order loadings (Table S9)
  r2 <- inspect(fit, "r2")
  oval <- function(x, y, w, h, lab, cex = 1.1) {
    t <- seq(0, 2 * pi, length.out = 100)
    polygon(x + w / 2 * cos(t), y + h / 2 * sin(t), col = "white", border = "black", lwd = 1.5)
    text(x, y, lab, cex = cex, font = 2)
  }
  op <- par(mar = c(1, 1, 1, 1)); on.exit(par(op))
  plot.new(); plot.window(xlim = c(0, 100), ylim = c(0, 60))
  ys <- c(52, 42, 32, 22)
  for (i in 1:4) {
    arrows(22, 37 + (ys[i] - 37) * 0.25, 13.5, ys[i], length = 0.08, lwd = 1.2)
    oval(8, ys[i], 11, 6.5, ld$rhs[i], cex = 0.85)
    mx <- (22 + 13.5) / 2 + c(2.3, 0, 0, 2.3)[i]                 # label beside the arrow
    my <- (37 + (ys[i] - 37) * 0.25 + ys[i]) / 2 + c(0, 1.5, -1.5, 0)[i]
    text(mx, my, sub("^0", "", sprintf("%.2f", ld$est.std[i])), cex = 0.75)
  }
  oval(29, 37, 15, 10, "EI"); oval(55, 51, 16, 9.5, "ESE"); oval(84, 37, 16, 9.5, "ENTI")
  arrows(35.5, 40.5, 47.5, 48, length = 0.1, lwd = 1.5)
  arrows(63, 48, 76.5, 40.5, length = 0.1, lwd = 1.5)
  arrows(36.5, 36.5, 75.8, 36.5, length = 0.1, lwd = 1.5, lty = 2)
  text(38, 47, paste0("a = ", g("a"), st("a")), cex = 0.95)
  text(74, 47, paste0("b = ", g("b"), st("b")), cex = 0.95)
  text(56, 34, paste0("c' = ", g("c"), st("c")), cex = 0.95)
  text(55, 57.5, sprintf("R2 = %.2f", r2["ESE"]), cex = 0.85)
  text(84, 30, sprintf("R2 = %.2f", r2["ENTI"]), cex = 0.85)
  text(50, 16, paste0("Indirect effect a x b = ", g("ind"), st("ind"), "    Total effect = ", g("tot"), st("tot")), cex = 0.95)
  fm <- fitMeasures(fit, c("chisq.scaled", "df", "cfi.robust", "tli.robust", "rmsea.robust", "srmr"))
  text(50, 11, sprintf("Robust fit: chi2(%d) = %.2f, CFI = %.3f, TLI = %.3f, RMSEA = %.3f, SRMR = %.3f",
                       fm[2], fm[1], fm[3], fm[4], fm[5], fm[6]), cex = 0.8)
  text(50, 6, "Standardized estimates (MLR); EI loadings from the measurement model. Controls predicted EI, ESE and ENTI (not shown).", cex = 0.7, font = 3)
}
png("outputs/Figure_1_structural_model.png", width = 2400, height = 1400, res = 300)
draw_model(sem_final, cfa_final); dev.off()
pdf("outputs/Figure_1_structural_model.pdf", width = 10, height = 6)
draw_model(sem_final, cfa_final); dev.off()
draw_model(sem_final, cfa_final)   # also shows the figure in the Plots pane

# 10c. The full text output of the main models, for your records
sink("outputs/Full_output.txt")
cat("===== FINAL MEASUREMENT MODEL =====\n");  summary(cfa_final, fit.measures = TRUE, standardized = TRUE)
cat("\n===== FINAL STRUCTURAL MODEL =====\n"); summary(sem_final, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
cat("\n===== BOOTSTRAP (BCa) =====\n");          print(boot_ci)
cat("\n===== VERIFICATION =====\n");             print(verification)
cat("\n===== SOFTWARE VERSIONS =====\n");        print(sessionInfo())
sink()

# 10d. Save the fitted models, so you can reload them later without re-running
saveRDS(list(cfa_final = cfa_final, sem_final = sem_final, sem_boot = sem_boot),
        "outputs/fitted_models.rds")
# Later: models <- readRDS("outputs/fitted_models.rds"); summary(models$sem_final)

list.files("outputs")              # the files you have just created
# =============================================================================
# END OF SCRIPT
# =============================================================================
