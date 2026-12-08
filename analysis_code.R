# =============================================================================
# Emotional intelligence, entrepreneurial self-efficacy and entrepreneurial
# intention among business students in war-affected Lebanon
# Analysis code (R 4.3, lavaan 0.6-17, semTools 0.5-6)
# Data: data.csv (465 students, 39 variables; see README.txt for the codebook)
# =============================================================================
library(lavaan)
library(semTools)
set.seed(2026)

d <- read.csv("data.csv", fileEncoding = "UTF-8-BOM")

# Campus and war-exposure grouping ---------------------------------------------
d$campus <- with(d, ifelse(C5_B2 == 1, "Achrafieh", ifelse(C5_B3 == 1, "Tripoli",
                 ifelse(C5_B4 == 1, "Aley", ifelse(C5_B5 == 1, "Nabatiyeh",
                 ifelse(C5_B6 == 1, "Rashaya", "Hadath"))))))
d$exposure <- ifelse(d$campus %in% c("Hadath", "Nabatiyeh", "Rashaya"), "Higher", "Lower")

# Model syntax -----------------------------------------------------------------
measurement <- '
  SEA  =~ SEA1 + SEA2 + SEA3 + SEA4
  OEA  =~ OEA1 + OEA2 + OEA3 + OEA4
  UOE  =~ UOE1 + UOE2 + UOE3 + UOE4
  ROE  =~ ROE1 + ROE2 + ROE3 + ROE4
  ESE  =~ ESE1 + ESE2 + ESE3
  ENTI =~ ENTI1 + ENTI2 + ENTI3 + ENTI4 + ENTI5 + ENTI6
  EI   =~ SEA + OEA + UOE + ROE
'
# Residual covariances among the three commitment/effort intention items
enti_resid <- '
  ENTI1 ~~ ENTI2 + ENTI3
  ENTI2 ~~ ENTI3
'
controls <- "C1_FEB + C2_PFFR + C3_PEE + C4_Year + C6_Gender + C7_Age + C5_B2 + C5_B3 + C5_B4 + C5_B5 + C5_B6"
structural <- paste0('
  ESE  ~ a*EI
  ENTI ~ c*EI + b*ESE
  ESE  ~ ', controls, '
  ENTI ~ ', controls, '
  EI   ~ ', controls, '      # lets EI covary with background variables
  ind := a*b
  tot := c + a*b
')
robust_fit <- c("chisq.scaled", "df", "cfi.robust", "tli.robust", "rmsea.robust",
                "rmsea.ci.lower.robust", "rmsea.ci.upper.robust", "srmr")

# 1. Measurement model ---------------------------------------------------------
cfa_initial <- cfa(measurement, d, estimator = "MLR")
fitMeasures(cfa_initial, robust_fit)
modindices(cfa_initial, sort. = TRUE, maximum.number = 10)

cfa_final <- cfa(paste(measurement, enti_resid, sep = "\n"), d, estimator = "MLR")
fitMeasures(cfa_final, robust_fit)
standardizedSolution(cfa_final)[standardizedSolution(cfa_final)$op == "=~", ]
compRelSEM(cfa_final)          # composite reliability
AVE(cfa_final)                 # average variance extracted
reliabilityL2(cfa_final, "EI") # second-order omega
htmt('SEA =~ SEA1 + SEA2 + SEA3 + SEA4
      OEA =~ OEA1 + OEA2 + OEA3 + OEA4
      UOE =~ UOE1 + UOE2 + UOE3 + UOE4
      ROE =~ ROE1 + ROE2 + ROE3 + ROE4
      ESE =~ ESE1 + ESE2 + ESE3
      ENTI =~ ENTI1 + ENTI2 + ENTI3 + ENTI4 + ENTI5 + ENTI6', d)

# 2. Structural model (reported) -----------------------------------------------
final_model <- paste(measurement, enti_resid, structural, sep = "\n")
sem_final <- sem(final_model, d, estimator = "MLR")
fitMeasures(sem_final, robust_fit)
parameterEstimates(sem_final, standardized = TRUE)
inspect(sem_final, "r2")

# Bootstrapped indirect effect (5,000 resamples, BCa intervals)
sem_boot <- sem(final_model, d, estimator = "ML", se = "bootstrap", bootstrap = 5000)
pe <- parameterEstimates(sem_boot, boot.ci.type = "bca.simple", standardized = TRUE)
pe[pe$label %in% c("a", "b", "c", "ind", "tot"), ]

# 3. Robustness: restricted specification (EI unrelated to controls) ------------
restricted_model <- paste0(measurement, '
  ESE  ~ a*EI
  ENTI ~ c*EI + b*ESE
  ESE  ~ ', controls, '
  ENTI ~ ', controls, '
  ind := a*b
')
sem_restricted <- sem(restricted_model, d, estimator = "ML")
sem_unrestricted <- sem(paste(measurement, structural, sep = "\n"), d, estimator = "ML")
anova(sem_restricted, sem_unrestricted)  # chi-square difference, df = 11

# 4. Common method variance: single-factor model and equal-loading method factor -
items <- c(paste0("SEA", 1:4), paste0("OEA", 1:4), paste0("UOE", 1:4), paste0("ROE", 1:4),
           paste0("ESE", 1:3), paste0("ENTI", 1:6))
single <- cfa(paste0("G =~ ", paste(items, collapse = " + ")), d, estimator = "MLR")
fitMeasures(single, robust_fit)
base <- paste(measurement, enti_resid, 'ESE ~ a*EI
ENTI ~ c*EI + b*ESE
ind := a*b', sep = "\n")
method <- paste0("M =~ ", paste(paste0("lm*", items), collapse = " + "),
                 "\nM ~~ 0*EI + 0*SEA + 0*OEA + 0*UOE + 0*ROE + 0*ESE + 0*ENTI")
m_base <- sem(base, d, estimator = "MLR")
m_ulmc <- sem(paste(base, method, sep = "\n"), d, estimator = "MLR")
lavTestLRT(m_base, m_ulmc, method = "satorra.bentler.2001")
standardizedSolution(m_ulmc)[standardizedSolution(m_ulmc)$label %in% c("a", "b", "c", "ind"), ]

# 5. Contextual analyses (exploratory): invariance, paths and latent means -----
mg_paths <- '
  ESE  ~ c(a1, a2)*EI
  ENTI ~ c(c1, c2)*EI + c(b1, b2)*ESE
  ind1 := a1*b1
  ind2 := a2*b2
  dind := ind1 - ind2
'
mm <- paste(measurement, enti_resid, sep = "\n")
for (g in c("C2_PFFR", "exposure")) {
  configural <- cfa(mm, d, group = g, estimator = "MLR")
  metric     <- cfa(mm, d, group = g, estimator = "MLR", group.equal = "loadings")
  # Scalar: the second-order EI mean is fixed at zero so that the model is identified
  scalar     <- cfa(paste(mm, "EI ~ 0*1", sep = "\n"), d, group = g, estimator = "MLR",
                    group.equal = c("loadings", "intercepts"))
  # Scalar + equal first-order EI factor intercepts: needed to compare second-order EI means
  scalar_fo  <- cfa(paste(mm, "SEA + OEA + UOE + ROE ~ 0*1", "EI ~ c(0, NA)*1", sep = "\n"), d,
                    group = g, estimator = "MLR", group.equal = c("loadings", "intercepts"))
  print(lavTestLRT(configural, metric, scalar, scalar_fo, method = "satorra.bentler.2001"))
  print(sapply(list(configural, metric, scalar, scalar_fo), fitMeasures, fit.measures = robust_fit))
  # Structural paths under metric invariance, with Wald tests of equality
  mg <- sem(paste(mm, mg_paths, sep = "\n"), d, group = g, estimator = "MLR",
            group.equal = "loadings")
  print(parameterEstimates(mg, standardized = TRUE)[parameterEstimates(mg)$label %in%
        c("a1", "a2", "b1", "b2", "c1", "c2", "ind1", "ind2", "dind"), ])
  for (con in c("a1 == a2", "b1 == b2", "c1 == c2")) print(lavTestWald(mg, constraints = con))
  # Latent mean differences (group 1 fixed at zero), from the model with equal first-order intercepts
  print(parameterEstimates(scalar_fo)[parameterEstimates(scalar_fo)$op == "~1" &
        parameterEstimates(scalar_fo)$lhs %in% c("EI", "ESE", "ENTI"), ])
}
# Sensitivity: Hadath vs Tripoli only
dh <- subset(d, campus %in% c("Hadath", "Tripoli"))
mg_ht <- sem(paste(mm, mg_paths, sep = "\n"), dh, group = "campus", estimator = "MLR",
             group.equal = "loadings")
lavTestWald(mg_ht, constraints = "a1 == a2")
