# Structural-equation-model-for-metacognitive-skills-and-well-being

#import and load following libraries
library(lavaan)
library(ggplot2)
library(semPlot)
library(igraph)
library(tidySEM)

#dimensions of each variable

Meta =~ Factor.1 + Factor.2 + Factor.3 + Factor.4
Wellbeing =~ Pmean + Emean + Rmean + Mmean + Amean + HAP

#fit SEM for wellbeing (perma) and metacognition

semod <- 'Meta =~ Factor.1 + Factor.2 + Factor.3 + Factor.4
Wellbeing =~ Pmean + Emean + Rmean + Mmean + Amean + HAP
Meta ~ Wellbeing'

fit <- sem(semod, data = semod210721)
summary(fit, fit.measures = TRUE, standardized=TRUE)
semPaths(fit, "std")
graph_sem(model = fit, rows = 4)
inspect(fit, "r2")

#plot graph for SEM Option A
lay = get_layout("", "", "Factor.1", "Factor.2", "Factor.3", "Factor.4", "", "",
                 "P.total", "E.total", "R.total", "M.Total", "A.Total", "Happiness",
                 rows = 2)
graph_sem(fit, layout = lay)

#plot graph for SEM Option B

semPaths(
  fit,
  what = "path",              # Draws neutral monochrome paths instead of green/red
  whatLabels = "std",         # Still displays standardized estimates
  edge.color = "black",       # Makes edges pure black instead of default dark gray
  color = "white",            # Keeps node backgrounds clean white with black borders
  layout = "tree2",
  rotation = 2,
  residuals = TRUE

#plot graph for SEM Option C
  semPaths(
  fit,
  what = "std",
  whatLabels = "std",
  edge.color = "black",       # Overrides the default green/red edge colors
  edge.label.color = "black", # Ensures path numbers are solid black
  fade = FALSE,               # Prevents weak paths from fading to light gray
  layout = "tree2",
  rotation = 2,
  residuals = FALSE
)

#plot graph for SEM Option D
  semPaths(
  fit,
  what = "std",               # Color/width of edges based on standardized estimates
  whatLabels = "std",         # Display standardized parameter values on paths
  layout = "tree",            # Hierarchical tree layout
  edge.label.cex = 0.8,       # Size of parameter numbers
  sizeMan = 7,                # Size of manifest (observed) variable boxes
  sizeLat = 10,               # Size of latent variable circles
  nCharNodes = 0              # Prevents automatic abbreviation of variable names
)
#plot graph for SEM Option E
  
#bootstrap the derived model

fit <- sem(semod, data = semod210721, se="bootstrap", bootstrap=5000)
parameterEstimates(fit, ci=TRUE, level=0.95, boot.ci.type="perc", standardized = TRUE)
set.seed(2026)
fitmeasures(fit,c("cfi","rmsea","srmr","tli"))

# Structural model (Multiple Causes / Gender Differences)
# Regress both latent variables on gender to test for mean differences

semod210721$Gender_num <- ifelse(semod210721$Gender == "Female", 2, 1)
semod <- 'Meta =~ Factor.1 + Factor.2 + Factor.3 + Factor.4
Wellbeing =~ Pmean + Emean + Rmean + Mmean + Amean + HAP
Gender_num ~ Meta
Gender_num ~ Wellbeing'
summary(fit, fit.measures = TRUE, standardized=TRUE, rsquare = TRUE)
semPaths(fit, "std")
graph_sem(model = fit, rows = 4)
inspect(fit, "r2")

# Structural model (Multiple Causes / Substance use Differences)
# Regress both latent variables on substance use to test for mean differences
Semod210721$Alcohol.Smoking_num <- ifelse(semod210721$Alcohol.Smoking == "Yes", 2, 1)
semod <- 'Meta =~ Factor.1 + Factor.2 + Factor.3 + Factor.4
Wellbeing =~ Pmean + Emean + Rmean + Mmean + Amean + HAP
Alcohol.Smoking_num ~ Meta
Alcohol.Smoking_num ~ Wellbeing'
fit <- sem(semod, data = semod210721, estimator = "MLR")

#check discriminant validity (heterotrait monotrait ratio)

htmt(semod, data = semod210721, htmt2 = T)
lavInspect(fit, what = "std")$lambda

#correlation
permasubscales <- semod210721[, c("Pmean", "Emean", "Rmean", "Mmean", "Amean", "HAP", 
                                  "Hmean", "Nmean", "LON")]
metasubscales <- semod210721[, c ("f1mean", "f2mean", "f3mean", "f4mean")]

cor_results <- corr.test(permasubscales, metasubscales, method = "pearson")

print(cor_results$p, digits = 3, scientific = F)
format(2.75e-03, scientific = F)
format(1.80e-01, scientif = F)
format(2.05e-01, scientif = F)
