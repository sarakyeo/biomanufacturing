# Table 2: indirect effects of the manipulations on support, via perceived
# risks and perceived benefits. Parallel mediation with bootstrapped CIs.
# Not yet run on any data.

library(lavaan)   # install.packages("lavaan") if needed

## 1. Data requirements -----------------------------------------------------
# Before running, have a data frame named d with these numeric variables:
#   complex    0 = simple definition, 1 = complex
#   makeup     0 = fabrics, 1 = makeup
#   cxm        complex multiplied by makeup
#   female     1 = female, 0 = otherwise (missing stays NA, not 0)
#   familiar   perceived familiarity, 1-7
#   difficult  perceived difficulty for the respondent, 1-7
#   risk       perceived risks, 1-7
#   benefit    perceived benefits, 1-7
#   support    average of the three support items, 1-7
# Code nonresponse as NA (not blank, text, or values such as -99).
# lavaan drops incomplete cases by default; the manuscript reports N = 1179.

## 2. Model B: with Definition x Issue -------------------------------------
model_B <- '
  risk    ~ a1*complex + a2*makeup + a3*cxm + female + familiar + difficult
  benefit ~ d1*complex + d2*makeup + d3*cxm + female + familiar + difficult
  support ~ b1*risk + b2*benefit + complex + makeup + cxm +
            female + familiar + difficult
  risk ~~ benefit

  # Indirect effects of definition (fabrics) and issue (simple definition)
  risk_definition    := a1*b1
  risk_issue         := a2*b1
  benefit_definition := d1*b2
  benefit_issue      := d2*b2
'
set.seed(20261204)
fit_B <- sem(model_B, data = d, se = "bootstrap", bootstrap = 10000)

# Percentile 95% CIs; keep only the indirect effects for Table 2
pe <- parameterEstimates(fit_B, boot.ci.type = "perc", level = 0.95)
table2_B <- pe[pe$op == ":=", c("label", "est", "se", "ci.lower", "ci.upper")]
print(table2_B)
write.csv(table2_B, "table2_interaction.csv", row.names = FALSE)

# Path coefficients and R-squared, to check against Table 1
summary(fit_B, rsquare = TRUE)