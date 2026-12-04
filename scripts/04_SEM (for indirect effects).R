# Table 2: indirect effects of the manipulations on support, via perceived
# risks and perceived benefits. Parallel mediation with bootstrapped CIs.
# Not yet run on any data.

library(lavaan)   # install.packages("lavaan") if needed

## 1. Data requirements -----------------------------------------------------
# Before running, have a data frame named d with these numeric variables:
d <- clean |> 
  select(support, risks, benefits, defn, issue, female, familiar, MCself)

#   defn    0 = simple definition, 1 = complex
d |> freq(defn)
d <- d |> 
  mutate(
    ndefn = case_when(
      defn == "simple" ~ 0,
      defn == "complex" ~ 1
      )
  )
d |> 
  select(defn, ndefn) |> 
  freq()

#   issue      0 = fabrics, 1 = makeup
d |> freq(issue)
d <- d |> 
  mutate(
    nissue = case_when(
      issue == "fabric" ~ 0,
      issue == "makeup" ~ 1
      )
  )
d |> 
  select(issue, nissue) |> 
  freq()

#   dxi        complex multiplied by makeup
d$dxi <- d$ndefn * d$nissue
d |> freq(dxi)

#   female     1 = female, 0 = otherwise (missing stays NA, not 0)
d |> freq(female)
d <- d |> 
  mutate(
    nfemale = case_when(
      female == "male" ~ 0,
      female == "female" ~ 1
    )
  )
d |> 
  select(female, nfemale) |> 
  freq()

#   familiar   perceived familiarity, 1-7
d |> freq(familiar)

#   difficult  perceived difficulty for the respondent, 1-7
d |> freq(MCself)

#   risks      perceived risks, 1-7
d |> freq(risks)

#   benefits   perceived benefits, 1-7
d |> freq(benefits)

#   support    average of the three support items, 1-7
d |> freq(support)

# Code nonresponse as NA (not blank, text, or values such as -99).

# lavaan drops incomplete cases by default; the manuscript reports N = 1179.

## 2. Model B: with Definition x Issue -------------------------------------
model_B <- '
  risks    ~ a1*ndefn + a2*nissue + a3*dxi + nfemale + familiar + MCself
  benefits ~ d1*ndefn + d2*nissue + d3*dxi + nfemale + familiar + MCself
  support ~ b1*risks + b2*benefits + ndefn + nissue + dxi +
            nfemale + familiar + MCself
  risks ~~ benefits

  # Indirect effects of definition (fabrics) and issue (simple definition)
  risk_defn     := a1*b1
  risk_issue    := a2*b1
  benefit_defn  := d1*b2
  benefit_issue := d2*b2
'
set.seed(20261204)
fit_B <- sem(model_B, data = d, se = "bootstrap", bootstrap = 10000)
# note that 10000 bootstrap samples took a substantial amount of time (maybe 10 min)
# might want to go with 5000 next time...

# Percentile 95% CIs; keep only the indirect effects for Table 2
pe <- parameterEstimates(fit_B, boot.ci.type = "perc", level = 0.95)
table2_B <- pe[pe$op == ":=", c("label", "est", "se", "ci.lower", "ci.upper")]
print(table2_B)
write.csv(table2_B, here::here("outputs", "table2_interaction.csv"), row.names = FALSE) # put this in Word doc for Mike

# Path coefficients and R-squared, to check against Table 1
summary(fit_B, rsquare = TRUE) 
# checked coefficients and they are accurate
