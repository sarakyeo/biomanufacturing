# Load packages ------------------------------
library(tidyverse)
library(weights)
library(rstatix)
library(summarytools)
library(psych)
library(jtools)
library(interactions)
library(stargazer)
library(huxtable)
library(gtsummary)
library(kableExtra)
library(gridExtra)
library(labelled)
library(srvyr)
library(tidyLPA)
library(factoextra)
library(FactoClass)


# Functions ----------------
var_recode <- function(vars, data) {
data |>
        mutate(across({{ vars }},
                .fns = parse_number,
                .names = "{.col}c"
        ))
}

var_remove <- function(vars, data) {
data |>
        mutate(across({{ vars }},
                .fns = ~ replace(
                        .,
                        . > 10,
                        NA_real_
                ),
                .names = "{.col}c"
        ))
}

# Note that we can check on the quotas that were set here:
# https://humutah.co1.qualtrics.com/public-quotas?SID=SV_5p9psOlIfGsvhgW

# I will just check the randomization

# Read data into R -----
biomade <- readxl::read_excel(
  here::here(
    "data",
    "waste-type_BioMADE-data_soft-launch.xlsx"
  )
)

biomade <- biomade[-c(1, 1), ] # remove first row

# Check Consent and US residency -----
biomade |> freq(Q2) # 47 consented, 2 did not
biomade |> freq(Q3) # 47 live in the US

# Demographic variables -----
## Age -----
biomade |> freq(Q7)
biomade <- biomade |> 
  mutate(yob = as.numeric(Q7))
biomade |> freq(yob)
biomade <- biomade |> 
  mutate(
    age = 2026 - yob
  )
biomade |> freq(age)
biomade |> descr(age) # M = 52.9, SD = 19.0

## Gender -----
biomade |> freq(Q8) # 23 female, 24 male
biomade <- biomade |> 
  mutate(
    female = case_when(
      Q8 == "Female" ~ "female",
      Q8 == "Male" ~ "not female"
    )
  )
biomade |> freq(female)

## Hispanic -----
biomade |> freq(Q9) # 42 Hispanic, 5 not Hispanic

## Race -----
biomade |> freq(Q10)
biomade <- biomade |> 
  mutate(
    white = case_when(
      Q10 == "White" ~ "White",
      Q10 != "White" ~ "non-White"
    )
  )
biomade |> freq(white) # 78.7% White

## Education -----
biomade |> freq(Q11)
biomade <- biomade |> 
  mutate(
    educ = case_when(
      Q11 == "Less than high school" ~ 1,
      Q11 == "High school graduate" ~ 2,
      Q11 == "Some college" ~ 3,
      Q11 == "2-year degree (e.g., associate degree)" ~ 4,
      Q11 == "4-year degree (e.g., bachelors degree)" ~ 5,
      Q11 == "Post-graduate degree (e.g., graduate school, JD, MD, PhD)" ~ 6
    )
  )
biomade |> 
  select(Q11, educ) |> 
  freq()
biomade |> descr(educ) # Median: Some college

## Income -----
biomade |> freq(Q12)
biomade <- biomade |> 
  mutate(
    income = case_when(
      Q12 == "Less than $25,000" ~ 1,
      Q12 == "$25,000 to $49,999" ~ 2,
      Q12 == "$50,000 to $74,999" ~ 3,
      Q12 == "$75,000 to $99,999" ~ 4,
      Q12 == "$100,000 to $124,999" ~ 5,
      Q12 == "$125,000 to $149,999" ~ 6,
      Q12 == "$150,000 to $174,999" ~ 7,
      Q12 == "$175,000 to $199,999" ~ 8,
      Q12 == "$200,000 or more" ~ 9
    )
  )
biomade |> 
  select(Q12, income) |> 
  freq()

# Create experimental conditions -----
biomade |> freq(`Q210_Page Submit`)
biomade |> freq(`Q29_Page Submit`)
biomade |> freq(`Q31_Page Submit`)
biomade |> freq(`Q33_Page Submit`)
biomade |> freq(`Q35_Page Submit`)
biomade |> freq(`Q37_Page Submit`)

biomade <- biomade |> 
  mutate(
    stim = case_when(
      `Q210_Page Submit` == `Q210_Page Submit` ~ "beer",
      `Q29_Page Submit` == `Q29_Page Submit` ~ "fuel",
      `Q31_Page Submit` == `Q31_Page Submit` ~ "food container",
      `Q33_Page Submit` == `Q33_Page Submit` ~ "pharma - weight loss",
      `Q35_Page Submit` == `Q35_Page Submit` ~ "pharma - cancer drugs",
      `Q37_Page Submit` == `Q37_Page Submit` ~ "pharma - antibiotics"
    )
  )
biomade |> freq(stim)

# Check randomization of demographics by stim -----
## Age -----
biomade |> 
  select(age, stim) |> 
  na.omit() |> 
  anova_test(age ~ stim) # ns

## Gender -----
biomade |> 
  select(female, stim) |> 
  na.omit() |> 
  table() |> 
  chisq.test() # ns

## Hispanic (Q9) -----
biomade |> 
  select(Q9, stim) |> 
  na.omit() |>
  table() |> 
  chisq.test() # ns

## Race -----
biomade |> 
  select(white, stim) |> 
  na.omit() |>
  table() |> 
  chisq.test() # ns

## Education -----
biomade |> 
  select(educ, stim) |> 
  na.omit() |>
  table() |> 
  chisq.test() # ns

## Income -----
biomade |> 
  select(income, stim) |> 
  na.omit() |> 
  table() |> 
  chisq.test() # ns

# Check randomization to DV sets -----
biomade <- biomade |> 
  mutate(
    DVset = case_when(
      Q42_1 == Q42_1 ~ "DVset 1",
      Q43_1 == Q43_1 ~ "DVset 2"
    )
  )
biomade |> freq(DVset)

## Age -----
biomade |> 
  select(age, DVset) |> 
  t_test(age ~ DVset) # ns

## Gender -----
biomade |> 
  select(female, DVset) |> 
  na.omit() |> 
  table() |> 
  chisq.test() # ns

## Hispanic (Q9) -----
biomade |> 
  select(Q9, DVset) |> 
  na.omit() |>
  table() |> 
  chisq.test() # ns

## Race -----
biomade |> 
  select(white, DVset) |> 
  na.omit() |>
  table() |> 
  chisq.test() # ns

## Education -----
biomade |> 
  select(educ, DVset) |> 
  na.omit() |>
  table() |> 
  chisq.test() # ns

## Income -----
biomade |> 
  select(income, DVset) |> 
  na.omit() |> 
  table() |> 
  chisq.test() # ns

