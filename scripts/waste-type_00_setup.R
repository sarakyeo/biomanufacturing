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
biomade <- readxl::read_excel(here::here("data", "waste-type_BioMADE-data_soft-launch.xlsx"))

biomade <- biomade[-c(1, 1), ] # remove first row

# Check Consent and US residency -----
