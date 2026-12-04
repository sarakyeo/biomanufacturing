# With two- and three-way interactions ---------------
m0r <- clean |> 
  select(support, female, defn, issue, risks, benefits, familiar, MCself) |> 
  na.omit() |> 
  lm(
    formula = risks ~ defn + issue + female + familiar + MCself +
      defn:issue + defn:familiar + issue:familiar +
      defn:issue:familiar
    )
m0r |> summ(center = TRUE)

m0b <- clean |> 
  select(support, female, defn, issue, risks, benefits, familiar, MCself) |> 
  na.omit() |> 
  lm(
    formula = benefits ~ defn + issue + female + familiar + MCself +
    defn:issue + defn:familiar + issue:familiar +
      defn:issue:familiar
  )
m0b |> summ(center = TRUE)

m1 <- clean |> 
  select(support, female, defn, issue, risks, benefits, familiar, MCself) |> 
  na.omit() |> 
  lm(
    formula = support ~ defn + issue + female + familiar + risks + benefits + MCself +
      defn:issue + defn:familiar + issue:familiar +
      defn:issue:familiar
      )
m1 |> summ(center = TRUE)

export_summs(m0r, m0b, m1,
             model.names = c("Risks", "Benefits", "Support"),
             number_format = 2,
             ci_level = .95,
             align = ".",
             stars = NULL,
             statistics = c("N" = "nobs",
                            "Adj. R-squared"= "adj.r.squared",
                            "F" = "statistic",
                            "df" = "df",
                            "p" = "p.value"),
             error_format = "({std.error}), {p.value}",
             error_pos = c("same"),
             coefs = c("(Intercept)" = "(Intercept)",
                       "Definition manipulation (complex)" = "defncomplex",
                       "Issue manipulation (makeup)" = "issuemakeup",
                       "Gender (female)" = "femalefemale",
                       "Perceived familiarity" = "familiar",
                       "Perceived ease" = "MCself",
                       "Perceived risks" = "risks",
                       "Perceived benefits" = "benefits",
                       "Definition × Issue" = "defncomplex:issuemakeup",
                       "Definition × Familiar" = "defncomplex:familiar",
                       "Issue × Familiar" = "issuemakeup:familiar",
                       "Definition × Issue × Familiar" = "defncomplex:issuemakeup:familiar"
                      ))|> 
        set_all_padding(0) |> 
        set_label("tab:OLS-model-supp") |> 
        set_caption("Unstandardized regression coefficients, standard errors (in parentheses), and p-values in the path model predicting support for biomanufacturing research.") |> 
        set_font_size(11) |> 
        print_latex() |> 
        capture.output(file = here::here("outputs", "tab-OLS-model-supp.tex"))


# Without interactions -----
m1r <- clean |> 
  select(support, female, defn, issue, risks, benefits, familiar, MCself) |> 
  na.omit() |> 
  lm(
    formula = risks ~ defn + issue + female + familiar + MCself
    )
m1r |> summ(center = TRUE)

m1b <- clean |> 
  select(support, female, defn, issue, risks, benefits, familiar, MCself) |> 
  na.omit() |> 
  lm(
    formula = benefits ~ defn + issue + female + familiar + MCself
  )
m1b |> summ(center = TRUE)

m2 <- clean |> 
  select(support, female, defn, issue, risks, benefits, familiar, MCself) |> 
  na.omit() |> 
  lm(
    formula = support ~ defn + issue + female + familiar + risks + benefits + MCself
      )
m2 |> summ(center = TRUE)

export_summs(m1r, m1b, m2,
             model.names = c("Risks", "Benefits", "Support"),
             number_format = 2,
             ci_level = .95,
             align = ".",
             stars = NULL,
             statistics = c("N" = "nobs",
                            "Adj. R-squared"= "adj.r.squared",
                            "F" = "statistic",
                            "df" = "df",
                            "p" = "p.value"),
             error_format = "({std.error}), {p.value}",
             error_pos = c("same"),
             coefs = c("(Intercept)" = "(Intercept)",
                       "Definition manipulation (complex)" = "defncomplex",
                       "Issue manipulation (makeup)" = "issuemakeup",
                       "Gender (female)" = "femalefemale",
                       "Perceived familiarity" = "familiar",
                       "Perceived ease" = "MCself",
                       "Perceived risks" = "risks",
                       "Perceived benefits" = "benefits"
                      )) |> 
        set_all_padding(0) |> 
        set_label("tab:OLS-model") |> 
        set_caption("Unstandardized regression coefficients, standard errors (in parentheses), and p-values in the path model predicting support for biomanufacturing research.") |> 
        set_font_size(11) |> 
        print_latex() |> 
        capture.output(file = here::here("outputs", "tab-OLS-model.tex"))

# With two-way interactions -------------
m0r <- clean |> 
  select(support, female, defn, issue, risks, benefits, familiar, MCself) |> 
  na.omit() |> 
  lm(
    formula = risks ~ defn + issue + female + familiar + MCself +
      defn:issue + defn:familiar + issue:familiar
    )
m0r |> summ(center = TRUE)

m0b <- clean |> 
  select(support, female, defn, issue, risks, benefits, familiar, MCself) |> 
  na.omit() |> 
  lm(
    formula = benefits ~ defn + issue + female + familiar + MCself +
    defn:issue + defn:familiar + issue:familiar
  )
m0b |> summ(center = TRUE)

m1 <- clean |> 
  select(support, female, defn, issue, risks, benefits, familiar, MCself) |> 
  na.omit() |> 
  lm(
    formula = support ~ defn + issue + female + familiar + risks + benefits + MCself +
      defn:issue + defn:familiar + issue:familiar
      )
m1 |> summ(center = TRUE)

export_summs(m0r, m0b, m1,
             model.names = c("Risks", "Benefits", "Support"),
             number_format = 2,
             ci_level = .95,
             align = ".",
             stars = NULL,
             statistics = c("N" = "nobs",
                            "Adj. R-squared"= "adj.r.squared",
                            "F" = "statistic",
                            "df" = "df",
                            "p" = "p.value"),
             error_format = "({std.error}), {p.value}",
             error_pos = c("same"),
             coefs = c("(Intercept)" = "(Intercept)",
                       "Definition manipulation (complex)" = "defncomplex",
                       "Issue manipulation (makeup)" = "issuemakeup",
                       "Gender (female)" = "femalefemale",
                       "Perceived familiarity" = "familiar",
                       "Perceived ease" = "MCself",
                       "Perceived risks" = "risks",
                       "Perceived benefits" = "benefits",
                       "Definition × Issue" = "defncomplex:issuemakeup",
                       "Definition × Familiar" = "defncomplex:familiar",
                       "Issue × Familiar" = "issuemakeup:familiar"
                      ))|> 
        set_all_padding(0) |> 
        set_label("tab:OLS-model-suppB") |> 
        set_caption("Unstandardized regression coefficients, standard errors (in parentheses), and p-values in the path model predicting support for biomanufacturing research.") |> 
        set_font_size(11) |> 
        print_latex() |> 
        capture.output(file = here::here("outputs", "tab-OLS-model-suppB.tex"))

# Send Mike this table.


# 4-Dec-26 revisions: OLS regression with defn x issue interaction -----
m0r <- clean |> 
  select(support, female, defn, issue, risks, benefits, familiar, MCself) |> 
  na.omit() |> 
  lm(
    formula = risks ~ defn + issue + female + familiar + MCself +
      defn:issue
    )
m0r |> summ(digits = 3)

m0b <- clean |> 
  select(support, female, defn, issue, risks, benefits, familiar, MCself) |> 
  na.omit() |> 
  lm(
    formula = benefits ~ defn + issue + female + familiar + MCself +
    defn:issue
  )
m0b |> summ(digits = 3)

m1 <- clean |> 
  select(support, female, defn, issue, risks, benefits, familiar, MCself) |> 
  na.omit() |> 
  lm(
    formula = support ~ defn + issue + female + familiar + risks + benefits + MCself +
      defn:issue
      )
m1 |> summ(digits = 3)

export_summs(m0r, m0b, m1,
             model.names = c("Risks", "Benefits", "Support"),
             number_format = 2,
             ci_level = .95,
             align = ".",
             stars = NULL,
             statistics = c("N" = "nobs",
                            "Adj. R-squared"= "adj.r.squared",
                            "F" = "statistic",
                            "df" = "df",
                            "p" = "p.value"),
             error_format = "({std.error}), {p.value}",
             error_pos = c("same"),
             coefs = c("(Intercept)" = "(Intercept)",
                       "Definition manipulation (complex)" = "defncomplex",
                       "Issue manipulation (makeup)" = "issuemakeup",
                        "Definition × Issue" = "defncomplex:issuemakeup",
                       "Gender (female)" = "femalefemale",
                       "Perceived familiarity" = "familiar",
                       "Perceived difficulty" = "MCself",
                       "Perceived risks" = "risks",
                       "Perceived benefits" = "benefits"
                      ))|> 
        set_all_padding(0) |> 
        set_label("tab:OLS-model_4-Dec") |> 
        set_caption("Unstandardized regression coefficients, standard errors (in parentheses), and p-values in the path model predicting support for biomanufacturing research.") |> 
        set_font_size(11) |> 
        print_latex() |> 
        capture.output(file = here::here("outputs", "tab-OLS-model_4-Dec.tex"))

# 4-Dec-26: Send Mike this table to replace Table 1.