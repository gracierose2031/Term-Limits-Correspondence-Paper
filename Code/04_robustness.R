
source(here::here("Code", "00_setup.R"))

tl <- load_termlimited() |>
  mutate(
    log_seniority = log(terms_in_office),
    ok_ca = as.numeric(state %in% c("OK", "CA")),
    termlimited_x_ok_ca = termlimited * ok_ca
  )

t3_c1 <- feols(pc1 ~ termlimited + log_seniority | CandId + chamber_term,
               data = tl, cluster = ~CandId, ssc = reghdfe_ssc, fixef.rm = "none")

t3_c2 <- feols(pc1 ~ termlimited | CandId + year + terms_in_office,
               data = tl, cluster = ~CandId, ssc = reghdfe_ssc, fixef.rm = "none")

t3_c3 <- feols(pc1 ~ termlimited | CandId + year + cohort_term,
               data = tl, cluster = ~CandId, ssc = reghdfe_ssc, fixef.rm = "none")

a3_c1 <- feols(pc1 ~ termlimited + lifelimitXtermlimited | CandId + chamber_term,
               data = tl, cluster = ~CandId, ssc = reghdfe_ssc, fixef.rm = "none")

a3_c4 <- feols(pc1 ~ termlimited + termlimited_x_ok_ca | CandId + chamber_term,
               data = tl, cluster = ~CandId, ssc = reghdfe_ssc, fixef.rm = "none")

etable(t3_c1, t3_c2, t3_c3, a3_c1, a3_c4)

tidy_model <- function(m, model_name) {
  tibble(
    model     = model_name,
    term      = names(coef(m)),
    estimate  = unname(coef(m)),
    std_error = unname(se(m)),
    n         = nobs(m)
  )
}

robustness <- bind_rows(
  tidy_model(t3_c1, "Table 3 (1) log seniority"),
  tidy_model(t3_c2, "Table 3 (2) seniority FE"),
  tidy_model(t3_c3, "Table 3 (3) cohort-year FE"),
  tidy_model(a3_c1, "Table A.3 (1) lifetime ban"),
  tidy_model(a3_c4, "Table A.3 (4) cumulative ban (CA, OK)")
)

print(robustness)

published <- tribble(
  ~model,                                  ~term,                   ~estimate_paper, ~std_error_paper,
  "Table 3 (1) log seniority",             "termlimited",           -0.23, 0.03,
  "Table 3 (2) seniority FE",              "termlimited",           -0.09, 0.03,
  "Table 3 (3) cohort-year FE",            "termlimited",           -0.09, 0.03,
  "Table A.3 (1) lifetime ban",            "termlimited",           -0.19, 0.04,
  "Table A.3 (1) lifetime ban",            "lifelimitXtermlimited", -0.13, 0.06,
  "Table A.3 (4) cumulative ban (CA, OK)", "termlimited",           -0.23, 0.03,
  "Table A.3 (4) cumulative ban (CA, OK)", "termlimited_x_ok_ca",   -0.07, 0.08
)

check <- robustness |>
  inner_join(published, by = c("model", "term")) |>
  mutate(ok = round(estimate, 2) == estimate_paper &
              round(std_error, 2) == std_error_paper &
              n == 11109)

if (nrow(check) == 7 && all(check$ok)) {
  message("Robustness results replicate: all 7 numbers match the published tables.")
} else {
  warning("Some robustness results do NOT match. Rows that differ:")
  print(filter(check, !ok))
}

write_csv(robustness, here("Output", "Tables", "robustness.csv"))
saveRDS(list(t3_c1 = t3_c1, t3_c2 = t3_c2, t3_c3 = t3_c3,
             a3_c1 = a3_c1, a3_c4 = a3_c4),
        here("Output", "Tables", "robustness_models.rds"))
