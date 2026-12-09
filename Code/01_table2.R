
source(here::here("Code", "00_setup.R"))

tl <- load_termlimited()

m1 <- feols(pc1 ~ termlimited | CandId + chamber_term,
            data = tl, cluster = ~CandId, ssc = reghdfe_ssc,
            fixef.rm = "none")

m2 <- feols(pc1 ~ termlimited | CandId + chamber_party_term,
            data = tl, cluster = ~CandId, ssc = reghdfe_ssc,
            fixef.rm = "none")

etable(m1, m2)


summarise_model <- function(m, column) {
  used <- tl$pc1[obs(m)]          
  tibble(
    column      = column,
    estimate    = unname(coef(m)["termlimited"]),
    std_error   = unname(se(m)["termlimited"]),
    n           = nobs(m),
    legislators = n_distinct(tl$CandId[obs(m)]),
    outcome_mean = abs(mean(used)),
    outcome_sd   = sd(used)
  )
}

table2 <- bind_rows(
  summarise_model(m1, "(1) Chamber-year FE"),
  summarise_model(m2, "(2) Chamber-party-year FE")
)

print(table2)


published <- tibble(
  estimate = c(-0.24, -0.24), std_error = c(0.03, 0.03),
  n = c(11109, 11109), legislators = c(4642, 4642)
)

matches <- all(
  round(table2$estimate, 2)  == published$estimate,
  round(table2$std_error, 2) == published$std_error,
  table2$n           == published$n,
  table2$legislators == published$legislators
)

if (matches) {
  message("Table 2 replicates: all numbers match the published table.")
} else {
  warning("Table 2 does NOT match the published table. Compare the printout above.")
}


write_csv(table2, here("Output", "Tables", "table2.csv"))
saveRDS(list(m1 = m1, m2 = m2), here("Output", "Tables", "table2_models.rds"))
