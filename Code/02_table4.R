
source(here::here("Code", "00_setup.R"))

tl <- load_termlimited()

outcomes <- c("pct_floorvotes", "sponsored", "cmt_index")

models <- feols(
  c(pct_floorvotes, sponsored, cmt_index) ~ termlimited |
    sw(CandId + chamber_term, CandId + chamber_party_term),
  data = tl, cluster = ~CandId, ssc = reghdfe_ssc, fixef.rm = "none"
)

etable(models)

table4 <- lapply(seq_along(models), function(k) {
  m <- models[[k]]
  y <- all.vars(m$fml)[1]                    
  used <- tl[[y]][obs(m)]                    
  tibble(
    outcome      = y,
    fixed_effects = if ("chamber_party_term" %in% m$fixef_vars)
                      "Chamber-party-year" else "Chamber-year",
    estimate     = unname(coef(m)["termlimited"]),
    std_error    = unname(se(m)["termlimited"]),
    n            = nobs(m),
    legislators  = n_distinct(tl$CandId[obs(m)]),
    outcome_mean = mean(used),
    outcome_sd   = sd(used)
  )
}) |> bind_rows()

print(table4)

published <- tribble(
  ~outcome,         ~fixed_effects,       ~estimate, ~std_error, ~n,    ~legislators,
  "pct_floorvotes", "Chamber-year",       -2.70,     0.53,       11109, 4642,
  "pct_floorvotes", "Chamber-party-year", -2.63,     0.53,       11109, 4642,
  "sponsored",      "Chamber-year",       -1.63,     0.77,       16727, 6207,
  "sponsored",      "Chamber-party-year", -1.34,     0.70,       16727, 6207,
  "cmt_index",      "Chamber-year",       -0.31,     0.06,       16255, 6123,
  "cmt_index",      "Chamber-party-year", -0.30,     0.05,       16255, 6123
)

check <- table4 |>
  inner_join(published, by = c("outcome", "fixed_effects"),
             suffix = c("", "_paper")) |>
  mutate(ok = round(estimate, 2) == estimate_paper &
              round(std_error, 2) == std_error_paper &
              n == n_paper & legislators == legislators_paper)

if (nrow(check) == 6 && all(check$ok)) {
  message("Table 4 replicates: all numbers match the published table.")
} else {
  warning("Table 4 does NOT fully match the published table. Rows that differ:")
  print(filter(check, !ok))
}

write_csv(table4, here("Output", "Tables", "table4.csv"))
saveRDS(models, here("Output", "Tables", "table4_models.rds"))
