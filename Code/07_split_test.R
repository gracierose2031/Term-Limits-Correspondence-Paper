
source(here::here("Code", "00_setup.R"))

tl <- load_termlimited()
flags <- read_csv(here("Data", "Derived", "termedout_flags.csv"),
                  show_col_types = FALSE)

runner_ids <- flags$CandId[flags$ran_other_chamber]

tl <- tl |>
  mutate(ran      = as.numeric(CandId %in% runner_ids),
         tl_leave = termlimited * (1 - ran),
         tl_run   = termlimited * ran,
         tl_x_ran = termlimited * ran)

cat("Termed-out rows in the main sample:",
    sum(tl$termlimited == 1 & !is.na(tl$pc1)),
    " of which runners:", sum(tl$tl_run == 1 & !is.na(tl$pc1)), "\n")

outcomes <- c("pc1", "pct_floorvotes", "sponsored", "cmt_index")

by_group <- feols(c(pc1, pct_floorvotes, sponsored, cmt_index) ~
                    tl_leave + tl_run | CandId + chamber_term,
                  data = tl, cluster = ~CandId, ssc = reghdfe_ssc,
                  fixef.rm = "none")
etable(by_group)

gap_models <- feols(c(pc1, pct_floorvotes, sponsored, cmt_index) ~
                      termlimited + tl_x_ran | CandId + chamber_term,
                    data = tl, cluster = ~CandId, ssc = reghdfe_ssc,
                    fixef.rm = "none")
etable(gap_models)

gap_party <- feols(pc1 ~ termlimited + tl_x_ran | CandId + chamber_party_term,
                   data = tl, cluster = ~CandId, ssc = reghdfe_ssc,
                   fixef.rm = "none")
gap_senior <- feols(pc1 ~ termlimited + tl_x_ran + log(terms_in_office) |
                      CandId + chamber_term,
                    data = tl, cluster = ~CandId, ssc = reghdfe_ssc,
                    fixef.rm = "none")
etable(gap_models[[1]], gap_party, gap_senior,
       headers = c("Main", "Chamber-party-year FE", "Log seniority"))

collect <- function(models, terms, label) {
  lapply(seq_along(models), function(k) {
    m <- models[[k]]
    tibble(spec = label, outcome = all.vars(m$fml)[1], term = terms,
           estimate = unname(coef(m)[terms]), std_error = unname(se(m)[terms]),
           p_value = unname(pvalue(m)[terms]), n = nobs(m))
  }) |> bind_rows()
}

split_results <- bind_rows(
  collect(by_group,   c("tl_leave", "tl_run"),     "by group"),
  collect(gap_models, c("termlimited", "tl_x_ran"), "gap"),
  collect(list(gap_party),  c("termlimited", "tl_x_ran"), "gap, chamber-party-year FE"),
  collect(list(gap_senior), c("termlimited", "tl_x_ran"), "gap, log seniority")
)
print(split_results, n = Inf)
write_csv(split_results, here("Output", "Tables", "split_test.csv"))

main_gap <- filter(split_results, spec == "gap", outcome == "pc1",
                   term == "tl_x_ran")
ci <- main_gap$estimate + c(-1.96, 1.96) * main_gap$std_error
cat(sprintf("\nGap (runners minus leavers): %.3f (SE %.3f), 95%% CI [%.3f, %.3f]\n",
            main_gap$estimate, main_gap$std_error, ci[1], ci[2]))
cat(sprintf("Real SE %.3f vs simulated SE ~0.046. Gap detectable 80%% of the time with the real SE: about %.2f\n",
            main_gap$std_error, 2.8 * main_gap$std_error))

expected <- c(leave = -0.254, run = -0.189, gap = 0.064, gap_se = 0.061)
got <- c(
  leave  = filter(split_results, spec == "by group", outcome == "pc1", term == "tl_leave")$estimate,
  run    = filter(split_results, spec == "by group", outcome == "pc1", term == "tl_run")$estimate,
  gap    = main_gap$estimate,
  gap_se = main_gap$std_error
)
if (all(abs(got - expected) < 0.002)) {
  message("Split test matches the expected values.")
} else {
  warning("Split test numbers differ from expected. Compare the printouts above.")
}
