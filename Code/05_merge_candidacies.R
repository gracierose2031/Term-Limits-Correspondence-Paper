
source(here::here("Code", "00_setup.R"))

tl <- load_termlimited()

raw_path     <- here("Data", "Raw", "185slers1967to2016_20180529.dta")
extract_path <- here("Data", "Derived", "termedout_later_candidacies.csv")

termed_out <- tl |>
  filter(termlimited == 1) |>
  mutate(term_length = as.numeric(substr(term, 6, 9)) -
                       as.numeric(substr(term, 1, 4)) + 1) |>
  group_by(CandId) |>
  slice_max(year, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(CandId, state, chamber, final_term_election = year, term_length)

if (file.exists(raw_path)) {
  elections <- read_dta(raw_path,
                        col_select = c(candid, year, sen, etype, outcome)) |>
    zap_labels() |>
    filter(!is.na(candid)) |>
    mutate(race_chamber = if_else(sen == 1, "senate", "house"))

  later <- elections |>
    inner_join(termed_out, by = c("candid" = "CandId")) |>
    filter(year > final_term_election) |>
    select(CandId = candid, state, chamber, final_term_election, term_length,
           race_year = year, race_chamber, etype, outcome)

  write_csv(later, extract_path)
  message("Saved extract with ", nrow(later), " later candidacies to Data/Derived/.")
} else {
  message("Raw election file not found; using the saved extract in Data/Derived/.")
  later <- read_csv(extract_path, show_col_types = FALSE)
}

flags <- later |>
  mutate(next_election = (race_year - final_term_election) <= term_length,
         other_chamber = race_chamber != chamber) |>
  group_by(CandId) |>
  summarise(
    ran_other_chamber    = any(other_chamber & next_election),
    returned_same_chamber = any(!other_chamber),
    .groups = "drop"
  )

termed_out <- termed_out |>
  left_join(flags, by = "CandId") |>
  mutate(across(c(ran_other_chamber, returned_same_chamber),
                ~ coalesce(.x, FALSE)))

write_csv(termed_out, here("Data", "Derived", "termedout_flags.csv"))

overall <- termed_out |>
  summarise(legislators = n(),
            share_other_chamber = mean(ran_other_chamber),
            share_returned_same = mean(returned_same_chamber),
            ran_other_chamber = sum(ran_other_chamber))
print(overall)

by_state <- termed_out |>
  group_by(state) |>
  summarise(legislators = n(),
            share_other_chamber = mean(ran_other_chamber),
            share_returned_same = mean(returned_same_chamber),
            .groups = "drop") |>
  arrange(desc(share_other_chamber))
print(by_state, n = Inf)

write_csv(overall,  here("Output", "Tables", "running_share_overall.csv"))
write_csv(by_state, here("Output", "Tables", "running_share_by_state.csv"))

print(filter(by_state, state %in% c("CA", "OK")))

tl_split <- tl |>
  mutate(termlimited_x_ok = termlimited * (state == "OK"),
         termlimited_x_ca = termlimited * (state == "CA"))

a3_split <- feols(pc1 ~ termlimited + termlimited_x_ok + termlimited_x_ca |
                    CandId + chamber_term,
                  data = tl_split, cluster = ~CandId, ssc = reghdfe_ssc,
                  fixef.rm = "none")
etable(a3_split)

ca_ok_split <- tibble(term = names(coef(a3_split)),
                      estimate = unname(coef(a3_split)),
                      std_error = unname(se(a3_split)))
write_csv(ca_ok_split, here("Output", "Tables", "ca_ok_split.csv"))

ok <- overall$legislators == 2255 &&
      overall$ran_other_chamber == 372 &&
      round(ca_ok_split$estimate[ca_ok_split$term == "termlimited_x_ok"], 2) == -0.11 &&
      round(ca_ok_split$estimate[ca_ok_split$term == "termlimited_x_ca"], 2) == -0.01

if (ok) {
  message("Merge checks out: 372 of 2,255 termed-out legislators (16.5%) ran ",
          "for the other chamber at the next election.")
} else {
  warning("Numbers differ from the expected values. Compare the printouts above.")
}

