
source(here::here("Code", "00_setup.R"))
library(ggplot2)

tl <- load_termlimited()
untreated <- tl |> filter(!is.na(pc1), termlimited == 0)

resid <- fixest::demean(untreated$pc1,
                        untreated[, c("CandId", "chamber_term")])[, 1]
n_obs <- nrow(untreated)
n_leg <- n_distinct(untreated$CandId)
n_ct  <- n_distinct(untreated$chamber_term)
sd_noise <- sqrt(sum(resid^2) / (n_obs - n_leg - n_ct))

sd_year <- untreated |>
  group_by(chamber_term) |> summarise(m = mean(pc1)) |> pull(m) |> sd()

leg_means <- untreated |> group_by(CandId) |> summarise(m = mean(pc1), k = n())
sd_talent <- sqrt(max(var(leg_means$m) - sd_noise^2 * mean(1 / leg_means$k) -
                      sd_year^2, 0))

calibration <- tibble(sd_talent, sd_year, sd_noise)
print(calibration)

write_csv(calibration, here("Output", "Tables", "sim_calibration.csv"))


limits      <- c(3, 3, 3, 3, rep(4, 8), 6, 6)
seats       <- 89
n_elections <- 9
p_exit      <- 0.28
share_run   <- 0.16

effect_leave <- -0.29


make_world2 <- function(effect_leave, effect_run) {
  out <- vector("list", length(limits) * n_elections)
  k <- 0
  next_id <- 0
  burn_in <- 8

  for (st in seq_along(limits)) {
    L <- limits[st]
    id     <- next_id + seq_len(seats); next_id <- next_id + seats
    served <- sample(0:(L - 1), seats, replace = TRUE)
    talent <- rnorm(seats, 0, sd_talent)
    runs   <- runif(seats) < share_run

    for (e in seq(-burn_in, n_elections - 1)) {
      served <- served + 1
      termed_out <- served == L
      shock <- rnorm(1, 0, sd_year)

      if (e >= 0) {
        effect <- ifelse(runs, effect_run, effect_leave)
        y <- talent + shock + rnorm(seats, 0, sd_noise) + effect * termed_out
        k <- k + 1
        out[[k]] <- data.frame(id = id, chamber_year = paste(st, e, sep = "_"),
                               y = y, termlimited = as.numeric(termed_out),
                               tl_x_ran = as.numeric(termed_out & runs))
      }

      leave <- termed_out | (runif(seats) < p_exit)
      n_new <- sum(leave)
      id[leave]     <- next_id + seq_len(n_new); next_id <- next_id + n_new
      served[leave] <- 0
      talent[leave] <- rnorm(n_new, 0, sd_talent)
      runs[leave]   <- runif(n_new) < share_run
    }
  }
  do.call(rbind, out)
}

example <- make_world2(effect_leave, effect_leave)
cat("Rows:", nrow(example),
    " Termed-out:", sum(example$termlimited),
    " Runners:", sum(example$tl_x_ran), "\n")

test_once <- function(gap) {
  d <- make_world2(effect_leave, effect_leave + gap)
  m <- feols(y ~ termlimited + tl_x_ran | id + chamber_year, data = d,
             cluster = ~id, ssc = reghdfe_ssc, fixef.rm = "none")
  c(estimate  = unname(coef(m)["tl_x_ran"]),
    std_error = unname(se(m)["tl_x_ran"]),
    p_value   = unname(pvalue(m)["tl_x_ran"]))
}

test_once(gap = 0.20)   

gaps   <- c(0, 0.05, 0.10, 0.15, 0.20, 0.30)
n_reps <- 300

draws <- lapply(gaps, function(g) {
  res <- t(replicate(n_reps, test_once(g)))
  data.frame(gap = g, res)
})
power_draws <- do.call(rbind, draws)
write_csv(power_draws, here("Output", "Tables", "sim_power_draws.csv"))

power_summary <- power_draws |>
  group_by(gap) |>
  summarise(mean_estimate  = mean(estimate),
            mean_std_error = mean(std_error),
            share_significant = mean(p_value < 0.05),
            .groups = "drop")
print(power_summary)
write_csv(power_summary, here("Output", "Tables", "sim_power_summary.csv"))

mdg <- power_summary |> filter(gap > 0, share_significant >= 0.80) |>
  summarise(min(gap)) |> pull()
cat("Smallest gap detected at least 80% of the time:", mdg, "\n")

fig_power <- ggplot(power_summary, aes(x = gap, y = share_significant)) +
  geom_hline(yintercept = 0.80, linetype = "dashed") +
  geom_hline(yintercept = 0.05, linetype = "dotted") +
  geom_line() + geom_point(size = 2) +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  labs(x = "True gap between runners and leavers (SD of productivity index)",
       y = "Share of tests that are significant (p < 0.05)") +
  theme_bw() + theme(panel.grid.minor = element_blank())

ggsave(here("Output", "Figures", "sim_power.pdf"), fig_power, width = 6, height = 4)
ggsave(here("Output", "Figures", "sim_power.png"), fig_power, width = 6, height = 4, dpi = 300)
