
source(here::here("Code", "00_setup.R"))
library(ggplot2)

tl <- load_termlimited()

panel_a <- tl |>
  filter(state %in% c("CA", "MI")) |>
  group_by(CandId) |> mutate(total_terms = n()) |> ungroup() |>
  filter(terms_in_office <= 3,
         year >= 1994, year <= 2012,
         !(terms_in_office == 3 & total_terms == 2),
         total_terms <= 3)

panel_b <- tl |>
  filter(permitted_terms == 4) |>
  group_by(CandId) |> mutate(total_terms = n()) |> ungroup() |>
  filter(terms_in_office <= 4,
         year >= 1994, year <= 2012,
         total_terms <= 4,
         terms_in_office <= total_terms)

binscatter_points <- function(d) {
  d |>
    filter(!is.na(pc1)) |>
    mutate(pc1 = (pc1 - mean(pc1)) / sd(pc1)) |>
    group_by(state) |>
    mutate(y = pc1 - mean(pc1),
           x = terms_in_office - mean(terms_in_office)) |>
    ungroup() |>
    mutate(y = y + mean(pc1),
           x = x + mean(terms_in_office)) |>
    group_by(total_terms, terms_in_office) |>
    summarise(x = mean(x), y = mean(y), n = n(), .groups = "drop")
}

points <- bind_rows(
  binscatter_points(panel_a) |> mutate(panel = "(a) Three-term term limits"),
  binscatter_points(panel_b) |> mutate(panel = "(b) Four-term term limits")
) |>
  mutate(group = factor(total_terms, levels = 1:4,
                        labels = c("Never reelected", "Reelected once",
                                   "Reelected twice", "Reelected 3x")))

print(points, n = Inf)

fig1 <- ggplot(points, aes(x = x, y = y, group = group,
                           colour = group, shape = group)) +
  geom_line() +
  geom_point(size = 2.5) +
  facet_wrap(~panel, scales = "free_x") +
  scale_x_continuous(breaks = 1:4) +
  labs(x = "Term in office", y = "Legislator productivity index",
       colour = "Legislators who are...", shape = "Legislators who are...") +
  theme_bw() +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom")

ggsave(here("Output", "Figures", "figure1.pdf"), fig1, width = 8, height = 3.75)
ggsave(here("Output", "Figures", "figure1.png"), fig1, width = 8, height = 3.75, dpi = 300)
write_csv(points, here("Output", "Tables", "figure1_points.csv"))

published <- tribble(
  ~panel,                        ~total_terms, ~terms_in_office, ~y_paper,
  "(a) Three-term term limits",  1, 1, -0.40,
  "(a) Three-term term limits",  2, 1, -0.09,
  "(a) Three-term term limits",  2, 2, -0.18,
  "(a) Three-term term limits",  3, 1,  0.05,
  "(a) Three-term term limits",  3, 2,  0.17,
  "(a) Three-term term limits",  3, 3, -0.05,
  "(b) Four-term term limits",   1, 1, -0.40,
  "(b) Four-term term limits",   2, 1, -0.20,
  "(b) Four-term term limits",   2, 2, -0.18,
  "(b) Four-term term limits",   3, 1, -0.10,
  "(b) Four-term term limits",   3, 2,  0.17,
  "(b) Four-term term limits",   3, 3, -0.02,
  "(b) Four-term term limits",   4, 1, -0.07,
  "(b) Four-term term limits",   4, 2,  0.29,
  "(b) Four-term term limits",   4, 3,  0.25,
  "(b) Four-term term limits",   4, 4, -0.03
)

check <- points |>
  inner_join(published, by = c("panel", "total_terms", "terms_in_office")) |>
  mutate(ok = abs(y - y_paper) < 0.01)

if (nrow(check) == 16 && all(check$ok)) {
  message("Figure 1 replicates: all 16 points match the published figure.")
} else {
  warning("Figure 1 does NOT fully match. Points that differ:")
  print(filter(check, !ok))
}
