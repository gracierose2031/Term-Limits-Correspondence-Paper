
scripts <- list.files(here::here("Code"), pattern = "^[0-9]{2}_.*\\.R$")
scripts <- sort(setdiff(scripts, "00_setup.R"))

for (s in scripts) {
  message("\n==== Running ", s, " ====")
  source(here::here("Code", s))
}

message("\nDone. Ran ", length(scripts), " scripts: ", paste(scripts, collapse = ", "))

