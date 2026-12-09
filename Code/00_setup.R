
library(here)    
library(haven)  
library(dplyr)   
library(fixest)  
library(readr)  

set.seed(60637) #same as author

dir.create(here("Output", "Tables"),  recursive = TRUE, showWarnings = FALSE)
dir.create(here("Output", "Figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("Data", "Derived"),   recursive = TRUE, showWarnings = FALSE)

load_termlimited <- function() {
  read_dta(here("Data", "Raw", "termlimited.dta")) |>
    zap_labels()
}

reghdfe_ssc <- ssc(adj = TRUE, fixef.K = "nested", cluster.adj = TRUE)
