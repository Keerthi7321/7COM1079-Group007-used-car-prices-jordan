# Setup 
library(tidyverse)

alpha     <- 0.05                      # significance level
data_file <- "car_prices_jordan.csv"   # dataset in the project folder
dir.create("outputs", showWarnings = FALSE)   # folder for saved plots

# Copy all printed results into Rscript.log (still shown in the console)
sink("Rscript.log", split = TRUE)
cat("Analysis started:", format(Sys.time()), "\n")
cat("R version:", R.version.string, "\n\n")


# Load and inspect the raw data 
cars_raw <- read_csv(data_file,
                     col_types   = cols(.default = col_character()),  # read all as text, convert ourselves
                     name_repair = "unique_quiet")

cat(" RAW DATA \n")
cat("Rows:", nrow(cars_raw), "| Columns:", ncol(cars_raw), "\n")
glimpse(cars_raw)
cat("\nMissing values per column:\n")
print(colSums(is.na(cars_raw)))
