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

# Clean and prepare variables 
cars <- cars_raw %>%
  select(Model, Property, Power, Price) %>%              # drop unnamed row-index column
  mutate(
    price_jod = parse_number(Price),                     # "6,900" -> 6900
    engine_cc = as.numeric(str_extract(Power, "\\d+")),  # "1500 CC\nTurbo" -> 1500
    turbo     = str_detect(Power, regex("turbo", ignore_case = TRUE)),
    year      = as.numeric(str_extract(Model, "\\d{4}$")),  # model year
    brand     = word(Model, 1)                           # manufacturer
  )
