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


# Electric cars are listed as 0 CC - they have no engine displacement,
# so they cannot be included in an engine-size analysis.
n_electric <- sum(cars$engine_cc == 0, na.rm = TRUE)
n_missing  <- sum(is.na(cars$engine_cc) | is.na(cars$price_jod))

# Data-entry error: an engine below 600 CC is not realistic for a car
# (e.g. "BMW 5 Series 2000" is listed as "4 CC"), so such rows are removed.
implausible <- cars %>% filter(engine_cc > 0, engine_cc < 600)
cat("\nImplausible engine sizes removed:\n")
print(as.data.frame(select(implausible, Model, Power, Price)))

cars_ice <- cars %>%
  filter(!is.na(engine_cc), !is.na(price_jod), engine_cc >= 600)

cat("\n CLEANING SUMMARY \n")
cat("Total cars in dataset          :", nrow(cars), "\n")
cat("Electric cars removed (0 CC)   :", n_electric, "\n")
cat("Rows with missing CC/price     :", n_missing, "\n")
cat("Implausible CC (< 600) removed :", nrow(implausible), "\n")
cat("Cars used in the analysis      :", nrow(cars_ice), "\n")
cat("Model years covered            :", min(cars_ice$year, na.rm = TRUE), "-",
    max(cars_ice$year, na.rm = TRUE), "\n")
cat("Number of brands               :", n_distinct(cars_ice$brand), "\n")

# Period covered: number of cars per model year
year_min <- min(cars_ice$year, na.rm = TRUE)
year_max <- max(cars_ice$year, na.rm = TRUE)
cat("\nCars per model year:\n")
print(table(cars_ice$year))
