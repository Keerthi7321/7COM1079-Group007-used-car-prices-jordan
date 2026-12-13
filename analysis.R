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

# Descriptive statistics 
describe <- function(x) {
  tibble(n = length(x), mean = mean(x), median = median(x), sd = sd(x),
         IQR = IQR(x), min = min(x), max = max(x))
}

desc_stats <- bind_rows(
  `Price (JOD)`      = describe(cars_ice$price_jod),   # dependent variable first
  `Engine size (CC)` = describe(cars_ice$engine_cc),
  .id = "variable"
) %>%
  mutate(across(where(is.numeric), ~ round(.x, 1)))

cat("\n DESCRIPTIVE STATISTICS \n")
print(as.data.frame(desc_stats))

# Skewness (base R formula) - shows how far each variable is from normal
skewness <- function(x) mean((x - mean(x))^3) / sd(x)^3
cat("\nSkewness - Price:", round(skewness(cars_ice$price_jod), 2),
    "| Engine size:", round(skewness(cars_ice$engine_cc), 2), "\n")

# Main plot - scatter plot of price vs engine size 
# A scatter plot is the appropriate plot for a correlation RQ: each point is
# one car, and the trend line shows the direction of the relationship.
# Price (dependent variable) is on the y-axis.
x_max <- max(cars_ice$engine_cc) * 1.10   # axes extend beyond the data
y_max <- max(cars_ice$price_jod) * 1.10

p_scatter <- ggplot(cars_ice, aes(x = engine_cc, y = price_jod)) +
  geom_point(aes(colour = turbo), alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              colour = "black", linewidth = 0.8) +
  scale_colour_manual(values = c(`FALSE` = "#1f77b4", `TRUE` = "#d62728"),
                      labels = c("Non-turbo", "Turbo"), name = "Engine type") +
  scale_x_continuous(breaks = seq(0, 7000, 1000), expand = c(0, 0)) +
  scale_y_continuous(labels = scales::comma, expand = c(0, 0)) +
  coord_cartesian(xlim = c(0, x_max), ylim = c(0, y_max)) +  # zoom, keeps all data
  labs(
    title    = "Used car prices against engine size in Jordan",
    subtitle = paste0("Petrol and hybrid cars, model years ", year_min, " to ",
                      year_max, " (n = ", nrow(cars_ice), ")\n",
                      "Black line = linear trend with 95% confidence interval"),
    x        = "Engine size (cubic centimetres, CC)",
    y        = "Price (Jordanian Dinar, JOD)",
    caption  = "Figure 1. Source: car_prices_jordan.csv"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(p_scatter)
ggsave("outputs/fig1_scatter_cc_vs_price.png", p_scatter,
       width = 8, height = 6, dpi = 300, bg = "white")


# Supplementary plot - histogram of price + normal curve 
# Required for a correlation RQ: shows the distribution of the variable and
# whether it is normal (justifies the choice of test).
price_mean <- mean(cars_ice$price_jod)
price_sd   <- sd(cars_ice$price_jod)

p_hist_price <- ggplot(cars_ice, aes(x = price_jod)) +
  geom_histogram(binwidth = 10000, boundary = 0,
                 fill = "#9ecae1", colour = "white") +
  # normal curve scaled to counts: density x n x bin width
  stat_function(fun = function(x) dnorm(x, price_mean, price_sd) *
                  nrow(cars_ice) * 10000,
                colour = "#d62728", linewidth = 1) +
  scale_x_continuous(limits = c(-20000, 280000), labels = scales::comma,
                     breaks = seq(0, 275000, 50000)) +
  labs(
    title    = "Distribution of used car prices in Jordan",
    subtitle = paste0("Model years ", year_min, " to ", year_max,
                      "\nRed curve = normal distribution with the same mean and SD"),
    x        = "Price (Jordanian Dinar, JOD)",
    y        = "Number of cars",
    caption  = "Figure 2. Bin width = 10,000 JOD"
  ) +
  theme_minimal(base_size = 12)

print(p_hist_price)
ggsave("outputs/fig2_hist_price.png", p_hist_price,
       width = 8, height = 6, dpi = 300, bg = "white")


# Optional extra plot - histogram of engine size 
cc_mean <- mean(cars_ice$engine_cc)
cc_sd   <- sd(cars_ice$engine_cc)

p_hist_cc <- ggplot(cars_ice, aes(x = engine_cc)) +
  geom_histogram(binwidth = 250, boundary = 0,
                 fill = "#a1d99b", colour = "white") +
  stat_function(fun = function(x) dnorm(x, cc_mean, cc_sd) *
                  nrow(cars_ice) * 250,
                colour = "#d62728", linewidth = 1) +
  scale_x_continuous(limits = c(0, 7000), breaks = seq(0, 7000, 1000)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title    = "Distribution of engine sizes of used cars in Jordan",
    subtitle = paste0("Model years ", year_min, " to ", year_max,
                      "\nRed curve = normal distribution with the same mean and SD"),
    x        = "Engine size (cubic centimetres, CC)",
    y        = "Number of cars",
    caption  = "Figure 3. Bin width = 250 CC"
  ) +
  theme_minimal(base_size = 12)

print(p_hist_cc)
ggsave("outputs/fig3_hist_cc.png", p_hist_cc,
       width = 8, height = 6, dpi = 300, bg = "white")

# Normality check (supports the choice of test) 
shapiro_price <- shapiro.test(cars_ice$price_jod)
shapiro_cc    <- shapiro.test(cars_ice$engine_cc)

cat("\n SHAPIRO-WILK NORMALITY TESTS \n")
print(shapiro_price)
print(shapiro_cc)

if (shapiro_price$p.value < alpha | shapiro_cc$p.value < alpha) {
  cat("At least one variable is NOT normally distributed (p <", alpha, ").\n")
  cat("Pearson's assumption of normality is violated, so the\n")
  cat("non-parametric Spearman's rank correlation is used.\n")
} else {
  cat("Both variables look normal - Pearson would also be appropriate.\n")
}

#  Hypothesis test - Spearman's rank correlation 
spearman <- cor.test(cars_ice$price_jod, cars_ice$engine_cc,
                     method = "spearman", alternative = "two.sided",
                     exact = FALSE)   # exact = FALSE because of tied values

cat("\n SPEARMAN'S RANK CORRELATION (main test) \n")
print(spearman)

# Pearson for comparison only (not the main test)
pearson <- cor.test(cars_ice$price_jod, cars_ice$engine_cc,
                    method = "pearson", alternative = "two.sided")
cat("\n PEARSON CORRELATION (for comparison only) \n")
print(pearson)

# Decision on H0 and interpretation 
rho     <- unname(spearman$estimate)
p_value <- spearman$p.value

strength <- case_when(
  abs(rho) >= 0.7 ~ "strong",
  abs(rho) >= 0.4 ~ "moderate",
  abs(rho) >= 0.1 ~ "weak",
  TRUE            ~ "negligible"
)
direction <- if_else(rho > 0, "positive", "negative")

cat("\n DECISION \n")
cat("Spearman's rho =", round(rho, 3), "\n")
cat("p-value        =", format.pval(p_value, digits = 3, eps = 1e-16), "\n")
cat("n              =", nrow(cars_ice), "\n")
cat("Effect         =", strength, direction, "correlation\n\n")

if (p_value < alpha) {
  cat("p <", alpha, "-> REJECT H0.\n")
  cat("There is a statistically significant", strength, direction,
      "correlation\nbetween the price of used cars in Jordan",
      paste0("(model years ", year_min, " to ", year_max, ")"),
      "and engine size.\n")
} else {
  cat("p >=", alpha, "-> DO NOT REJECT H0.\n")
  cat("There is no statistically significant correlation between the\n",
      "price of used cars in Jordan and engine size.\n")
}

cat("\nAnalysis finished:", format(Sys.time()), "\n")
sink()
