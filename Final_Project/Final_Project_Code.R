
library(dplyr)
library(ggplot2)

options(width = 78)
theme_set(theme_minimal(base_size = 10))
dir.create("results", showWarnings = FALSE)

# ---- 1. Data: two Our World in Data tables, 2022 only ----------------------
# The two extracts are read from the same folder as this script. Any file that
# is missing is downloaded from the project's GitHub repository.

YEAR <- 2022L
co2_file    <- "owid_co2_2022.csv"
energy_file <- "owid_energy_2022.csv"

base <- paste0("https://raw.githubusercontent.com/AndrewMcRavey/",
               "AMStat184Fall2026HW/main/Final_Project/data/")

for (f in c(co2_file, energy_file)) {
  if (!file.exists(f)) {
    download.file(paste0(base, f), destfile = f, mode = "wb")
  }
}

co2_raw    <- read.csv(co2_file, stringsAsFactors = FALSE)
energy_raw <- read.csv(energy_file, stringsAsFactors = FALSE)

# Both files also contain aggregates (World, continents, income groups,
# ...). Real countries have a 3-letter ISO code.
is_country <- function(code) !is.na(code) & nchar(code) == 3

co2 <- co2_raw |>
  filter(is_country(iso_code)) |>
  transmute(iso_code, year = as.integer(year), co2_country = country,
            population, co2_per_capita)
energy <- energy_raw |>
  filter(is_country(iso_code)) |>
  transmute(iso_code, year = as.integer(year), energy_country = country,
            renewables_share_elec)

# ---- 2. Checks before joining ----------------------------------------------

co2_missing    <- sum(!complete.cases(co2))
energy_missing <- sum(!complete.cases(energy))

stopifnot(all(co2$year == YEAR), all(energy$year == YEAR),
          !anyDuplicated(co2$iso_code), !anyDuplicated(energy$iso_code),
          all(co2$co2_country != ""), all(energy$energy_country != ""),
          is.numeric(co2$co2_per_capita),
          is.numeric(energy$renewables_share_elec))

unmatched_co2 <- anti_join(co2, energy, by = c("iso_code", "year"))
unmatched_energy <- anti_join(energy, co2, by = c("iso_code", "year"))

joined <- inner_join(co2, energy, by = c("iso_code", "year"),
                     relationship = "one-to-one")
names_differ <- sum(joined$co2_country != joined$energy_country)

# ---- 3. Keep complete cases and build the two analysis variables -----------

excluded <- joined |>
  filter(is.na(co2_per_capita) | is.na(renewables_share_elec)) |>
  transmute(iso_code, year, country = co2_country,
            reason = "missing CO2 per capita or renewable share")

countries <- joined |>
  filter(!is.na(co2_per_capita), !is.na(renewables_share_elec)) |>
  transmute(iso_code, year, country = co2_country,
            renewables_pct = renewables_share_elec,
            co2_pc = co2_per_capita)

stopifnot(nrow(countries) > 0,
          all(countries$renewables_pct >= 0 & countries$renewables_pct <= 100),
          all(countries$co2_pc > 0),
          nrow(countries) + nrow(excluded) == nrow(joined))

audit <- data.frame(
  Check = c("Country records in CO2 / electricity tables",
            "Records with a missing selected value, CO2 / electricity",
            "Repeated country keys, CO2 / electricity",
            "Unmatched keys, CO2 / electricity",
            "Records after the one-to-one join",
            "Joined records whose two country names differ",
            "Records excluded (missing value) / retained"),
  Result = c(paste(nrow(co2), "/", nrow(energy)),
             paste(co2_missing, "/", energy_missing),
             "0 / 0",
             paste(nrow(unmatched_co2), "/", nrow(unmatched_energy)),
             as.character(nrow(joined)),
             as.character(names_differ),
             paste(nrow(excluded), "/", nrow(countries)))
)

# ---- 4. Descriptive summary --------------------------------------------------

summary_table <- data.frame(
  Variable = c("Renewable share of electricity (%)",
               "CO2 per person (tonnes)"),
  Minimum = c(min(countries$renewables_pct), min(countries$co2_pc)),
  Median  = c(median(countries$renewables_pct), median(countries$co2_pc)),
  Mean    = c(mean(countries$renewables_pct), mean(countries$co2_pc)),
  Maximum = c(max(countries$renewables_pct), max(countries$co2_pc))
)

# ---- 5. Model ----------------------------------------------------------------

fit_co2 <- lm(co2_pc ~ renewables_pct, data = countries)
fit_log <- lm(log10(co2_pc) ~ renewables_pct, data = countries)

countries <- countries |>
  mutate(fitted_co2_pc = fitted(fit_co2),
         residual = residuals(fit_co2))

model_metrics <- data.frame(
  Measure = c("Countries", "Intercept (tonnes per person)",
              "Slope per 1 pp renewable share (tonnes)",
              "Slope per 10 pp renewable share (tonnes)",
              "R-squared", "Training RMSE (tonnes per person)",
              "Pearson correlation",
              "R-squared, log10(CO2 per person) model"),
  Value = c(nrow(countries), unname(coef(fit_co2)[1]),
            unname(coef(fit_co2)[2]), unname(coef(fit_co2)[2]) * 10,
            summary(fit_co2)$r.squared, sqrt(mean(residuals(fit_co2)^2)),
            cor(countries$renewables_pct, countries$co2_pc),
            summary(fit_log)$r.squared)
)

largest_residuals <- countries |>
  arrange(desc(abs(residual))) |>
  slice_head(n = 3) |>
  select(country, renewables_pct, co2_pc, fitted_co2_pc, residual)

# Contrasting countries: the highest emitter, and two countries that get
# (almost) all of their electricity from renewables.
examples <- countries |>
  filter(iso_code %in% c("QAT", "ISL", "NPL")) |>
  arrange(desc(co2_pc)) |>
  select(iso_code, country, renewables_pct, co2_pc)
stopifnot(nrow(examples) == 3)

ex_val <- function(code, col) examples[[col]][examples$iso_code == code]

write.csv(audit, "results/data_checks.csv", row.names = FALSE)
write.csv(excluded, "results/exclusions.csv", row.names = FALSE)
write.csv(countries, "results/owid_joined_analysis.csv", row.names = FALSE)
write.csv(summary_table, "results/descriptive_summary.csv", row.names = FALSE)
write.csv(model_metrics, "results/model_metrics.csv", row.names = FALSE)
write.csv(largest_residuals, "results/largest_residuals.csv",
          row.names = FALSE)
write.csv(examples, "results/illustrative_countries.csv", row.names = FALSE)

fmt <- function(x, digits = 1) formatC(x, digits = digits, format = "f")

# ---- 6. Figures --------------------------------------------------------------

teal <- "#287C8E"
orange <- "#C8692B"

histogram_data <- bind_rows(
  data.frame(variable = "Renewable share of electricity (%)",
             value = countries$renewables_pct),
  data.frame(variable = "CO2 per person (tonnes)", value = countries$co2_pc)
)
p_distributions <- ggplot(histogram_data, aes(value)) +
  geom_histogram(bins = 12, fill = teal, colour = "white", linewidth = 0.3) +
  facet_wrap(~variable, scales = "free_x", nrow = 1) +
  labs(x = NULL, y = "Number of countries") +
  theme(panel.grid.minor = element_blank(),
        strip.text = element_text(size = 10))

label_data <- countries |> filter(iso_code %in% c("QAT", "ISL", "NPL"))

p_scatter <- ggplot(countries, aes(renewables_pct, co2_pc)) +
  geom_point(colour = teal, alpha = 0.8, size = 1.8) +
  labs(x = "Renewable share of electricity (%)",
       y = "CO2 per person (tonnes)") +
  theme(panel.grid.minor = element_blank())

p_model <- p_scatter +
  geom_smooth(method = "lm", se = FALSE, colour = orange, linewidth = 0.9,
              formula = y ~ x) +
  geom_text(data = label_data, aes(label = country), hjust = 1.1, size = 3,
            check_overlap = TRUE)

p_resid_fitted <- ggplot(countries, aes(fitted_co2_pc, residual)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_point(colour = teal, alpha = 0.8, size = 1.6) +
  labs(x = "Fitted CO2 per person (tonnes)",
       y = "Residual (tonnes per person)") +
  theme(panel.grid.minor = element_blank())

p_qq <- ggplot(countries, aes(sample = residual)) +
  stat_qq(colour = teal, alpha = 0.8, size = 1.6) +
  stat_qq_line(colour = orange) +
  labs(x = "Theoretical normal quantiles",
       y = "Residual quantiles (tonnes)") +
  theme(panel.grid.minor = element_blank())
