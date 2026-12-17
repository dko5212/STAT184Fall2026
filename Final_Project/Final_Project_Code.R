library(readr)
library(dplyr)
library(ggplot2)
library(patchwork)
library(knitr)

co2_file    <- "data/owid-co2-data.csv"
energy_file <- "data/owid-energy-data.csv"
study_year  <- 2022

co2_raw    <- read_csv(co2_file, show_col_types = FALSE)
energy_raw <- read_csv(energy_file, show_col_types = FALSE)

var_table <- data.frame(
  Variable = c("iso_code", "year", "co2_per_capita", "gdp", "population",
               "renewables_share_energy"),
  Dataset  = c("both", "both", "CO2", "CO2", "CO2", "Energy"),
  Type     = c(class(co2_raw$iso_code), class(co2_raw$year),
               class(co2_raw$co2_per_capita), class(co2_raw$gdp),
               class(co2_raw$population),
               class(energy_raw$renewables_share_energy)),
  Unit     = c("ISO 3-letter country code", "calendar year",
               "tonnes CO2 per person", "international-$ (2011 prices)",
               "people", "% of primary energy (substitution method)")
)
kable(var_table, format = "latex", booktabs = TRUE, linesep = "")

co2_countries    <- co2_raw    |> filter(!is.na(iso_code))
energy_countries <- energy_raw |> filter(!is.na(iso_code))

dup_co2    <- sum(duplicated(co2_countries[, c("iso_code", "year")]))
dup_energy <- sum(duplicated(energy_countries[, c("iso_code", "year")]))

co2_year <- co2_countries |>
  filter(year == study_year) |>
  select(iso_code, country, year, population, gdp, co2_per_capita)

energy_year <- energy_countries |>
  filter(year == study_year) |>
  select(iso_code, year, country_energy = country, renewables_share_energy)

joined <- inner_join(co2_year, energy_year, by = c("iso_code", "year"))

name_mismatch <- sum(joined$country != joined$country_energy)

n_missing_renew <- sum(is.na(joined$renewables_share_energy))
n_missing_gdp   <- sum(is.na(joined$gdp))

analysis <- joined |>
  filter(!is.na(co2_per_capita), !is.na(renewables_share_energy),
         !is.na(gdp), !is.na(population)) |>
  mutate(gdp_per_capita = gdp / population) |>
  select(iso_code, country, co2_per_capita, renewables_share_energy,
         gdp_per_capita)

counts <- data.frame(
  Step = c("CO2 file, all rows", "Energy file, all rows",
           "CO2 file, countries only", "Energy file, countries only",
           paste("CO2 file, countries in", study_year),
           paste("Energy file, countries in", study_year),
           "After inner join on iso_code + year",
           "Complete cases (analysis data)"),
  Rows = c(nrow(co2_raw), nrow(energy_raw), nrow(co2_countries),
           nrow(energy_countries), nrow(co2_year), nrow(energy_year),
           nrow(joined), nrow(analysis))
)
kable(counts, format = "latex", booktabs = TRUE, linesep = "")

top_co2 <- analysis |> arrange(desc(co2_per_capita)) |> slice(1:3)

p_hist <- ggplot(analysis, aes(x = co2_per_capita)) +
  geom_histogram(bins = 20, fill = "grey60", colour = "white") +
  labs(title = "(a)", x = "CO2 per person (tonnes)", y = "Countries")

p_renew <- ggplot(analysis, aes(x = renewables_share_energy, y = co2_per_capita)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, colour = "steelblue") +
  scale_y_log10() +
  labs(title = "(b)", x = "Renewable share (%)",
       y = "CO2 per person (t, log scale)")

p_gdp <- ggplot(analysis, aes(x = gdp_per_capita, y = co2_per_capita)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, colour = "steelblue") +
  scale_x_log10(labels = scales::label_dollar(accuracy = 1)) +
  scale_y_log10() +
  labs(title = "(c)", x = "GDP per person (int-$, log scale)",
       y = "CO2 per person (t, log scale)")

p_hist + p_renew + p_gdp

med_co2   <- median(analysis$co2_per_capita)
med_renew <- median(analysis$renewables_share_energy)
cor_renew <- cor(analysis$renewables_share_energy, log10(analysis$co2_per_capita))
cor_gdp   <- cor(log10(analysis$gdp_per_capita), log10(analysis$co2_per_capita))
cor_x     <- cor(analysis$renewables_share_energy, log10(analysis$gdp_per_capita))

model <- lm(log10(co2_per_capita) ~ renewables_share_energy + log10(gdp_per_capita),
            data = analysis)
model_sum <- summary(model)
coefs     <- coef(model_sum)
ci        <- confint(model)

b_renew      <- coefs["renewables_share_energy", "Estimate"]
pct_10       <- (10^(10 * b_renew) - 1) * 100
pct_10_ci    <- (10^(10 * ci["renewables_share_energy", ]) - 1) * 100

b_gdp        <- coefs["log10(gdp_per_capita)", "Estimate"]
pct_gdp_dbl  <- (2^b_gdp - 1) * 100

model_table <- data.frame(
  Term       = c("Intercept", "Renewable share (%)", "log10(GDP per person)"),
  Estimate   = round(coefs[, "Estimate"], 4),
  `Std. Error` = round(coefs[, "Std. Error"], 4),
  `t value`  = round(coefs[, "t value"], 2),
  `p value`  = format.pval(coefs[, "Pr(>|t|)"], digits = 2, eps = 0.001),
  check.names = FALSE, row.names = NULL
)
kable(model_table, format = "latex", booktabs = TRUE, linesep = "")

check_data <- data.frame(fitted = fitted(model), resid = residuals(model))

p_resid <- ggplot(check_data, aes(x = fitted, y = resid)) +
  geom_point(alpha = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "(a)", x = "Fitted log10(CO2 per person)", y = "Residual")

p_qq <- ggplot(check_data, aes(sample = resid)) +
  stat_qq(alpha = 0.7) +
  stat_qq_line() +
  labs(title = "(b)", x = "Theoretical quantiles", y = "Sample quantiles")

p_resid + p_qq
