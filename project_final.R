library(gapminder)
library(WDI)
library(tidyverse)
library(flexdashboard)
library(shiny)
library(rmarkdown)
library(knitr)
library(DT)
library(plotly)
library(scales)
library(janitor)
library(naniar)
dir.create("data", showWarnings = FALSE)
dir.create("report", showWarnings = FALSE)
dir.create("app", showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)


gapminder_data <- gapminder

head(gapminder_data)

glimpse(gapminder_data)

dim(gapminder_data)
library(WDI)

indicators <- c(
  "SP.DYN.IMRT.IN",
  "SH.XPD.CHEX.GD.ZS",
  "SP.DYN.TFRT.IN",
  "SH.H2O.BASW.ZS"
)

wdi_data <- WDI(
  country = "all",
  indicator = indicators,
  start = 2000,
  end = 2020
)
write.csv(
  wdi_data,
  "data/wdi_data.csv",
  row.names = FALSE
)
head(wdi_data)

glimpse(wdi_data)

dim(wdi_data)

summary(wdi_data)

range(wdi_data$year, na.rm = TRUE)

n_distinct(wdi_data$country)

n_distinct(wdi_data$year)

common_years <- intersect(
  unique(gapminder_data$year),
  unique(wdi_data$year)
)

common_years
# Convert country names to character
gapminder_data <- gapminder_data %>%
  mutate(country = as.character(country))

wdi_data <- wdi_data %>%
  mutate(country = as.character(country))

# Check duplicate country-year combinations
sum(duplicated(gapminder_data[c("country", "year")]))

sum(duplicated(wdi_data[c("country", "year")]))

# Check how many country names overlap
length(intersect(
  unique(gapminder_data$country),
  unique(wdi_data$country)
))

# Find countries that do not match
anti_join(
  distinct(gapminder_data, country),
  distinct(wdi_data, country),
  by = "country"
)
combined_data <- full_join(
  gapminder_data,
  wdi_data,
  by = c("country", "year")
)
head(combined_data)

glimpse(combined_data)

dim(combined_data)

summary(combined_data)
write.csv(
  combined_data,
  "data/combined_data.csv",
  row.names = FALSE
)
# Check duplicate records in original datasets
cat("Gapminder duplicates:",
    sum(duplicated(gapminder_data[c("country", "year")])), "\n")

cat("WDI duplicates:",
    sum(duplicated(wdi_data[c("country", "year")])), "\n")

# Check duplicates in combined dataset
cat("Combined dataset duplicates:",
    sum(duplicated(combined_data[c("country", "year")])), "\n")

# Number of matching countries
length(intersect(
  unique(gapminder_data$country),
  unique(wdi_data$country)
))

# Countries in Gapminder but not WDI
anti_join(
  distinct(gapminder_data, country),
  distinct(wdi_data, country),
  by = "country"
)

# Countries in WDI but not Gapminder
anti_join(
  distinct(wdi_data, country),
  distinct(gapminder_data, country),
  by = "country"
)
write.csv(
  combined_data,
  "data/combined_data.csv",
  row.names = FALSE
)
data("WDI_data", package = "WDI")

names(WDI_data)

head(WDI_data)

table(WDI_data$region, useNA = "ifany")

wdi_data <- wdi_data %>%
  mutate(
    country = recode(
      country,
      "Czech Republic" = "Czechia",
      "Egypt" = "Egypt, Arab Rep.",
      "Gambia" = "Gambia, The",
      "Hong Kong, China" = "Hong Kong SAR, China",
      "Iran" = "Iran, Islamic Rep.",
      "Korea, Dem. Rep." = "Korea, Dem. People's Rep.",
      "Puerto Rico" = "Puerto Rico (US)",
      "Swaziland" = "Eswatini",
      "Syria" = "Syrian Arab Republic",
      "Turkey" = "Turkiye",
      "Venezuela" = "Venezuela, RB",
      "Vietnam" = "Viet Nam"
    )
  )
names(WDI_data$country)
head(WDI_data$country)
table(WDI_data$country$region, useNA = "ifany")

wdi_country_info <- WDI_data$country %>%
  select(iso3c, region, income)

wdi_checked <- wdi_data %>%
  left_join(wdi_country_info, by = "iso3c")

table(wdi_checked$region, useNA = "ifany")

wdi_checked %>%
  filter(is.na(region)) %>%
  distinct(country, iso3c) %>%
  head(20)

wdi_countries <- wdi_checked %>%
  filter(!is.na(region), region != "Aggregates")

dim(wdi_countries)

setdiff(
  unique(wdi_countries$country),
  unique(gapminder_data$country)
)
setdiff(
  unique(gapminder_data$country),
  unique(wdi_countries$country)
)

wdi_countries <- wdi_countries %>%
  mutate(
    country = recode(
      country,
      "Czechia" = "Czech Republic",
      "Egypt, Arab Rep." = "Egypt",
      "Gambia, The" = "Gambia",
      "Hong Kong SAR, China" = "Hong Kong, China",
      "Iran, Islamic Rep." = "Iran",
      "Korea, Dem. People's Rep." = "Korea, Dem. Rep.",
      "Puerto Rico (US)" = "Puerto Rico",
      "Eswatini" = "Swaziland",
      "Syrian Arab Republic" = "Syria",
      "Turkiye" = "Turkey",
      "Venezuela, RB" = "Venezuela",
      "Viet Nam" = "Vietnam",
      "Somalia, Fed. Rep." = "Somalia"
    )
  )


length(intersect(
  unique(gapminder_data$country),
  unique(wdi_countries$country)
))


setdiff(
  unique(gapminder_data$country),
  unique(wdi_countries$country)
)

sum(duplicated(wdi_countries[c("country", "year")]))

combined_data <- full_join(
  gapminder_data,
  wdi_countries %>%
    select(
      country, year,
      SP.DYN.IMRT.IN,
      SH.XPD.CHEX.GD.ZS,
      SP.DYN.TFRT.IN,
      SH.H2O.BASW.ZS
    ),
  by = c("country", "year")
)

dim(combined_data)
head(combined_data)
sum(duplicated(combined_data[c("country", "year")]))
summary(combined_data)

write.csv(
  combined_data,
  "data/combined_data.csv",
  row.names = FALSE
)

colSums(is.na(combined_data))

missing_percent <- colMeans(is.na(combined_data)) * 100

round(missing_percent, 2)
missing_counts <- colSums(is.na(combined_data))

barplot(
  missing_counts,
  main = "Missing Values in Each Variable",
  ylab = "Number of Missing Values",
  las = 2
)
colSums(is.na(gapminder_data))
wdi_indicators <- wdi_countries %>%
  select(
    SP.DYN.IMRT.IN,
    SH.XPD.CHEX.GD.ZS,
    SP.DYN.TFRT.IN,
    SH.H2O.BASW.ZS
  )

colSums(is.na(wdi_indicators))
round(colMeans(is.na(wdi_indicators)) * 100, 2)


wdi_countries %>%
  group_by(year) %>%
  summarise(
    missing_infant = sum(is.na(SP.DYN.IMRT.IN)),
    missing_health = sum(is.na(SH.XPD.CHEX.GD.ZS)),
    missing_fertility = sum(is.na(SP.DYN.TFRT.IN)),
    missing_water = sum(is.na(SH.H2O.BASW.ZS))
  )


wdi_countries %>%
  summarise(
    total_countries = n_distinct(country),
    total_years = n_distinct(year)
  )

wdi_countries %>%
  group_by(year) %>%
  summarise(
    missing_infant = sum(is.na(SP.DYN.IMRT.IN)),
    missing_health = sum(is.na(SH.XPD.CHEX.GD.ZS)),
    missing_fertility = sum(is.na(SP.DYN.TFRT.IN)),
    missing_water = sum(is.na(SH.H2O.BASW.ZS))
  ) %>%
  print(n = 21)

wdi_countries %>%
  group_by(country) %>%
  summarise(
    missing_infant = sum(is.na(SP.DYN.IMRT.IN)),
    missing_health = sum(is.na(SH.XPD.CHEX.GD.ZS)),
    missing_water = sum(is.na(SH.H2O.BASW.ZS))
  ) %>%
  filter(
    missing_infant > 0 |
      missing_health > 0 |
      missing_water > 0
  ) %>%
  arrange(desc(missing_health))


wdi_countries %>%
  group_by(country) %>%
  summarise(
    missing_infant = sum(is.na(SP.DYN.IMRT.IN)),
    missing_health = sum(is.na(SH.XPD.CHEX.GD.ZS)),
    missing_water = sum(is.na(SH.H2O.BASW.ZS))
  ) %>%
  filter(
    missing_infant > 0 |
      missing_health > 0 |
      missing_water > 0
  ) %>%
  arrange(desc(missing_health)) %>%
  print(n = 46)

boxplot(
  combined_data$lifeExp,
  main = "Boxplot of Life Expectancy",
  ylab = "Life Expectancy"
)
boxplot(
  combined_data$pop,
  main = "Boxplot of Population",
  ylab = "Population"
)

boxplot(
  combined_data$gdpPercap,
  main = "Boxplot of GDP Per Capita",
  ylab = "GDP Per Capita"
)

boxplot(
  combined_data$SP.DYN.IMRT.IN,
  main = "Infant Mortality",
  ylab = "Per 1,000 live births"
)

boxplot(
  combined_data$SH.XPD.CHEX.GD.ZS,
  main = "Health Expenditure",
  ylab = "% of GDP"
)

boxplot(
  combined_data$SP.DYN.TFRT.IN,
  main = "Fertility Rate",
  ylab = "Births per woman"
)

boxplot(
  combined_data$SH.H2O.BASW.ZS,
  main = "Clean Water Access",
  ylab = "% of population"
)


# Continuous variables to check
cont_vars <- c(
  "lifeExp", "pop", "gdpPercap",
  "SP.DYN.IMRT.IN", "SH.XPD.CHEX.GD.ZS",
  "SP.DYN.TFRT.IN", "SH.H2O.BASW.ZS"
)

# Helper function to count IQR outliers for one variable
iqr_outlier_summary <- function(x) {
  x_clean <- x[!is.na(x)]
  q1 <- quantile(x_clean, 0.25)
  q3 <- quantile(x_clean, 0.75)
  iqr_val <- q3 - q1
  lower <- q1 - 1.5 * iqr_val
  upper <- q3 + 1.5 * iqr_val
  
  data.frame(
    n_valid = length(x_clean),
    lower_bound = round(as.numeric(lower), 2),
    upper_bound = round(as.numeric(upper), 2),
    n_low = sum(x_clean < lower),
    n_high = sum(x_clean > upper),
    n_total_outliers = sum(x_clean < lower | x_clean > upper)
  )
}

# Run it across all 7 variables and combine into one table
outlier_table <- bind_rows(
  lapply(combined_data[cont_vars], iqr_outlier_summary),
  .id = "variable"
)

outlier_table

# Highest populations
combined_data %>%
  filter(!is.na(pop)) %>%
  arrange(desc(pop)) %>%
  select(country, year, pop) %>%
  head(5)

# Highest GDP per capita
combined_data %>%
  filter(!is.na(gdpPercap)) %>%
  arrange(desc(gdpPercap)) %>%
  select(country, year, gdpPercap) %>%
  head(5)

# Highest infant mortality
combined_data %>%
  filter(!is.na(SP.DYN.IMRT.IN)) %>%
  arrange(desc(SP.DYN.IMRT.IN)) %>%
  select(country, year, SP.DYN.IMRT.IN) %>%
  head(5)

# Highest health expenditure (% of GDP)
combined_data %>%
  filter(!is.na(SH.XPD.CHEX.GD.ZS)) %>%
  arrange(desc(SH.XPD.CHEX.GD.ZS)) %>%
  select(country, year, SH.XPD.CHEX.GD.ZS) %>%
  head(5)

# Highest fertility rate
combined_data %>%
  filter(!is.na(SP.DYN.TFRT.IN)) %>%
  arrange(desc(SP.DYN.TFRT.IN)) %>%
  select(country, year, SP.DYN.TFRT.IN) %>%
  head(5)

# Lowest clean water access (% of population)
combined_data %>%
  filter(!is.na(SH.H2O.BASW.ZS)) %>%
  arrange(SH.H2O.BASW.ZS) %>%
  select(country, year, SH.H2O.BASW.ZS) %>%
  head(5)


# Custom function to calculate summary statistics
calc_summary_stats <- function(x) {
  data.frame(
    Min    = round(min(x, na.rm = TRUE), 2),
    Max    = round(max(x, na.rm = TRUE), 2),
    Mean   = round(mean(x, na.rm = TRUE), 2),
    Median = round(median(x, na.rm = TRUE), 2),
    SD     = round(sd(x, na.rm = TRUE), 2)
  )
}

# Apply the function to all 7 continuous variables
summary_table <- bind_rows(
  lapply(combined_data[cont_vars], calc_summary_stats),
  .id = "Variable"
)

# Add readable names so the table looks polished
summary_table <- summary_table %>%
  mutate(
    Variable = recode(
      Variable,
      "lifeExp"           = "Life Expectancy (years)",
      "pop"               = "Population",
      "gdpPercap"         = "GDP per Capita (USD)",
      "SP.DYN.IMRT.IN"    = "Infant Mortality (per 1,000)",
      "SH.XPD.CHEX.GD.ZS" = "Health Expenditure (% GDP)",
      "SP.DYN.TFRT.IN"    = "Fertility Rate (births/woman)",
      "SH.H2O.BASW.ZS"    = "Clean Water Access (%)"
    )
  )

# Print the table
summary_table


# Save the summary table to your output folder
write.csv(summary_table, "output/summary_table.csv", row.names = FALSE)

# Plot 1: Average Life Expectancy Over Time by Continent (1952-2007)
plot_life_continent <- combined_data %>%
  filter(!is.na(continent), !is.na(lifeExp)) %>%
  group_by(continent, year) %>%
  summarise(avg_lifeExp = mean(lifeExp), .groups = "drop") %>%
  ggplot(aes(x = year, y = avg_lifeExp, color = continent)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(
    title = "Average Life Expectancy Over Time by Continent (1952-2007)",
    subtitle = "Source: Gapminder (via combined_data)",
    x = "Year",
    y = "Average Life Expectancy (years)",
    color = "Continent"
  ) +
  theme_minimal()

plot_life_continent

# Plot 2: GDP per Capita vs. Infant Mortality in 2007 (Gapminder + WDI)
plot_gdp_infant <- combined_data %>%
  filter(year == 2007, !is.na(gdpPercap), !is.na(SP.DYN.IMRT.IN), !is.na(continent)) %>%
  ggplot(aes(x = gdpPercap, y = SP.DYN.IMRT.IN, color = continent)) +
  geom_point(size = 2.5, alpha = 0.8) +
  scale_x_log10(labels = dollar_format()) +
  labs(
    title = "GDP per Capita vs. Infant Mortality (2007)",
    subtitle = "Log-scaled GDP per capita | Sources: Gapminder & WDI",
    x = "GDP per Capita (USD, log scale)",
    y = "Infant Mortality (per 1,000 live births)",
    color = "Continent"
  ) +
  theme_minimal()

plot_gdp_infant

# Plot 3: Clean Water Access vs. Infant Mortality (2020)
plot_water_infant <- combined_data %>%
  filter(year == 2020, !is.na(SH.H2O.BASW.ZS), !is.na(SP.DYN.IMRT.IN)) %>%
  ggplot(aes(x = SH.H2O.BASW.ZS, y = SP.DYN.IMRT.IN)) +
  geom_point(color = "steelblue", size = 2.5, alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "darkred", linewidth = 1) +
  labs(
    title = "Clean Water Access vs. Infant Mortality (2020)",
    subtitle = "Source: World Bank WDI (via combined_data)",
    x = "Basic Clean Water Access (% of population)",
    y = "Infant Mortality (per 1,000 live births)"
  ) +
  theme_minimal()

plot_water_infant

saarc_countries <- c(
  "Afghanistan", "Bangladesh", "Bhutan", "India",
  "Maldives", "Nepal", "Pakistan", "Sri Lanka"
)

# Check which SAARC countries appear in combined_data and their data coverage
combined_data %>%
  filter(country %in% saarc_countries) %>%
  group_by(country) %>%
  summarise(
    total_rows = n(),
    lifeExp_obs = sum(!is.na(lifeExp)),
    pop_obs = sum(!is.na(pop)),
    min_year = min(year),
    max_year = max(year),
    .groups = "drop"
  )
