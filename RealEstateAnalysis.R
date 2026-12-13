# Install Needed Packages -------------------------------------------------
#install.packages("remotes")
#remotes::install_github("itamarcaspi/psymonitor")
#install.packages("patchwork")

# Working Directory and package Load --------------------------------------
setwd("C:/Users/user/Documents/RProjects/RealEstateAnalysis/Real Estate Analysis")
library(ggplot2)
library(readxl)
library(dplyr)
library(lubridate)
library(psymonitor)

# nominal_price -> Load Nominal Prices, clean nominal prices THERE ARE STILL SOME OUTLIERS THAT NEED TO BE REMOVED -------------------------

#load Dirty data for the nominal prices of real estate
nominal_prices_dirty <- read.csv("PricesNominal.csv", stringsAsFactors = FALSE)
#convert to date type
nominal_prices_dirty$date <- as.Date(nominal_prices_dirty$iso_date)
View(nominal_prices)

#create a new table clean data for nominal prices 
nominal_prices <- nominal_prices_dirty %>%
#remove the unnecessary columns
  select(-year, -date, -currency, -one_bed_price, -two_bed_price, -two_bed_sqm, -three_bed_price, -three_bed_sqm, -one_bed_sqm)
  
#take the average 
nominal_prices <- nominal_prices_dirty %>%
  select(-year, -date, -currency, -one_bed_price, -two_bed_price,
         -two_bed_sqm, -three_bed_price, -three_bed_sqm, -one_bed_sqm) %>%
  mutate(iso_date = as.Date(iso_date)) %>%
  filter(!is.na(iso_date), !is.na(total_sqm), total_sqm > 0) %>%
  group_by(iso_date) %>%
  # 1. Filter district rows BEFORE summarise() while total_sqm still exists
  filter(total_sqm <= 3 * median(total_sqm, na.rm = TRUE)) %>%
  # 2. Compute the date-level mean once
  summarise(
    mean_total_sqm = mean(total_sqm, na.rm = TRUE),
    n_districts    = n(),
    .groups        = "drop"
  ) %>%
  filter(n_districts >= 70, !(iso_date > as.Date("2010-01-01") & n_districts < 100)) %>%
  arrange(iso_date)
View(nominal_prices)

#Visualization
ggplot(nominal_prices, aes(x = iso_date, y = mean_total_sqm)) +
  geom_line(color = "#009ADE", linewidth = 1.8) +
  labs(
    title = "Price/Rent Ratio",
    x = "Quarter",
    y = "%"
  ) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(breaks = seq(0, 300, by = 10)) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  )


# rent_prices -> Load Dirty Rent Prices, Clean and Check for discrepancies between --------
rent_prices_dirty <- read.csv("RentNominal.csv", stringsAsFactors = FALSE)
rent_prices_dirty$date <- as.Date(rent_prices_dirty$iso_date)
View(rent_prices_dirty)

#take the average 
rent_prices <- rent_prices_dirty %>%
  select(-year, -date, -currency, -one_bed_price, -two_bed_price,
         -two_bed_sqm, -three_bed_price, -three_bed_sqm, -one_bed_sqm) %>%
  mutate(iso_date = as.Date(iso_date)) %>%
  filter(!is.na(iso_date), !is.na(total_sqm), total_sqm > 0) %>%
  group_by(iso_date) %>%
  # 1. Filter district rows BEFORE summarise() while total_sqm still exists
  filter(total_sqm <= 3 * median(total_sqm, na.rm = TRUE)) %>%
  # 2. Compute the date-level mean once
  summarise(
    mean_total_sqm_rent = mean(total_sqm, na.rm = TRUE),
    n_districts    = n(),
    .groups        = "drop"
  ) %>%
  filter(n_districts >= 70, !(iso_date > as.Date("2010-01-01") & n_districts < 100)) %>%
  arrange(iso_date)

rent_prices <- rent_prices %>% 
  select(-n_districts)
View(rent_prices)

ggplot(rent_prices, aes(x = iso_date, y = mean_total_sqm_rent)) +
  geom_line(color = "#009ADE", linewidth = 1.8) +
  labs(
    title = "Price/Rent Ratio",
    x = "Quarter",
    y = "%"
  ) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(breaks = seq(0, 300, by = 10)) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  )

# price_rent -> Calculate Price to Income Ratio -----------------------------------------
View(rent_prices)
price_rent <- nominal_prices %>%
  inner_join(
    rent_prices %>% select(iso_date, rent_sqm = mean_total_sqm_rent),
    by = "iso_date"
  ) %>%
  mutate(
    price_to_rent = nominal_prices$mean_total_sqm / rent_sqm
  ) %>%
  arrange(iso_date)

price_rent <- price_rent %>% 
  select(-n_districts)

View(price_rent)

ggplot(price_rent, aes(x = iso_date, y = price_to_rent)) +
  geom_line(color = "#009ADE", linewidth = 1.8) +
  labs(
    title = "Price/Rent Ratio",
    x = "Quarter",
    y = "%"
  ) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(breaks = seq(0, 300, by = 10)) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  )



# nominal_income -> Load, Clean Income ------------------------
# Load the Income Data
income <- read_excel("income.xlsx", sheet = "par_dohod")

# Create working data frame with observation_date and income (skipping column 1)
nominal_income <- data.frame(
  observation_date = as.vector(t(income[2, -1])),
  income           = as.numeric(t(income[6, -1])),
  stringsAsFactors = FALSE
)
View(nominal_income)

# Add base year (2010) income across all rows
#nominal_income$base <- nominal_income$income[nominal_income$observation_date == "2025"]
# Divide income by base and store in a new column
#nominal_income$income_index <- nominal_income$income / nominal_income$base *100


# price_income -> Mutate nominal prices to year, clamp them and inner join ---------------------------------------------

nominal_prices_yearly <- nominal_prices %>%
  mutate(observation_date = year(iso_date)) %>%
  group_by(observation_date) %>%
  summarise(
    yearly_mean_sqm = mean(mean_total_sqm, na.rm = TRUE),
    .groups         = "drop"
  ) %>%
  arrange(observation_date)

View(nominal_prices_yearly)

# 2. Match observation_date class on nominal_income (extract numeric year if it is <Date>)
nominal_income_yr <- nominal_income %>%
  mutate(
    observation_date = if (inherits(observation_date, "Date")) {
      year(observation_date)
    } else {
      as.numeric(observation_date)
    }
  )

# 3. Common year range across both tables
start_date <- max(
  min(nominal_prices_yearly$observation_date, na.rm = TRUE),
  min(nominal_income_yr$observation_date, na.rm = TRUE)
)
end_date <- min(
  max(nominal_prices_yearly$observation_date, na.rm = TRUE),
  max(nominal_income_yr$observation_date, na.rm = TRUE)
)

# 4. Inner join the `nominal_income_yr` data frame (not `nominal_income$income`)
price_income <- nominal_prices_yearly %>%
  inner_join(nominal_income_yr, by = "observation_date") %>%
  filter(observation_date >= start_date, observation_date <= end_date) %>%
  arrange(observation_date) %>%
  mutate(
    price_income_ratio = yearly_mean_sqm / income
  )

View(price_income)

ggplot(price_income, aes(x = observation_date, y = price_income_ratio)) +
  geom_line(color = "#009ADE", linewidth = 1.8) +
  labs(
    title = "Price-to-Income Ratio",
    x = "Year",
    y = "Price / Income"
  ) +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 8)) +
  scale_y_continuous(breaks = scales::breaks_pretty(n = 8)) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  )

# Apply model For NOMINAL PRICES -------------------------------------------------------------

library(ggplot2)
library(dplyr)
library(patchwork) 


cv95_vec <- as.numeric(quantilesBsadf[2, ]) # 95% critical value row

df_bsadf <- tibble(
  observation_date = monitorDates,
  bsadf            = as.numeric(bsadf),
  cv95             = cv95_vec,
  is_bubble        = bsadf > cv95
)

# 2. Extract start/end dates from BCdates for shading (if episodes exist)
# Note: verify column names of BCdates via str(BCdates) or colnames(BCdates)
episodes <- tibble(
  start = as.Date(BCdates[, 1]),
  end   = as.Date(BCdates[, 2])
)

# 3. Top plot: Log Real Price Index with shaded explosive periods
p_price <- ggplot(df_psy, aes(x = observation_date, y = log(real_price))) +
  geom_rect(
    data = episodes,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = "#E74C3C",
    alpha = 0.18
  ) +
  geom_line(color = "#009ADE", linewidth = 1) +
  labs(
    title = "Bulgaria Log Real Property Prices & BSADF Explosive Episodes",
    x = NULL,
    y = "Log Real Index"
  ) +
  theme_minimal()

# 4. Bottom plot: BSADF sequence vs. 95% critical value
p_bsadf <- ggplot(df_bsadf, aes(x = observation_date, y = bsadf)) +
  geom_rect(
    data = episodes,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = "#E74C3C",
    alpha = 0.18
  ) +
  geom_line(aes(y = cv95), color = "#C0392B", linetype = "dashed", linewidth = 0.8) +
  geom_line(color = "#1F4E78", linewidth = 0.9) +
  labs(
    x = "Quarter",
    y = "BSADF Statistic",
    caption = "Solid blue: BSADF sequence | Dashed red: 95% bootstrap critical value | Shaded: BSADF > 95% CV"
  ) +
  theme_minimal()

# Stack panels vertically
p_price / p_bsadf

# Apply model For Price_RENT
# Apply model For Price INCOME -------------------------------------------------------------

library(ggplot2)
library(dplyr)
library(patchwork) 


cv95_vec <- as.numeric(quantilesBsadf[2, ]) # 95% critical value row

df_bsadf <- tibble(
  observation_date = monitorDates,
  bsadf            = as.numeric(bsadf),
  cv95             = cv95_vec,
  is_bubble        = bsadf > cv95
)

# 2. Extract start/end dates from BCdates for shading (if episodes exist)
# Note: verify column names of BCdates via str(BCdates) or colnames(BCdates)
episodes <- tibble(
  start = as.Date(BCdates[, 1]),
  end   = as.Date(BCdates[, 2])
)

# 3. Top plot: Log Real Price Index with shaded explosive periods
p_price <- ggplot(df_psy, aes(x = observation_date, y = log(real_price))) +
  geom_rect(
    data = episodes,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = "#E74C3C",
    alpha = 0.18
  ) +
  geom_line(color = "#009ADE", linewidth = 1) +
  labs(
    title = "Bulgaria Log Real Property Prices & BSADF Explosive Episodes",
    x = NULL,
    y = "Log Real Index"
  ) +
  theme_minimal()

# 4. Bottom plot: BSADF sequence vs. 95% critical value
p_bsadf <- ggplot(df_bsadf, aes(x = observation_date, y = bsadf)) +
  geom_rect(
    data = episodes,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = "#E74C3C",
    alpha = 0.18
  ) +
  geom_line(aes(y = cv95), color = "#C0392B", linetype = "dashed", linewidth = 0.8) +
  geom_line(color = "#1F4E78", linewidth = 0.9) +
  labs(
    x = "Quarter",
    y = "BSADF Statistic",
    caption = "Solid blue: BSADF sequence | Dashed red: 95% bootstrap critical value | Shaded: BSADF > 95% CV"
  ) +
  theme_minimal()

# Stack panels vertically
p_price / p_bsadf
-------------------------------------------------------------

library(ggplot2)
library(dplyr)
library(patchwork) 


cv95_vec <- as.numeric(quantilesBsadf[2, ]) # 95% critical value row

df_bsadf <- tibble(
  observation_date = monitorDates,
  bsadf            = as.numeric(bsadf),
  cv95             = cv95_vec,
  is_bubble        = bsadf > cv95
)

# 2. Extract start/end dates from BCdates for shading (if episodes exist)
# Note: verify column names of BCdates via str(BCdates) or colnames(BCdates)
episodes <- tibble(
  start = as.Date(BCdates[, 1]),
  end   = as.Date(BCdates[, 2])
)

# 3. Top plot: Log Real Price Index with shaded explosive periods
p_price <- ggplot(df_psy, aes(x = observation_date, y = log(real_price))) +
  geom_rect(
    data = episodes,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = "#E74C3C",
    alpha = 0.18
  ) +
  geom_line(color = "#009ADE", linewidth = 1) +
  labs(
    title = "Bulgaria Log Real Property Prices & BSADF Explosive Episodes",
    x = NULL,
    y = "Log Real Index"
  ) +
  theme_minimal()

# 4. Bottom plot: BSADF sequence vs. 95% critical value
p_bsadf <- ggplot(df_bsadf, aes(x = observation_date, y = bsadf)) +
  geom_rect(
    data = episodes,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = "#E74C3C",
    alpha = 0.18
  ) +
  geom_line(aes(y = cv95), color = "#C0392B", linetype = "dashed", linewidth = 0.8) +
  geom_line(color = "#1F4E78", linewidth = 0.9) +
  labs(
    x = "Quarter",
    y = "BSADF Statistic",
    caption = "Solid blue: BSADF sequence | Dashed red: 95% bootstrap critical value | Shaded: BSADF > 95% CV"
  ) +
  theme_minimal()

# Stack panels vertically
p_price / p_bsadf

