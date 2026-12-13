# Install Obsolete Remote Psymonitor R Package -------------------------------------------------
#install.packages("remotes")
#remotes::install_github("itamarcaspi/psymonitor")


# Working Directory and package Load --------------------------------------
setwd("C:/Users/user/Documents/RProjects/RealEstateAnalysis/Real Estate Analysis")
library(ggplot2)
library(readxl)
library(dplyr)
library(lubridate)
library(psymonitor)
library(scales)
library(patchwork) 

# nominal_price -> Load Nominal Prices, clean nominal prices-------------------------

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
#Filter district rows BEFORE summarise() while total_sqm still exists
  filter(total_sqm <= 3 * median(total_sqm, na.rm = TRUE)) %>%
#Compute the date-level mean once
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
  geom_area(fill = "#009ADE", alpha = 0.12) +
  # Rounded line caps/joins for a smoother curve
  geom_line(color = "#009ADE", linewidth = 1.3, lineend = "round", linejoin = "round") +
  labs(
    title = "Sofia Average Apartment Prices/Sq.m. (1995–2026)",
    subtitle = "Weekly citywide mean nominal price per sq.m (EUR)",
    x = NULL,
    y = NULL,
    caption = "Source: Imot.bg"
  ) +
  scale_x_date(
    date_breaks = "2 years",
    date_labels = "%Y",
    limits = c(min(nominal_prices$iso_date, na.rm = TRUE), max(nominal_prices$iso_date, na.rm = TRUE)),
    expand = expansion(mult = c(0.01, 0))
  ) +
  scale_y_continuous(breaks = seq(0, 2700, by = 100)) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "#E5E7EB", linewidth = 0.5),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 15, color = "#111827", margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10.5, color = "#6B7280", margin = margin(b = 14)),
    plot.caption = element_text(size = 8.5, color = "#9CA3AF", margin = margin(t = 10)),
    axis.text = element_text(color = "#4B5563", size = 9.5),
    axis.ticks.x = element_line(color = "#D1D5DB"),
    plot.margin = margin(16, 18, 12, 14)
  )


# rent_prices -> Load Dirty Rent Prices, Clean and Check for discrepancies between --------
#Load Dirty Rent Prices and Convert to date type
rent_prices_dirty <- read.csv("RentNominal.csv", stringsAsFactors = FALSE)
rent_prices_dirty$date <- as.Date(rent_prices_dirty$iso_date)
View(rent_prices_dirty)

#Compute the average rent prices per sq.m.
rent_prices <- rent_prices_dirty %>%
  select(-year, -date, -currency, -one_bed_price, -two_bed_price,
         -two_bed_sqm, -three_bed_price, -three_bed_sqm, -one_bed_sqm) %>%
  mutate(iso_date = as.Date(iso_date)) %>%
  filter(!is.na(iso_date), !is.na(total_sqm), total_sqm > 0) %>%
  group_by(iso_date) %>%
#Filter district rows BEFORE summarise() while total_sqm still exists
  filter(total_sqm <= 3 * median(total_sqm, na.rm = TRUE)) %>%
#Compute the date-level mean once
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

#visualization
ggplot(rent_prices, aes(x = iso_date, y = mean_total_sqm_rent)) +
  geom_area(fill = "#9BDE00", alpha = 0.12) +
  # Rounded line caps/joins for a smoother curve
  geom_line(color = "#9BDE00", linewidth = 1.3, lineend = "round", linejoin = "round") +
  labs(
    title = "Sofia Average Rent Prices/Sq.m. (1995–2026)",
    subtitle = "Weekly citywide mean nominal price per sq.m (EUR)",
    x = NULL,
    y = NULL,
    caption = "Source: Imot.bg"
  ) +
  scale_x_date(
    date_breaks = "2 years",
    date_labels = "%Y",
    limits = c(min(nominal_prices$iso_date, na.rm = TRUE), max(nominal_prices$iso_date, na.rm = TRUE)),
    expand = expansion(mult = c(0.01, 0))
  ) +
  scale_y_continuous(breaks = seq(0, 10, by = 0.5)) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "#E5E7EB", linewidth = 0.5),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 15, color = "#111827", margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10.5, color = "#6B7280", margin = margin(b = 14)),
    plot.caption = element_text(size = 8.5, color = "#9CA3AF", margin = margin(t = 10)),
    axis.text = element_text(color = "#4B5563", size = 9.5),
    axis.ticks.x = element_line(color = "#D1D5DB"),
    plot.margin = margin(16, 18, 12, 14)
  )

# price_rent -> Calculate Price to Income Ratio -----------------------------------------
#Create a new table where to calculate the price/rent ratio (use inner-join to combine nominal prices and rent prices, and then mutate to calculate [rice/rent])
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


#visualization
ggplot(price_rent, aes(x = iso_date, y = price_to_rent)) +
  geom_area(fill = "#009ADE", alpha = 0.12) +
  # Rounded line caps/joins for a smoother curve
  geom_line(color = "#009ADE", linewidth = 1.3, lineend = "round", linejoin = "round") +
  labs(
    title = "Prices/Sq.m. - to - Rent/Sq.m Ratio (1995–2026)",
    subtitle = "Price-To-Rent Index",
    x = NULL,
    y = NULL,
  ) +
  scale_x_date(
    date_breaks = "2 years",
    date_labels = "%Y",
    limits = c(min(nominal_prices$iso_date, na.rm = TRUE), max(nominal_prices$iso_date, na.rm = TRUE)),
    expand = expansion(mult = c(0.01, 0))
  ) +
  scale_y_continuous(breaks = seq(0, 300, by = 20)) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "#E5E7EB", linewidth = 0.5),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 15, color = "#111827", margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10.5, color = "#6B7280", margin = margin(b = 14)),
    plot.caption = element_text(size = 8.5, color = "#9CA3AF", margin = margin(t = 10)),
    axis.text = element_text(color = "#4B5563", size = 9.5),
    axis.ticks.x = element_line(color = "#D1D5DB"),
    plot.margin = margin(16, 18, 12, 14)
  )


# nominal_income -> Load, Clean Income ------------------------
# Load the Income Data
income <- read_excel("income.xlsx", sheet = "par_dohod")

# Create working data frame with observation_date and income (skipping column 1)
nominal_income <- data.frame(
  observation_date = as.Date(paste0(trimws(as.vector(t(income[2, -1]))), "-01-01")),
  income           = as.numeric(t(income[24, -1])),
  stringsAsFactors = FALSE
)
View(nominal_income)


#visualization
ggplot(nominal_income, aes(x = observation_date, y = income)) +
  geom_area(fill = "#DE009B", alpha = 0.12) +
  # Rounded line caps/joins for a smoother curve
  geom_line(color = "#DE009B", linewidth = 1.3, lineend = "round", linejoin = "round") +
  labs(
    title = "Monthly Average Compensation, Sofia (2008-2025)",
    subtitle = "(EUR)",
    caption = "Source: National Statistical Institute, NSI",
    x = NULL,
    y = NULL,
  ) +
  scale_y_continuous(breaks = seq(0, 4500, by = 300)) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "#E5E7EB", linewidth = 0.5),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 15, color = "#111827", margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10.5, color = "#6B7280", margin = margin(b = 14)),
    plot.caption = element_text(size = 8.5, color = "#9CA3AF", margin = margin(t = 10)),
    axis.text = element_text(color = "#4B5563", size = 9.5),
    axis.ticks.x = element_line(color = "#D1D5DB"),
    plot.margin = margin(16, 18, 12, 14)
  )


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

#Match observation_date class on nominal_income (extract numeric year if it is <Date>)
nominal_income_yr <- nominal_income %>%
  mutate(
    observation_date = if (inherits(observation_date, "Date")) {
      year(observation_date)
    } else {
      as.numeric(observation_date)
    }
  )

#Common year range across both tables
start_date <- max(
  min(nominal_prices_yearly$observation_date, na.rm = TRUE),
  min(nominal_income_yr$observation_date, na.rm = TRUE)
)
end_date <- min(
  max(nominal_prices_yearly$observation_date, na.rm = TRUE),
  max(nominal_income_yr$observation_date, na.rm = TRUE)
)

#Inner join the `nominal_income_yr` data frame (not `nominal_income$income`)
price_income <- nominal_prices_yearly %>%
  inner_join(nominal_income_yr, by = "observation_date") %>%
  filter(observation_date >= start_date, observation_date <= end_date) %>%
  arrange(observation_date) %>%
  mutate(
    price_income_ratio = yearly_mean_sqm / income
  )

View(price_income)

#visualization
ggplot(price_income, aes(x = observation_date, y = price_income_ratio)) +
  geom_area(fill = "#009ADE", alpha = 0.12) +
  # Rounded line caps/joins for a smoother curve
  geom_line(color = "#009ADE", linewidth = 1.3, lineend = "round", linejoin = "round") +
  labs(
    title = "Prices/Sq.m. - to - Monthly Average Compensation, Sofia (2008–2025)",
    subtitle = "Price-To-Income Index",
    x = NULL,
    y = NULL
  ) +
  scale_y_continuous(breaks = seq(0, 1.5, by = 0.1)) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "#E5E7EB", linewidth = 0.5),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 15, color = "#111827", margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10.5, color = "#6B7280", margin = margin(b = 14)),
    plot.caption = element_text(size = 8.5, color = "#9CA3AF", margin = margin(t = 10)),
    axis.text = element_text(color = "#4B5563", size = 9.5),
    axis.ticks.x = element_line(color = "#D1D5DB"),
    plot.margin = margin(16, 18, 12, 14)
  )






# Apply model For NOMINAL PRICES -------------------------------------------------------------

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

