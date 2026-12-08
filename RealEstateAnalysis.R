# Install Needed Packages -------------------------------------------------
#install.packages("remotes")
#remotes::install_github("itamarcaspi/psymonitor")
#install.packages("patchwork")

# (DONE) Working Directory and package Load --------------------------------------
setwd("C:/Users/user/Documents/RProjects/RealEstateAnalysis/Real Estate Analysis")
library(ggplot2)
library(readxl)
library(dplyr)
library(lubridate)
library(psymonitor)


# (DONE) Load and clean Nominal-Prices and Change Base Year -------------------------------------------
#Load Quarterly Nominal Indexes for Real Estate
prices <- read_excel("prices.xlsx", sheet = "Quarterly")
prices$observation_date <- as.Date(prices$observation_date)
View(prices)

#Change the Base Year to 2025
prices_2025 <- prices %>%
  arrange(observation_date) %>%
  mutate(
    nom_2025_avg     = mean(QBGN628BIS[year(observation_date) == 2025], na.rm = TRUE),
    nominal_2025     = (QBGN628BIS / nom_2025_avg) * 100,
  ) %>%
  #Remove the helper column
  select(-nom_2025_avg)
View(prices_2025)


# (DONE) Load, clean and mutate Inflation ----------------------------------------

#Load Monthly HICP
inflation <- read_excel("inflation.xlsx", sheet = "Monthly")
inflation$observation_date <- as.Date(inflation$observation_date)
View(inflation)

#Mutate Monthly To Quarterly
inflation <- inflation %>%
  mutate(
    quarter_date = floor_date(observation_date, unit = "quarter"),
    hicp_val = as.numeric(CP0000BGM086NEST)
  ) %>%
  group_by(quarter_date) %>%
  summarise(
    hicp_q = mean(hicp_val, na.rm = TRUE),
    n_months = n(),
    .groups = "drop"
  ) %>%
  filter(n_months == 3) %>% # Keep full 3-month quarters only
  select(observation_date = quarter_date, hicp_q)
View(inflation)

# (DONE) Real Prices Calculation -------------------------------------------------

# Limit to earliest and latest dates present in BOTH datasets
start_date <- max(min(prices$observation_date), min(inflation$observation_date))
end_date   <- min(max(prices$observation_date), max(inflation$observation_date))

# Merge and calculate real price index
df_final <- inner_join(prices, inflation, by = "observation_date") %>%
  filter(observation_date >= start_date, observation_date <= end_date) %>%
  arrange(observation_date) %>%
  mutate(
    real_price = (QBGN628BIS / hicp_q) * 100
  )

View(df_final)

# (DONE) Load, Clean and Calculate Price-Rent Ratio ------------------------------

#Load Monthly Rent
rent <- read_excel("rent.xlsx", sheet = "Monthly")
rent$observation_date <- as.Date(rent$observation_date)
View(rent)

#Mutate Rent Monthly To Quarterly
rent_q <- rent %>%
  mutate(
    quarter_date = floor_date(observation_date, unit = "quarter"),
    rent_val = as.numeric(CP0410BGM086NEST)
  ) %>%
  group_by(quarter_date) %>%
  summarise(
    rent_q = mean(rent_val, na.rm = TRUE),
    n_months = n(),
    .groups = "drop"
  ) %>%
  filter(n_months == 3) %>% # Keep full 3-month quarters only
  select(observation_date = quarter_date, rent_q)

rent_final <- inner_join(df_final, rent_q, by = "observation_date") %>%
  filter(observation_date >= start_date, observation_date <= end_date) %>%
  arrange(observation_date) %>%
  mutate(
    Price_Rent_Ratio = (real_price/rent_q)
  )

View(rent_final)


# (Done) Visualize Data ----------------------------------------------------------

#Visualize Price-Rent
ggplot(rent_final, aes(x = observation_date, y = Price_Rent_Ratio)) +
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

#Visualize Nominal Prices
ggplot(prices_2025, aes(x = observation_date, y = QBGN628BIS)) +
  geom_line(color = "#009ADE", linewidth = 1.8) +
  labs(
    title = "Real Estate Prices for Bulgaria, Nominal, Quarterly",
    x = "Quarter",
    y = "Price Value"
  ) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(breaks = seq(0, 300, by = 20)) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  )

#Visualize Real Prices 
ggplot(df_final, aes(x = observation_date, y = real_price)) +
  geom_line(color = "#009ADE", linewidth = 1.8) +
  labs(
    title = "Real Estate Prices for Bulgaria - Real, Quarterly",
    x = "Quarter",
    y = "Price Value"
  ) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(breaks = seq(0, 300, by = 20)) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  )

#Visualize Income-Price 
ggplot(yearly_data, aes(x = year, y = price_to_income)) +
  geom_line(color = "#009ADE", linewidth = 1.8) +
  labs(
    title = "Price-Income Ratio",
    x = "Year",
    y = "Price Value"
  ) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(breaks = seq(0, 300, by = 20)) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  )










# (NEW) Load Nominal Prices, clean nominal prices THERE ARE STILL SOME OUTLIERS THAT NEED TO BE REMOVED -------------------------


#load Dirty data for the nominal prices of real estate
nominal_prices_dirty <- read.csv("PricesNominal.csv", stringsAsFactors = FALSE)
#convert to date type
nominal_prices_dirty$date <- as.Date(nominal_prices_dirty$iso_date)

#create a new table clean data for nominal prices 
nominal_prices <- nominal_prices_dirty %>%
#remove the unnecessary columns
  select(-year, -date, -currency, -one_bed_price, -two_bed_price, -two_bed_sqm, -three_bed_price, -three_bed_sqm, -one_bed_sqm)
  
#take the average 
nominal_prices <- nominal_prices %>%
  group_by(iso_date) %>%
  summarise(
    mean_total_sqm = mean(total_sqm, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(iso_date = as.Date(iso_date)) %>%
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














# (WORK IN PROGRES) Load, Clean Income and Calculate Price-to-Income ------------------------

# Load the Income Data
income <- read_excel("income.xlsx", sheet = "par_dohod")

# Create working data frame with observation_date and income (skipping column 1)
income_work <- data.frame(
  observation_date = as.vector(t(income[2, -1])),
  income           = as.numeric(t(income[6, -1])),
  stringsAsFactors = FALSE
)

# Add base year (2010) income across all rows
income_work$base <- income_work$income[income_work$observation_date == "2025"]

# Divide income by base and store in a new column
income_work$income_index <- income_work$income / income_work$base *100

View(income_work)


# (WIP) Mutate real prices to year, clamp them and inner join ---------------------------------------------

yearly_data <- df_final %>%
  mutate(year = substr(as.character(observation_date), 1, 4)) %>%
  group_by(year) %>%
  summarise(
    yearly_total = mean(real_price, na.rm = TRUE)
  )

#find start and end date
clampstart_date <- max(min(yearly_data$year), min(income_work$observation_date))
clampend_date   <- min(max(yearly_data$year), max(income_work$observation_date))

yearly_data <- yearly_data %>%
  filter(year>= clampstart_date, year<=clampend_date)
View(yearly_data)

View(income_work)

# (WIP)Join yearlydata to income and create a Price-Income ratio ----------------------------------------------

yearly_data <- inner_join(
  yearly_data,
  income_work,
  by = c("year" = "observation_date")
) %>%
  mutate(
    price_to_income = yearly_total / income_index *100
  )

yearly_data$year <- as.Date(paste0(yearly_data$year, "-01-01"))

View(yearly_data)


# (WIP) Apply model -------------------------------------------------------------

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
