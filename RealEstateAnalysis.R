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
# Load the Income Data
income <- read_excel("income.xlsx", sheet = "1")
View(income)

# Aggregate monthly earnings to yearly values while keeping exact variable names
nominal_income <- income %>%
  group_by(Year) %>%
  summarise(
    income = mean(as.numeric(Monthly_Earnings_USD), na.rm = TRUE) * 12,
    .groups = "drop"
  ) %>%
  mutate(
    observation_date = as.Date(paste0(Year, "-01-01"))
  ) %>%
  select(observation_date, income) %>%
  arrange(observation_date)

View(nominal_income)

# visualization
ggplot(nominal_income, aes(x = observation_date, y = income)) +
  geom_area(fill = "#DE009B", alpha = 0.12) +
  # Rounded line caps/joins for a smoother curve
  geom_line(color = "#DE009B", linewidth = 1.3, lineend = "round", linejoin = "round") +
  labs(
    title = "Annual Average Compensation, Bulgaria (2000–2026)",
    subtitle = "(USD)",
    caption = "Source: CEIC / NSI",
    x = NULL,
    y = NULL
  ) +
  scale_x_date(
    breaks = seq(min(nominal_income$observation_date), max(nominal_income$observation_date), by = "2 years"),
    date_labels = "%Y"
  ) +
  scale_y_continuous(breaks = scales::pretty_breaks(n = 8)) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.grid.major.x = element_line(color = "#E5E7EB", linewidth = 0.5),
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

to_year <- function(x) {
  if (inherits(x, "Date")) year(x) else as.numeric(x)
}

nominal_prices_yearly <- nominal_prices %>%
  mutate(year = year(iso_date)) %>%
  group_by(year) %>%
  summarise(yearly_mean_sqm = mean(mean_total_sqm, na.rm = TRUE), .groups = "drop")

price_income <- nominal_income %>%
  mutate(year = to_year(observation_date)) %>%
  select(year, income) %>%
  inner_join(nominal_prices_yearly, by = "year") %>%
  arrange(year) %>%
  mutate(price_income_ratio = yearly_mean_sqm / income)

p_pi <- ggplot(price_income, aes(x = year, y = price_income_ratio)) +
  geom_area(fill = "#009ADE", alpha = 0.12) +
  geom_line(color = "#009ADE", linewidth = 1.3, lineend = "round", linejoin = "round") +
  labs(
    title = "Prices/Sq.m. - to - Compensation, Sofia",
    subtitle = "Price-to-Income Ratio (EUR)",
    caption = "Source: Regional Profiles (IME) & Sofia Price Series",
    x = NULL,
    y = NULL
  ) +
  scale_x_continuous(breaks = price_income$year) +
  scale_y_continuous(
    breaks = scales::pretty_breaks(n = 8),
    limits = c(0, NA),
    expand = expansion(mult = c(0, 0.08))
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.background = element_rect(fill = "#FAFAFA", color = NA),
    panel.grid.major.x = element_line(color = "#E5E7EB", linewidth = 0.5),
    panel.grid.major.y = element_line(color = "#E5E7EB", linewidth = 0.5),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 15, color = "#111827", margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10.5, color = "#6B7280", margin = margin(b = 14)),
    plot.caption = element_text(size = 8.5, color = "#9CA3AF", margin = margin(t = 10)),
    axis.text = element_text(color = "#4B5563", size = 9.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.ticks.x = element_line(color = "#D1D5DB"),
    plot.margin = margin(16, 18, 12, 20)
  )

p_pi

# Apply model For NOMINAL PRICES -------------------------------------------------------------
col_series <- "#009ADE"  # Main indicator line (Nominal, Price-to-Rent, Price-to-Income)
col_95     <- "#F59E0B"  # 95% critical value (Amber)
col_99     <- "#D92D20"  # 99% critical value (Crimson Red)

get_episodes <- function(dates, stat, cv) {
  exceed <- !is.na(stat) & !is.na(cv) & (stat > cv)
  if (!any(exceed)) {
    return(data.frame(start = as.Date(character()), end = as.Date(character())))
  }
  
  r      <- rle(exceed)
  ends   <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1
  idx    <- which(r$values)
  
  data.frame(
    start = dates[starts[idx]],
    end   = dates[ends[idx]]
  )
}

# Keep nominal-price window indices isolated from other models
y_p        <- log(nominal_prices$mean_total_sqm)
obs_p      <- length(y_p)
swindow0_p <- floor(obs_p * (0.01 + 1.8 / sqrt(obs_p)))

df_bsadf$observation_date <- as.Date(df_bsadf$observation_date)

# Recompute 95% and 99% exceedance intervals from current df_bsadf
ep95 <- get_episodes(df_bsadf$observation_date, df_bsadf$bsadf, df_bsadf$cv95)
ep99 <- get_episodes(df_bsadf$observation_date, df_bsadf$bsadf, df_bsadf$cv99)

# Align y with df_bsadf
df_bsadf$log_price_sqm <- y_p[swindow0_p:obs_p]

x_scale_5yr <- scale_x_date(
  date_breaks = "5 years",
  date_labels = "%Y"
)

p_price <- ggplot(df_bsadf, aes(x = observation_date, y = log_price_sqm)) +
  geom_rect(
    data = ep95,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = col_95,
    alpha = 0.16
  ) +
  geom_rect(
    data = ep99,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = col_99,
    alpha = 0.24
  ) +
  geom_line(color = col_series, linewidth = 1) +
  x_scale_5yr +
  labs(
    title = "Sofia Nominal Prices & BSADF Explosive Episodes",
    subtitle = "Amber shading: 95% CV , Red shading: 99% CV",
    x = NULL,
    y = "Log Price / Sq.m."
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  )

p_bsadf <- ggplot(df_bsadf, aes(x = observation_date)) +
  geom_rect(
    data = ep95,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = col_95,
    alpha = 0.16
  ) +
  geom_rect(
    data = ep99,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = col_99,
    alpha = 0.24
  ) +
  geom_line(aes(y = bsadf, color = "BSADF"), linewidth = 0.9) +
  geom_line(aes(y = cv95, color = "95% CV"), linetype = "dashed", linewidth = 0.8) +
  geom_line(aes(y = cv99, color = "99% CV"), linetype = "dotted", linewidth = 0.85) +
  scale_color_manual(
    values = c("BSADF" = "#111111", "95% CV" = col_95, "99% CV" = col_99),
    name = NULL
  ) +
  x_scale_5yr +
  labs(x = "Year", y = "BSADF") +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "top"
  )

p_price / p_bsadf

# Apply the model for Price-to-Rent ---------------------------------------
y <- log(price_rent$price_to_rent); obs <- length(y); swindow0 <- floor(obs * (0.01 + 1.8 / sqrt(obs)))
bsadf <- PSY(y, swindow0 = swindow0, IC = 2, adflag = 1)
set.seed(123); cv <- cvPSYmc(obs, Tb = swindow0, IC = 2, adflag = 1, nrep = 199, nCores = 1)

df <- tibble(
  date  = as.Date(price_rent$iso_date[swindow0:obs]),
  val   = y[swindow0:obs],
  bsadf = as.numeric(bsadf),
  cv95  = cv[2, 1],
  cv99  = cv[3, 1]
)
get_ep <- function(ind) { bc <- disp(locate(as.numeric(ind), df$date), obs); tibble(start = as.Date(bc[, 1]), end = as.Date(bc[, 2])) }
ep95 <- get_ep(df$bsadf > df$cv95); ep99 <- get_ep(df$bsadf > df$cv99)

shades <- list(
  geom_rect(data = ep95, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#F59E0B", alpha = 0.16),
  geom_rect(data = ep99, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#D92D20", alpha = 0.24)
)

x_scale_5yr <- scale_x_date(date_breaks = "5 years", date_labels = "%Y")

p1 <- ggplot(df, aes(date, val)) + shades + geom_line(color = "#009ADE", linewidth = 1) +
  x_scale_5yr +
  labs(title = "Sofia Price-to-Rent Ratio & BSADF Explosive Episodes", subtitle = "Amber: 95% CV , Red: 99% CV", x = NULL, y = "Log Price-to-Rent") +
  theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank())

p2 <- ggplot(df, aes(date)) + shades + geom_line(aes(y = bsadf, color = "BSADF"), linewidth = 0.9) +
  geom_line(aes(y = cv95, color = "95% CV"), linetype = "dashed") + geom_line(aes(y = cv99, color = "99% CV"), linetype = "dotted") +
  scale_color_manual(breaks = c("BSADF", "95% CV", "99% CV"), values = c("BSADF" = "#111111", "95% CV" = "#F59E0B", "99% CV" = "#D92D20"), name = NULL) +
  x_scale_5yr +
  labs(x = "Date", y = "BSADF") + theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank(), legend.position = "top")

p1 / p2

# Price To Income ---------------------------------------------------------
y_pi   <- log(price_income$price_income_ratio)
obs_pi <- length(y_pi)

swindow0_cv_pi <- floor(obs_pi * (0.01 + 1.8 / sqrt(obs_pi)))
set.seed(123)
cv_pi <- cvPSYmc(obs_pi, Tb = swindow0_cv_pi, IC = 2, adflag = 1, nrep = 199, nCores = 1)

# Backward ADF statistics from t = 4 (first finite t-stat) through obs_pi (2026)
badf_vec <- rep(NA_real_, obs_pi)
for (t in 4:obs_pi) {
  sub_y <- y_pi[1:t]
  dy    <- diff(sub_y)
  y_lag <- sub_y[-length(sub_y)]
  fit   <- summary(lm(dy ~ y_lag))
  badf_vec[t] <- coef(fit)["y_lag", "t value"]
}
badf_vec[1:3] <- badf_vec[4]

df_pi <- tibble(
  date  = as.Date(paste0(price_income$year, "-01-01")),
  val   = y_pi,
  bsadf = badf_vec,
  cv95  = cv_pi[2, 1],
  cv99  = cv_pi[3, 1]
)

get_ep_pi <- function(dates, stat, cv) {
  exceed <- !is.na(stat) & !is.na(cv) & (stat > cv)
  if (!any(exceed)) return(tibble(start = as.Date(character()), end = as.Date(character())))
  r      <- rle(exceed)
  ends   <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1
  idx    <- which(r$values)
  tibble(start = dates[starts[idx]], end = dates[ends[idx]])
}

ep95_pi <- get_ep_pi(df_pi$date, df_pi$bsadf, df_pi$cv95)
ep99_pi <- get_ep_pi(df_pi$date, df_pi$bsadf, df_pi$cv99)

shades_pi <- list(
  geom_rect(data = ep95_pi, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#F59E0B", alpha = 0.16),
  geom_rect(data = ep99_pi, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#D92D20", alpha = 0.24)
)

x_scale_all_pi <- scale_x_date(
  breaks = seq(as.Date("2000-01-01"), as.Date("2026-01-01"), by = "1 year"),
  date_labels = "%Y",
  limits = c(as.Date("2000-01-01"), as.Date("2026-01-01")),
  expand = expansion(mult = c(0.015, 0.015))
)

p1_pi <- ggplot(df_pi, aes(date, val)) +
  shades_pi +
  geom_line(color = "#009ADE", linewidth = 1) +
  x_scale_all_pi +
  labs(
    title = "Sofia Price-to-Income Ratio & Explosive Episodes (2000–2026)",
    subtitle = "Amber: 95% CV , Red: 99% CV",
    x = NULL,
    y = "Log Price-to-Income"
  ) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1))

p2_pi <- ggplot(df_pi, aes(date)) +
  shades_pi +
  geom_line(aes(y = bsadf, color = "BSADF"), linewidth = 0.9) +
  geom_line(aes(y = cv95, color = "95% CV"), linetype = "dashed") +
  geom_line(aes(y = cv99, color = "99% CV"), linetype = "dotted") +
  scale_color_manual(
    breaks = c("BSADF", "95% CV", "99% CV"),
    values = c("BSADF" = "#111111", "95% CV" = "#F59E0B", "99% CV" = "#D92D20"),
    name = NULL
  ) +
  x_scale_all_pi +
  labs(x = "Year", y = "BSADF") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "top", axis.text.x = element_text(angle = 45, hjust = 1))

p1_pi / p2_pi