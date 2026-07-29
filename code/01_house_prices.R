library(tidyverse)
library(readr)
library(janitor)

house2021 <- read_csv("raw/Housing/2021Housing.csv", col_names = FALSE)
house2022 <- read_csv("raw/Housing/2022Housing.csv", col_names = FALSE)
house2023 <- read_csv("raw/Housing/2023Housing.csv", col_names = FALSE)
house2024 <- read_csv("raw/Housing/2024Housing.csv", col_names = FALSE)
house2025 <- read_csv("raw/Housing/2025Housing.csv", col_names = FALSE)

colnames(house2021) <- c(
  "TransactionID","Price","Date","Postcode","PropertyType",
  "OldNew","Duration","PAON","SAON","Street","Locality",
  "Town","District","County","Category","Status"
)

colnames(house2022) <- colnames(house2021)
colnames(house2023) <- colnames(house2021)
colnames(house2024) <- colnames(house2021)
colnames(house2025) <- colnames(house2021)

house2021$Year <- 2021
house2022$Year <- 2022
house2023$Year <- 2023
house2024$Year <- 2024
house2025$Year <- 2025

house_all <- bind_rows(
  house2021,
  house2022,
  house2023,
  house2024,
  house2025
)

house_all <- clean_names(house_all)

house_ns <- house_all %>%
  filter(county %in% c("NORFOLK", "SUFFOLK")) %>%
  distinct()

house_ns$date <- as.Date(house_ns$date)
house_ns$price <- as.numeric(house_ns$price)

write_csv(house_ns, "cleaned/house_prices_clean.csv")

cat("House price cleaning completed!\n")

getwd()
setwd("C:/Users/tothe/OneDrive/Documents/ST5014CEM")
getwd()
house2021 <- read_csv("raw/Housing/2021Housing.csv", col_names = FALSE)


house2022 <- read_csv("raw/Housing/2022Housing.csv", col_names = FALSE)
house2023 <- read_csv("raw/Housing/2023Housing.csv", col_names = FALSE)
house2024 <- read_csv("raw/Housing/2024Housing.csv", col_names = FALSE)
house2025 <- read_csv("raw/Housing/2025Housing.csv", col_names = FALSE)

colnames(house2021) <- c(
  "TransactionID","Price","Date","Postcode","PropertyType",
  "OldNew","Duration","PAON","SAON","Street","Locality",
  "Town","District","County","Category","Status"
)

colnames(house2022) <- colnames(house2021)
colnames(house2023) <- colnames(house2021)
colnames(house2024) <- colnames(house2021)
colnames(house2025) <- colnames(house2021)

house2021$Year <- 2021
house2022$Year <- 2022
house2023$Year <- 2023
house2024$Year <- 2024
house2025$Year <- 2025

house_all <- bind_rows(
  house2021,
  house2022,
  house2023,
  house2024,
  house2025
)

house_all <- clean_names(house_all)

house_ns <- house_all %>%
  filter(county %in% c("NORFOLK", "SUFFOLK")) %>%
  distinct()

house_ns$date <- as.Date(house_ns$date)
house_ns$price <- as.numeric(house_ns$price)

write_csv(house_ns, "cleaned/house_prices_clean.csv")

dim(house_ns)
names(house_ns)



# =====================================================
# ST5014CEM - House Prices
# Cleaning + required EDA outputs
# =====================================================

library(tidyverse)
library(readr)
library(janitor)

# If R opens in the wrong folder, set this to your project folder
# Change the path only if your folder is somewhere else
if (!file.exists("raw/Housing/2021Housing.csv")) {
  setwd("C:/Users/tothe/OneDrive/Documents/ST5014CEM")
}

stopifnot(file.exists("raw/Housing/2021Housing.csv"))

dir.create("cleaned", showWarnings = FALSE)
dir.create("charts", showWarnings = FALSE)

read_house <- function(path, year_value) {
  df <- read_csv(path, col_names = FALSE, show_col_types = FALSE)
  colnames(df) <- c(
    "TransactionID", "Price", "Date", "Postcode", "PropertyType",
    "OldNew", "Duration", "PAON", "SAON", "Street", "Locality",
    "Town", "District", "County", "Category", "Status"
  )
  df$Year <- year_value
  df
}

house2021 <- read_house("raw/Housing/2021Housing.csv", 2021)
house2022 <- read_house("raw/Housing/2022Housing.csv", 2022)
house2023 <- read_house("raw/Housing/2023Housing.csv", 2023)
house2024 <- read_house("raw/Housing/2024Housing.csv", 2024)
house2025 <- read_house("raw/Housing/2025Housing.csv", 2025)

house_all <- bind_rows(house2021, house2022, house2023, house2024, house2025)
house_all <- clean_names(house_all)

house_ns <- house_all %>%
  filter(county %in% c("NORFOLK", "SUFFOLK")) %>%
  distinct() %>%
  mutate(
    date = as.Date(date),
    price = as.numeric(price),
    year = as.integer(year)
  )

write_csv(house_ns, "cleaned/house_prices_clean.csv")

cat("House prices cleaned successfully\n")
print(dim(house_ns))
print(names(house_ns))

# =====================================================
# EDA - House Prices
# =====================================================

# Use 2025 as the chosen year for the box plots
house_2025 <- house_ns %>% filter(year == 2025)

# Figure 4.1 - Box plot comparing Norfolk and Suffolk in 2025
p1 <- ggplot(house_2025, aes(x = county, y = price, fill = county)) +
  geom_boxplot(outlier.alpha = 0.15) +
  labs(
    title = "House Price Distribution in Norfolk and Suffolk (2025)",
    x = "County",
    y = "House Price (£)"
  ) +
  theme_minimal()

ggsave(
  "charts/Figure_4_1_House_Boxplot_Counties_2025.png",
  plot = p1,
  width = 8,
  height = 5,
  dpi = 300
)

# Figure 4.2 - Norfolk district box plot in 2025
norfolk_2025 <- house_2025 %>%
  filter(county == "NORFOLK") %>%
  group_by(district) %>%
  filter(n() > 20) %>%
  ungroup()

p2 <- ggplot(norfolk_2025, aes(x = reorder(district, price, FUN = median), y = price)) +
  geom_boxplot(outlier.alpha = 0.15, fill = "steelblue") +
  coord_flip() +
  labs(
    title = "House Price Distribution by District in Norfolk (2025)",
    x = "District",
    y = "House Price (£)"
  ) +
  theme_minimal()

ggsave(
  "charts/Figure_4_2_House_Boxplot_Norfolk_Districts_2025.png",
  plot = p2,
  width = 9,
  height = 7,
  dpi = 300
)

# Figure 4.3 - Suffolk district box plot in 2025
suffolk_2025 <- house_2025 %>%
  filter(county == "SUFFOLK") %>%
  group_by(district) %>%
  filter(n() > 20) %>%
  ungroup()

p3 <- ggplot(suffolk_2025, aes(x = reorder(district, price, FUN = median), y = price)) +
  geom_boxplot(outlier.alpha = 0.15, fill = "darkorange") +
  coord_flip() +
  labs(
    title = "House Price Distribution by District in Suffolk (2025)",
    x = "District",
    y = "House Price (£)"
  ) +
  theme_minimal()

ggsave(
  "charts/Figure_4_3_House_Boxplot_Suffolk_Districts_2025.png",
  plot = p3,
  width = 9,
  height = 7,
  dpi = 300
)

# Figure 4.4 - Bar chart of average house prices by year and county
house_yearly <- house_ns %>%
  group_by(year, county) %>%
  summarise(avg_price = mean(price, na.rm = TRUE), .groups = "drop")

p4 <- ggplot(house_yearly, aes(x = factor(year), y = avg_price, fill = county)) +
  geom_col(position = "dodge") +
  labs(
    title = "Average House Prices by Year and County",
    x = "Year",
    y = "Average House Price (£)",
    fill = "County"
  ) +
  theme_minimal()

ggsave(
  "charts/Figure_4_4_House_Bar_Yearly.png",
  plot = p4,
  width = 8,
  height = 5,
  dpi = 300
)

# Figure 4.5 - Line chart of average house prices from 2021 to 2025
p5 <- ggplot(house_yearly, aes(x = year, y = avg_price, colour = county)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  labs(
    title = "Average House Prices from 2021 to 2025",
    x = "Year",
    y = "Average House Price (£)",
    colour = "County"
  ) +
  theme_minimal()

ggsave(
  "charts/Figure_4_5_House_Line_2021_2025.png",
  plot = p5,
  width = 8,
  height = 5,
  dpi = 300
)

cat("House price charts saved successfully\n")