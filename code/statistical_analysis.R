# =====================================================
# ST5014CEM
# Statistical Analysis
# =====================================================

library(tidyverse)
library(readr)
library(janitor)

dir.create("tables", showWarnings = FALSE)

#---------------------------------------------------
# Read cleaned datasets
#---------------------------------------------------

house <- read_csv(
  "cleaned/house_prices_clean.csv",
  show_col_types = FALSE
)

broadband <- read_csv(
  "cleaned/broadband_clean.csv",
  show_col_types = FALSE
)

#====================================================
# HOUSE PRICE SUMMARY
#====================================================

house_summary <-
  house |>
  
  group_by(county) |>
  
  summarise(
    
    Number_of_Properties = n(),
    
    Mean_Price = mean(price, na.rm=TRUE),
    
    Median_Price = median(price, na.rm=TRUE),
    
    Minimum_Price = min(price, na.rm=TRUE),
    
    Maximum_Price = max(price, na.rm=TRUE),
    
    Standard_Deviation = sd(price, na.rm=TRUE)
    
  )

write_csv(
  house_summary,
  "tables/Table_5_1_House_Summary.csv"
)

print(house_summary)

#====================================================
# HOUSE PRICE T TEST
#====================================================

house_ttest <-
  t.test(
    price~county,
    data=house
  )

capture.output(
  
  house_ttest,
  
  file="tables/Table_5_2_House_TTest.txt"
  
)

print(house_ttest)

#====================================================
# HOUSE PRICE ANOVA
#====================================================

house_anova <-
  aov(
    price~district,
    data=house
  )

capture.output(
  
  summary(house_anova),
  
  file="tables/Table_5_3_House_ANOVA.txt"
  
)

print(summary(house_anova))

#====================================================
# BROADBAND SUMMARY
#====================================================

broadband_summary <-
  
  broadband |>
  
  group_by(county) |>
  
  summarise(
    
    Number_of_Postcodes=n(),
    
    Mean_Download=mean(
      average_download_speed_mbit_s,
      na.rm=TRUE
    ),
    
    Median_Download=median(
      average_download_speed_mbit_s,
      na.rm=TRUE
    ),
    
    Minimum_Download=min(
      average_download_speed_mbit_s,
      na.rm=TRUE
    ),
    
    Maximum_Download=max(
      average_download_speed_mbit_s,
      na.rm=TRUE
    ),
    
    Standard_Deviation=sd(
      average_download_speed_mbit_s,
      na.rm=TRUE
    )
    
  )

write_csv(
  
  broadband_summary,
  
  "tables/Table_5_4_Broadband_Summary.csv"
  
)

print(broadband_summary)

#====================================================
# BROADBAND T TEST
#====================================================

broadband_ttest <-
  
  t.test(
    
    average_download_speed_mbit_s~county,
    
    data=broadband
    
  )

capture.output(
  
  broadband_ttest,
  
  file="tables/Table_5_5_Broadband_TTest.txt"
  
)

print(broadband_ttest)

#====================================================
# BROADBAND ANOVA
#====================================================

broadband_anova <-
  
  aov(
    
    average_download_speed_mbit_s~district,
    
    data=broadband
    
  )

capture.output(
  
  summary(broadband_anova),
  
  file="tables/Table_5_6_Broadband_ANOVA.txt"
  
)

print(summary(broadband_anova))

#====================================================
# CORRELATION
#====================================================

house_year <-
  
  house |>
  
  group_by(county,year) |>
  
  summarise(
    
    HousePrice=mean(price),
    
    .groups="drop"
    
  )

broadband_year <-
  
  broadband |>
  
  group_by(county) |>
  
  summarise(
    
    BroadbandSpeed=mean(
      average_download_speed_mbit_s,
      na.rm=TRUE
    ),
    
    .groups="drop"
    
  )

combined <-
  
  left_join(
    
    house_year,
    
    broadband_year,
    
    by="county"
    
  )

correlation <-
  
  cor.test(
    
    combined$HousePrice,
    
    combined$BroadbandSpeed
    
  )

capture.output(
  
  correlation,
  
  file="tables/Table_5_7_Correlation.txt"
  
)

print(correlation)

cat("\n")
cat("====================================\n")
cat("Statistical analysis completed.\n")
cat("====================================\n")
cat("Generated files:\n")
cat("Table_5_1_House_Summary.csv\n")
cat("Table_5_2_House_TTest.txt\n")
cat("Table_5_3_House_ANOVA.txt\n")
cat("Table_5_4_Broadband_Summary.csv\n")
cat("Table_5_5_Broadband_TTest.txt\n")
cat("Table_5_6_Broadband_ANOVA.txt\n")
cat("Table_5_7_Correlation.txt\n")