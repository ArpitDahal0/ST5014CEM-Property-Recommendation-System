# =====================================================
# ST5014CEM
# Machine Learning Analysis
# House Price Prediction
# =====================================================

library(tidyverse)
library(readr)
library(janitor)

dir.create("models", showWarnings = FALSE)
dir.create("charts", showWarnings = FALSE)
dir.create("tables", showWarnings = FALSE)

#------------------------------------------------------
# Read cleaned dataset
#------------------------------------------------------

house <- read_csv(
  "cleaned/house_prices_clean.csv",
  show_col_types = FALSE
)

house <- clean_names(house)

#------------------------------------------------------
# Data Cleaning
#------------------------------------------------------

house <- house %>%
  filter(!is.na(price)) %>%
  filter(price > 0)

house$property_type <- as.factor(house$property_type)
house$county <- as.factor(house$county)
house$district <- as.factor(house$district)
house$year <- as.factor(house$year)

#------------------------------------------------------
# Select Variables
#------------------------------------------------------

ml_data <- house %>%
  select(
    price,
    county,
    district,
    property_type,
    year
  )

#------------------------------------------------------
# Train/Test Split
#------------------------------------------------------

set.seed(123)

index <- sample(
  1:nrow(ml_data),
  size = 0.8 * nrow(ml_data)
)

train <- ml_data[index, ]
test <- ml_data[-index, ]

cat("Training rows :", nrow(train), "\n")
cat("Testing rows  :", nrow(test), "\n")

#------------------------------------------------------
# Linear Regression Model
#------------------------------------------------------

model <- lm(
  
  price ~
    
    county +
    
    district +
    
    property_type +
    
    year,
  
  data = train
  
)

#------------------------------------------------------
# Save Model
#------------------------------------------------------

saveRDS(
  
  model,
  
  "models/house_price_model.rds"
  
)

capture.output(
  
  summary(model),
  
  file="models/model_summary.txt"
  
)

cat("Model saved successfully.\n")

#------------------------------------------------------
# Predictions
#------------------------------------------------------

predictions <- predict(
  
  model,
  
  newdata=test
  
)

results <- data.frame(
  
  Actual=test$price,
  
  Predicted=predictions
  
)

write_csv(
  
  results,
  
  "tables/Table_6_1_Predictions.csv"
  
)

#------------------------------------------------------
# Accuracy Metrics
#------------------------------------------------------

RMSE <- sqrt(
  
  mean(
    
    (results$Actual-results$Predicted)^2
    
  )
  
)

MAE <- mean(
  
  abs(
    
    results$Actual-results$Predicted
    
  )
  
)

R2 <- cor(
  
  results$Actual,
  
  results$Predicted
  
)^2

metrics <- tibble(
  
  Metric=c(
    
    "RMSE",
    
    "MAE",
    
    "R_Squared"
    
  ),
  
  Value=c(
    
    RMSE,
    
    MAE,
    
    R2
    
  )
  
)

write_csv(
  
  metrics,
  
  "tables/Table_6_2_Model_Metrics.csv"
  
)

print(metrics)

#------------------------------------------------------
# Figure 6.1
# Actual vs Predicted
#------------------------------------------------------

p1 <-
  
  ggplot(
    
    results,
    
    aes(
      
      Actual,
      
      Predicted
      
    )
    
  )+
  
  geom_point(
    
    alpha=.25,
    
    colour="steelblue"
    
  )+
  
  geom_smooth(
    
    method="lm",
    
    colour="red",
    
    se=FALSE
    
  )+
  
  theme_minimal()+
  
  labs(
    
    title="Actual vs Predicted House Prices",
    
    x="Actual Price (£)",
    
    y="Predicted Price (£)"
    
  )

ggsave(
  
  "charts/Figure_6_1_Actual_vs_Predicted.png",
  
  p1,
  
  width=8,
  
  height=6,
  
  dpi=300
  
)

#------------------------------------------------------
# Figure 6.2
# Residual Plot
#------------------------------------------------------

results$Residual <- results$Actual - results$Predicted

p2 <-
  ggplot(
    results,
    aes(
      Predicted,
      Residual
    )
  )+
  geom_point(
    alpha=0.25,
    colour="darkgreen"
  )+
  geom_hline(
    yintercept=0,
    colour="red",
    linewidth=1
  )+
  theme_minimal()+
  labs(
    title="Residual Plot",
    x="Predicted Price (£)",
    y="Residual (£)"
  )

ggsave(
  "charts/Figure_6_2_Residuals.png",
  p2,
  width=8,
  height=6,
  dpi=300
)

#------------------------------------------------------
# Figure 6.3
# Error Distribution
#------------------------------------------------------

p3 <-
  ggplot(
    results,
    aes(Residual)
  )+
  geom_histogram(
    bins=40,
    fill="steelblue",
    colour="black"
  )+
  theme_minimal()+
  labs(
    title="Distribution of Prediction Errors",
    x="Prediction Error (£)",
    y="Frequency"
  )

ggsave(
  "charts/Figure_6_3_Error_Distribution.png",
  p3,
  width=8,
  height=6,
  dpi=300
)

#------------------------------------------------------
# Figure 6.4
# Average House Price by Property Type
#------------------------------------------------------

property_summary <-
  house %>%
  group_by(property_type) %>%
  summarise(
    AveragePrice=mean(price,na.rm=TRUE),
    .groups="drop"
  )

p4 <-
  ggplot(
    property_summary,
    aes(
      reorder(property_type,AveragePrice),
      AveragePrice,
      fill=property_type
    )
  )+
  geom_col()+
  theme_minimal()+
  theme(
    legend.position="none"
  )+
  labs(
    title="Average House Price by Property Type",
    x="Property Type",
    y="Average Price (£)"
  )

ggsave(
  "charts/Figure_6_4_Property_Type.png",
  p4,
  width=8,
  height=6,
  dpi=300
)

#------------------------------------------------------
# Figure 6.5
# Average House Price by Year
#------------------------------------------------------

year_summary <-
  house %>%
  group_by(year) %>%
  summarise(
    AveragePrice=mean(price,na.rm=TRUE),
    .groups="drop"
  )

p5 <-
  ggplot(
    year_summary,
    aes(
      as.numeric(as.character(year)),
      AveragePrice
    )
  )+
  geom_line(
    linewidth=1.2,
    colour="blue"
  )+
  geom_point(
    size=3,
    colour="red"
  )+
  theme_minimal()+
  labs(
    title="Average House Price by Year",
    x="Year",
    y="Average Price (£)"
  )

ggsave(
  "charts/Figure_6_5_Yearly_Price_Trend.png",
  p5,
  width=8,
  height=6,
  dpi=300
)

#------------------------------------------------------
# Variable Importance (Absolute Coefficients)
#------------------------------------------------------

coef_table <-
  as.data.frame(summary(model)$coefficients)

coef_table$Variable <- rownames(coef_table)

coef_table <-
  coef_table %>%
  filter(Variable!="(Intercept)") %>%
  mutate(
    Importance=abs(Estimate)
  ) %>%
  arrange(desc(Importance))

write_csv(
  coef_table,
  "tables/Table_6_3_Model_Coefficients.csv"
)

top_coef <-
  coef_table %>%
  slice(1:15)

p6 <-
  ggplot(
    top_coef,
    aes(
      reorder(Variable,Importance),
      Importance
    )
  )+
  geom_col(fill="darkorange")+
  coord_flip()+
  theme_minimal()+
  labs(
    title="Top Model Coefficients",
    x="Variable",
    y="Absolute Coefficient"
  )

ggsave(
  "charts/Figure_6_6_Model_Coefficients.png",
  p6,
  width=9,
  height=7,
  dpi=300
)

#------------------------------------------------------
# Save Prediction Sample
#------------------------------------------------------

write_csv(
  head(results,1000),
  "tables/Table_6_4_Prediction_Sample.csv"
)

#------------------------------------------------------
# Final Output
#------------------------------------------------------

cat("\n")
cat("=========================================\n")
cat("Machine Learning Completed Successfully\n")
cat("=========================================\n")
cat("Generated files:\n")
cat("models/house_price_model.rds\n")
cat("models/model_summary.txt\n")
cat("tables/Table_6_1_Predictions.csv\n")
cat("tables/Table_6_2_Model_Metrics.csv\n")
cat("tables/Table_6_3_Model_Coefficients.csv\n")
cat("tables/Table_6_4_Prediction_Sample.csv\n")
cat("charts/Figure_6_1_Actual_vs_Predicted.png\n")
cat("charts/Figure_6_2_Residuals.png\n")
cat("charts/Figure_6_3_Error_Distribution.png\n")
cat("charts/Figure_6_4_Property_Type.png\n")
cat("charts/Figure_6_5_Yearly_Price_Trend.png\n")
cat("charts/Figure_6_6_Model_Coefficients.png\n")
cat("=========================================\n")