# =====================================================
# ST5014CEM Coursework
# Broadband Cleaning + EDA
# =====================================================

library(tidyverse)
library(readr)
library(janitor)
library(stringr)

dir.create("cleaned", showWarnings = FALSE)
dir.create("charts", showWarnings = FALSE)

#----------------------------------------------------
# Read datasets
#----------------------------------------------------

broadband <- read_csv(
  "raw/BroadBandSpeed/broadband_speed.csv",
  show_col_types = FALSE
)

lookup <- read_csv(
  "raw/postcode_lookup.csv",
  show_col_types = FALSE
)

broadband <- clean_names(broadband)
lookup <- clean_names(lookup)

#----------------------------------------------------
# Remove spaces from BOTH postcode datasets
#----------------------------------------------------

broadband$postcode <-
  broadband$postcode |>
  str_replace_all(" ","") |>
  str_to_upper()

lookup$postcode <-
  lookup$pcds |>
  str_replace_all(" ","") |>
  str_to_upper()

#----------------------------------------------------
# Keep only postcode + district
#----------------------------------------------------

lookup_small <-
  lookup |>
  transmute(
    
    postcode,
    
    district=str_to_upper(ladnm)
    
  ) |>
  distinct()

#----------------------------------------------------
# Join
#----------------------------------------------------

broadband_clean <-
  broadband |>
  left_join(
    lookup_small,
    by="postcode"
  )

#----------------------------------------------------
# Assign county
#----------------------------------------------------

broadband_clean <-
  broadband_clean |>
  
  mutate(
    
    county=case_when(
      
      district %in% c(
        
        "BROADLAND",
        "BRECKLAND",
        "GREAT YARMOUTH",
        "KING'S LYNN AND WEST NORFOLK",
        "NORTH NORFOLK",
        "NORWICH",
        "SOUTH NORFOLK"
        
      ) ~ "NORFOLK",
      
      district %in% c(
        
        "BABERGH",
        "EAST SUFFOLK",
        "IPSWICH",
        "MID SUFFOLK",
        "WEST SUFFOLK"
        
      ) ~ "SUFFOLK",
      
      TRUE ~ NA_character_
      
    )
    
  )

#----------------------------------------------------
# Keep only Norfolk & Suffolk
#----------------------------------------------------

broadband_clean <-
  broadband_clean |>
  
  filter(
    
    county %in% c(
      "NORFOLK",
      "SUFFOLK"
    )
    
  ) |>
  
  distinct()

#----------------------------------------------------
# Save cleaned data
#----------------------------------------------------

write_csv(
  broadband_clean,
  "cleaned/broadband_clean.csv"
)

cat("Rows =",nrow(broadband_clean),"\n")

table(broadband_clean$county)

#=====================================================
# EDA
#=====================================================

#-----------------------------------------------------
# Boxplot Norfolk
#-----------------------------------------------------

norfolk <-
  broadband_clean |>
  filter(county=="NORFOLK")

p1<-
  
  ggplot(
    
    norfolk,
    
    aes(
      
      reorder(
        district,
        average_download_speed_mbit_s,
        median
      ),
      
      average_download_speed_mbit_s,
      
      fill=district
      
    )
    
  )+
  
  geom_boxplot()+
  
  coord_flip()+
  
  theme_minimal()+
  
  theme(
    legend.position="none"
  )+
  
  labs(
    
    title="Average Broadband Speed by Norfolk District",
    
    x="District",
    
    y="Average Download Speed (Mbps)"
    
  )

ggsave(
  
  "charts/Figure_4_6_Norfolk_Boxplot.png",
  
  p1,
  
  width=8,
  
  height=6,
  
  dpi=300
  
)

#-----------------------------------------------------
# Boxplot Suffolk
#-----------------------------------------------------

suffolk<-
  
  broadband_clean |>
  
  filter(
    
    county=="SUFFOLK"
    
  )

p2<-
  
  ggplot(
    
    suffolk,
    
    aes(
      
      reorder(
        
        district,
        
        average_download_speed_mbit_s,
        
        median
        
      ),
      
      average_download_speed_mbit_s,
      
      fill=district
      
    )
    
  )+
  
  geom_boxplot()+
  
  coord_flip()+
  
  theme_minimal()+
  
  theme(
    
    legend.position="none"
    
  )+
  
  labs(
    
    title="Average Broadband Speed by Suffolk District",
    
    x="District",
    
    y="Average Download Speed (Mbps)"
    
  )

ggsave(
  
  "charts/Figure_4_7_Suffolk_Boxplot.png",
  
  p2,
  
  width=8,
  
  height=6,
  
  dpi=300
  
)

#-----------------------------------------------------
# Norfolk stacked bar
#-----------------------------------------------------

norfolk_bar<-
  
  norfolk |>
  
  group_by(district)|>
  
  summarise(
    
    Average=mean(
      average_download_speed_mbit_s,
      na.rm=TRUE
    ),
    
    Maximum=mean(
      maximum_download_speed_mbit_s,
      na.rm=TRUE
    )
    
  )|>
  
  pivot_longer(
    
    Average:Maximum,
    
    names_to="Type",
    
    values_to="Speed"
    
  )

p3<-
  
  ggplot(
    
    norfolk_bar,
    
    aes(
      
      district,
      
      Speed,
      
      fill=Type
      
    )
    
  )+
  
  geom_col()+
  
  coord_flip()+
  
  theme_minimal()+
  
  labs(
    
    title="Average vs Maximum Download Speed (Norfolk)",
    
    x="District",
    
    y="Speed (Mbps)"
    
  )

ggsave(
  
  "charts/Figure_4_8_Norfolk_Stacked.png",
  
  p3,
  
  width=8,
  
  height=6,
  
  dpi=300
  
)

#-----------------------------------------------------
# Suffolk stacked bar
#-----------------------------------------------------

suffolk_bar<-
  
  suffolk |>
  
  group_by(district)|>
  
  summarise(
    
    Average=mean(
      average_download_speed_mbit_s,
      na.rm=TRUE
    ),
    
    Maximum=mean(
      maximum_download_speed_mbit_s,
      na.rm=TRUE
    )
    
  )|>
  
  pivot_longer(
    
    Average:Maximum,
    
    names_to="Type",
    
    values_to="Speed"
    
  )

p4<-
  
  ggplot(
    
    suffolk_bar,
    
    aes(
      
      district,
      
      Speed,
      
      fill=Type
      
    )
    
  )+
  
  geom_col()+
  
  coord_flip()+
  
  theme_minimal()+
  
  labs(
    
    title="Average vs Maximum Download Speed (Suffolk)",
    
    x="District",
    
    y="Speed (Mbps)"
    
  )

ggsave(
  
  "charts/Figure_4_9_Suffolk_Stacked.png",
  
  p4,
  
  width=8,
  
  height=6,
  
  dpi=300
)

cat("Broadband charts created successfully.\n")




dim(broadband_clean)

table(broadband_clean$county)

head(broadband_clean)

summary(broadband_clean$average_download_speed_mbit_s)