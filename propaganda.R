library(tidyverse)

survey_data <- read_csv("~/Desktop/Desktop/RStudio/data_science_mod/DSS/UA_survey.csv")

survey_data


district_data <- read_csv("~/Desktop/Desktop/RStudio/data_science_mod/DSS/UA_precincts.csv")

# Histogram
district_data |> 
  ggplot(aes(x = pro_russian, 
             fill = factor(russian_tv))) +
  geom_histogram(color = "white", alpha = 0.85) +
  scale_fill_brewer(palette = "Dark2") +
  theme_minimal() +
  theme(legend.position = "bottom")


district_data |> 
  mutate(pct_change = pro_russian - prior_pro_russian) |> 
  ggplot(aes(x = pct_change, 
             fill = factor(russian_tv))) +
  geom_histogram(color = "white", alpha = 0.85) +
  scale_fill_brewer(palette = "Dark2") +
  theme_minimal() +
  theme(legend.position = "bottom")

# Fit models

