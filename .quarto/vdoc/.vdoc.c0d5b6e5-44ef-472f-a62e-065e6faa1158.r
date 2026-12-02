#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
library(gridExtra)
library(tidyverse)
library(knitr)
library(cowplot)
library(moderndive)
library(broom)
knitr::opts_chunk$set(
echo = FALSE,
include = TRUE,
warning = FALSE,
message = FALSE,
results = "markup",
fig.width = 6,
fig.height = 3.5,
fig.align = "center",
out.width = "80%"
)
#
#
#
### Read in data
toronto <- read_csv("toronto_neighbourhoods_STA130.csv")

#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
cut_off <- median(toronto$median_household_income)

toronto <- toronto |>
  mutate(income_group = case_when(
           median_household_income >= cut_off ~ "Higher",
           median_household_income < cut_off ~ "Lower"),
         income_group = factor(income_group, levels = c("Lower", "Higher")))
#
#
#
#Your plot code here 
toronto |>
  ggplot(aes(x=income_group, y=pct_renters_30plus_shelter)) +
  geom_boxplot() +
  labs(title = "Renter households", x = "Income group", y = "% spending 30%+ on shelter")

toronto |>
  ggplot(aes(x=income_group, y=pct_owners_30plus_shelter)) +
  geom_boxplot() +
  labs(title = "Owner households", x = "Income group", y = "% spending 30%+ on shelter")
#
#
#
#
#
#Your summary table here
toronto |>
  group_by(`Income group` = income_group) |>
  summarise(Count = n(),
            `Median rent ($)` = round(median(median_monthly_rent), 1),
            `Renter burden (%)` = round(median(pct_renters_30plus_shelter), 1),
            `Owner burden (%)` = round(median(pct_owners_30plus_shelter), 1)) |>
  kable(caption = "Median housing cost measures by income group")
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#Your plot code here 

playground <- toronto |> mutate(num_play_splash_per_1k_children = ((num_playgrounds
                                      + num_splash_pads)/(population*(pct_children/100))*1000))
                                      
scatterplot <- playground |> ggplot(aes(x=pct_children, y=num_play_splash_per_1k_children)) +
              geom_point() +
              geom_smooth(method = "lm", se = FALSE) +
              labs(title = "Child Concentration vs Service Level of Playgrounds and Splash pads",
                  x = "Percentage of Residents Aged 0-14",
                   y = "Number of Playgrounds and Splash Pads per 1000 Children")


scatterplot

#
#
#
#Your plot code here 

playground <- toronto |> mutate(num_play_splash_per_1k_children = ((num_playgrounds
                                      + num_splash_pads)/(population*(pct_children/100))*1000))
                                      
scatterplot <- playground |> ggplot(aes(x=pct_children, y=num_play_splash_per_1k_children)) +
              geom_point() +
              geom_smooth(method = "lm", se = FALSE) +
              labs(title = "Child Concentration vs Service Level of Playgrounds and Splash pads",
                  x = "Percentage of Residents Aged 0-14",
                   y = "Number of Playgrounds and Splash Pads per 1000 Children")


scatterplot

#
#
#
#
#
#Your summary table here

# Here is an example of a nicely formatted table, using the kable function

model1 <- lm(num_play_splash_per_1k_children ~ pct_children, data = playground)


model1 |> tidy() |> select(term, estimate) |>
  kable(caption = "Linear Regression Model of the Concentration of Children vs Level of Service of Playgrounds and Splash Pads")

#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
Q3_toronto <- toronto |> 
  mutate(category_walk_pct = case_when(pct_walk_commuters <= 15 ~ 'low',
                                        pct_walk_commuters <= 30 ~ 'medium',
                                        pct_walk_commuters > 30 ~ 'high'))

#
#
#
Q3_toronto |>
  ggplot(aes(x = pct_walk_commuters,
             y = takeout_food_per_km2, 
             color = category_walk_pct)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    x = "Percentage of Walking Commuters",
    y = "Takeout Establishments per km²",
    title = "Walking Commuters (grouped by rank) vs. Takeout Density "
  )
#
#
#
#
#
Q3_toronto |>
  group_by(category_walk_pct) |>
  summarise(
    Count = n(),
    Mean_Walk = mean(pct_walk_commuters, na.rm = TRUE),
    Median_Takeout = median(takeout_food_per_km2, na.rm = TRUE),
    Mean_Takeout = mean(takeout_food_per_km2, na.rm = TRUE)
  ) |>
  kable(digits = 2)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
toronto <- toronto |>
  mutate(parkland_per_resident = (park_area_km2*1000000)/population)
#
#
#
#Your plot code here 
parkland_plot <- toronto |>
  ggplot(aes(x=pct_highrise, y=parkland_per_resident, color = toronto_region)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Share of high-rise buildings vs. parkland per resident in Toronto neighbourhoods",
    x = "Occupied dwellings in high-rise apartments (%)",
    y = "Area of parkland per person (m2)")

parkland_plot
```
#
#
#
#Your summary table here
parkland_model <- lm(parkland_per_resident ~ pct_highrise + toronto_region, data = toronto)

parkland_model |>
  tidy() |>
  kable(caption = "Linear Regression Model of the Percentage of High-rise buildings vs. Parkland per Resident (m2)")
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
