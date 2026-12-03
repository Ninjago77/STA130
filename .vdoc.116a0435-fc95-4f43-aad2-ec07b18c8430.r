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
  filter(parkland_per_resident < 200) |>
  ggplot(aes(x=pct_highrise, y=parkland_per_resident, 
  color = toronto_region, 
  caption = )) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Share of high-rise buildings vs. parkland per resident in Toronto neighbourhoods",
    x = "Occupied dwellings in high-rise apartments (%)",
    y = "Area of parkland per person ($m^2$)")

parkland_plot
#
#
#
#
#
#Your summary table here
parkland_model <- lm(parkland_per_resident ~ pct_highrise + toronto_region, data = toronto)

parkland_model |>
  tidy() |>
  select(term, estimate, p.value) |>
  mutate(term=c("Intercept (Etobicoke York CC)", 
  "High-rise (%)", 
  "North York CC", 
  "Scarborough CC, 
  Toronto and East York CC"),
  estimate = round(estimate, 3)
  p.value = round(p.value, 3))
  kable(col.names = c("Term", "Estimate", "p-value"), 
  caption = "Linear Regression Model of the Percentage of High-rise buildings vs. Parkland per Resident ($m^2$)")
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
set.seed(130)

# make binary 0/1 outcome
q5_data <- toronto |>
  mutate(has_ent = ifelse(has_entertainment == "Yes", 1, 0))

# train / test split
train_rows <- sample(1:nrow(q5_data), size = 118)
train_data <- q5_data |> slice(train_rows)
test_data  <- q5_data |> slice(-train_rows)

# fit logistic models
mod1 <- glm(has_ent ~ eating_establishments_per_km2,
            data = train_data, family = "binomial")
mod2 <- glm(has_ent ~ eating_establishments_per_km2 + median_household_income,
            data = train_data, family = "binomial")

# predict probabilities on test data
pred1 <- mod1 |> augment(newdata = test_data, type.predict = "response")
pred2 <- mod2 |> augment(newdata = test_data, type.predict = "response")
#
#
#
# sigmoid curve plot
p_sigmoid <- q5_data |>
  ggplot(aes(x = eating_establishments_per_km2, y = has_ent)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"), se = FALSE) +
  geom_hline(yintercept = 0.5, linetype = "dashed") +
  coord_cartesian(xlim = c(0, 80)) +
  labs(
    title = "Restaurant Density vs. Entertainment Venues",
    x = "Eating Establishments per km²",
    y = "Probability of Entertainment Venue"
  ) +
  theme_minimal()

# ROC data for both models
roc1 <- pred1 |>
  arrange(desc(.fitted)) |>
  mutate(
    fpr = cumsum(has_ent == 0) / sum(has_ent == 0),
    tpr = cumsum(has_ent == 1) / sum(has_ent == 1),
    Model = "Restaurants only"
  )

roc2 <- pred2 |>
  arrange(desc(.fitted)) |>
  mutate(
    fpr = cumsum(has_ent == 0) / sum(has_ent == 0),
    tpr = cumsum(has_ent == 1) / sum(has_ent == 1),
    Model = "Restaurants + Income"
  )

p_roc <- bind_rows(roc1, roc2) |>
  ggplot(aes(x = fpr, y = tpr, color = Model)) +
  geom_line(linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dotted") +
  labs(
    title = "ROC Curves (Test Set)",
    x = "1 - Specificity (False Positive Rate)",
    y = "Sensitivity (True Positive Rate)",
    color = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

plot_grid(p_sigmoid, p_roc, ncol = 2)
#
#
#
#
#
bind_rows(
  pred1 |> mutate(Model = "Restaurants only"),
  pred2 |> mutate(Model = "Restaurants + Income")
) |>
  mutate(pred_class = ifelse(.fitted >= 0.5, 1, 0)) |>
  group_by(Model) |>
  summarise(
    Accuracy = round(mean(pred_class == has_ent), 3),
    Sensitivity = round(sum(pred_class == 1 & has_ent == 1) / sum(has_ent == 1), 3),
    Specificity = round(sum(pred_class == 0 & has_ent == 0) / sum(has_ent == 0), 3)
  ) |>
  kable(caption = "Test Set Classification Performance (Cutoff = 0.5)")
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
