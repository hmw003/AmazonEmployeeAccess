library(tidyverse)
library(ggmosaic)
library(embed)
library(tidymodels)
library(vroom)

train <- vroom("train.csv")
test <- vroom("test.csv")

rFormula <- ACTION ~ .
# Action is what we are looking at with every other
#column being a predictor


my_recipe <- recipe(rFormula, data=train) %>%
  step_mutate(across(where(is.numeric), as.factor)) %>% #Convert all numeric to factor
  step_other(all_nominal_predictors() , threshold = .01) %>% #Combine rare categories into "other"
  step_lencode_mixed( all_nominal_predictors(),outcome = vars(ACTION)) #target encoding

my_prep <- prep(my_recipe)
baked <- bake(my_prep, new_data = train)

dim(baked)
#10 columns

# 1 Target distribution
ggplot(train, aes(x = ACTION)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Distribution of ACTION", x = "ACTION", y = "Count")

# 2 Proportion of ACTION by RESOURCE (top 10 resources for readability)
top_resources <- train %>%
  count(RESOURCE, sort = TRUE) %>%
  slice_max(n, n = 10) %>%
  pull(RESOURCE)

ggplot(train %>% filter(RESOURCE %in% top_resources), 
       aes(x = RESOURCE, fill = factor(ACTION))) +
  geom_bar(position = "fill") +
  labs(title = "Proportion of ACTION by Top RESOURCE", 
       x = "RESOURCE", y = "Proportion") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
