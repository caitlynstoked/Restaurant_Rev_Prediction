library(tidyverse) # metapackage of all tidyverse packages 
library(randomForest) 
library(dplyr) 
library(ggplot2) 
library(caret) 
library(janitor) 
library(vroom)
library(tidymodels)

train <- vroom("train.csv") %>% 
  clean_names() 
test <- vroom("test.csv") %>% 
  clean_names() 
# Pulling the Ids from the test data for the submission file 
test.id <- test %>% select(id) 
# Histogram of restaurant revenue 
ggplot(data = train, aes(revenue)) +
  geom_histogram(binwidth = 1000000) +
  scale_x_continuous(name = "Revenue", labels = scales::comma) +
  theme_minimal() 
test$revenue <- NA 
# Removing outliers 
train <- train[train$revenue < 15000000,] 
# Combining the train and test set 
combined <- rbind(train, test) 
# Creating a date-type variable from the open_date variable 
combined$date <- as.Date(combined$open_date, format = "%m/%d/%Y")

combined$day <- as.numeric(format(combined$date, format = "%d")) 
combined$month <- as.factor(format(combined$date, format = "%m")) 
combined$year <- as.factor(format(combined$date, format = "%Y")) 
# Creating a days variable to represent the total number of days the restaurant has been open 

combined$days <- as.numeric(as.Date("2014-05-23") - combined$date) 
train <- combined %>% filter(!is.na(revenue)) %>% 
  select(-c(id, open_date, date)) 
test <- combined %>% filter(is.na(revenue)) %>% 
  select(-c(id, open_date, date, revenue)) 

set.seed(17) 

train_rf_model <- function(train_data, ntree = 500, mtry = NULL, nodesize = 5) {
  randomForest(
    formula = revenue ~ .,
    data = train_data,
    ntree = ntree,
    mtry = mtry,        # if NULL, RF uses default = sqrt(p)
    nodesize = nodesize
  )
}
tune_grid <- expand.grid(
  ntree = c(300, 500, 700),
  mtry = c(NULL, 5, 7, 10),
  nodesize = c(3, 5, 7)
)
results <- list()
errors <- c()

for (i in 1:nrow(tune_grid)) {
  params <- tune_grid[i, ]
  
  model <- train_rf_model(
    train_data = train,
    ntree = params$ntree,
    mtry = ifelse(is.na(params$mtry), NULL, params$mtry),
    nodesize = params$nodesize
  )
  
  pred <- predict(model, train)
  mse <- mean((train$revenue - pred)^2)
  
  results[[i]] <- model
  errors[i] <- mse
}

best_idx <- which.min(errors)
best_model <- results[[best_idx]]

best_params <- tune_grid[best_idx, ]
best_params

submission <- data.frame(
  Id = test.id$id,
  Prediction = predict(best_model, test)
)

write.csv(submission, "rf_tuned.csv", row.names = FALSE)
vroom_write(submission, "./rf_tuned.csv", delim = ",")


# Models that worked less well below

# rec <- recipe(revenue ~ ., data = train) %>%
#   step_novel(all_nominal_predictors()) |> 
#   step_dummy(all_nominal_predictors()) %>% 
#   step_zv(all_predictors())
# xgb_spec <- boost_tree(
#   trees = 1000,
#   learn_rate = 0.05,
#   tree_depth = 6
# ) %>% 
#   set_engine("xgboost") %>% 
#   set_mode("regression")
# 
# wf_xgb <- workflow() %>%
#   add_model(xgb_spec) %>%
#   add_recipe(rec)
# 
# fit_xgb <- fit(wf_xgb, data = train)
# 
# sub_xgb <- data.frame(
#   Id = test.id$id,
#   Prediction = predict(fit_xgb, new_data = test)$.pred
# )
# 
# write.csv(sub_xgb, "xgb.csv", row.names = FALSE)
# 
# 
# fit_ranger <- ranger(
#   revenue ~ ., 
#   data = train,
#   num.trees = 1000,
#   importance = "impurity"
# )
# 
# sub_ranger <- data.frame(
#   Id = test.id$id,
#   Prediction = predict(fit_ranger, test)$predictions
# )
# 
# write.csv(sub_ranger, "ranger.csv", row.names = FALSE)
# 
# 
# remotes::install_github("catboost/catboost", subdir = "catboost/R-package")
# 
# library(kknn)
# 
# # Fit KNN model
# fit_knn <- kknn(
#   formula = revenue ~ .,
#   train = train,
#   test = test,
#   k = 50,              # you can tune this
#   distance = 2,        # Euclidean distance
#   kernel = "optimal"   # best default
# )
# 
# # Predictions
# pred_knn <- fitted(fit_knn)
# 
# # Create submission file
# submission_knn <- data.frame(
#   Id = test.id$id,
#   Prediction = pred_knn
# )
# 
# vroom_write(submission_knn, "knn.csv", delim = ",")
# 
# 
