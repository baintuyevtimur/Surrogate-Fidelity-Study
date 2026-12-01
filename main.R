# Goal:
# 1. Load regression data
# 2. Train a decision tree (teacher)
# 3. Train surrogate models
# 4. Evaluate fidelity

# Повторять эскперимент много раз с разными случайными генерациями данных
# Потихоньку выностить проект в функции и отдельные файлы
# Фиксировать процесс в журнал и в GIT.

library(tidyverse)
library(rpart)
library(rpart.plot)

set.seed(42)


# 1. Load data ------------------------------------------------------------
#### реальные данные - это прикладной эксперимент
#### simulation study - это сгенерированные данные.
#### ! Заменить на Data-generating mechanisms (DGM) — генерация данных
data <- read_csv("data/ozone_kang2026.csv")

glimpse(data)
sum(is.na(data))

target <- "Y_ozone"
predictors <- setdiff(names(data), target)


# 2. Split data -----------------------------------------------------------

train <- data %>% slice_sample(prop = 0.5)

remaining <- data %>%
  anti_join(train, by = names(data))

test <- remaining %>% slice_sample(prop = 0.6)

valid <- remaining %>%
  anti_join(test, by = names(data))


# 3. Train teacher model --------------------------------------------------
##### XGBoost и другие модели
tree_teacher <- rpart(
  reformulate(predictors, response = target),
  data = train,
  method = "anova"
)

print(tree_teacher)
rpart.plot(tree_teacher)


# 4. Evaluate teacher performance ----------------------------------------

teacher_pred_test <- predict(
  tree_teacher,
  newdata = test %>% select(all_of(predictors))
)

actual_test <- test[[target]]

teacher_rmse <- sqrt(mean((teacher_pred_test - actual_test)^2))
teacher_mae <- mean(abs(teacher_pred_test - actual_test))

teacher_r2 <- 1 -
  sum((teacher_pred_test - actual_test)^2) /
    sum((actual_test - mean(actual_test))^2)

cat(sprintf(
  "\nTeacher performance\nRMSE: %.3f\nMAE: %.3f\nR2: %.3f\n",
  teacher_rmse,
  teacher_mae,
  teacher_r2
))


# 5. Prepare surrogate training data --------------------------------------

teacher_pred_surrogate <- predict(
  tree_teacher,
  newdata = test %>% select(all_of(predictors))
)

surrogate_train <- test %>%
  select(all_of(predictors)) %>%
  mutate(teacher_pred = teacher_pred_surrogate)


# 6. Train linear regression surrogate -----------------------------------
#### рассмотреть COSSO и MASR
lm_surrogate <- lm(
  reformulate(predictors, response = "teacher_pred"),
  data = surrogate_train
)

summary(lm_surrogate)

teacher_pred_valid <- predict(
  tree_teacher,
  newdata = valid %>% select(all_of(predictors))
)

lm_pred_valid <- predict(
  lm_surrogate,
  newdata = valid %>% select(all_of(predictors))
)


# 7. Evaluate linear surrogate fidelity ----------------------------------
#### сложность суррогата, стабильность, вычислительные зартраты
#### оценка неопределенности
#### графики и диагностика

lm_fidelity_rmse <- sqrt(mean(
  (lm_pred_valid - teacher_pred_valid)^2
))

lm_fidelity_mae <- mean(abs(
  lm_pred_valid - teacher_pred_valid
))

lm_fidelity_r2 <- 1 -
  sum((lm_pred_valid - teacher_pred_valid)^2) /
    sum((teacher_pred_valid - mean(teacher_pred_valid))^2)

cat(sprintf(
  "\nLinear surrogate fidelity\nRMSE: %.3f\nMAE: %.3f\nR2: %.3f\n",
  lm_fidelity_rmse,
  lm_fidelity_mae,
  lm_fidelity_r2
))


# 8. Train decision tree surrogate ---------------------------------------

tree_surrogate <- rpart(
  reformulate(predictors, response = "teacher_pred"),
  data = surrogate_train,
  method = "anova"
)

print(tree_surrogate)
rpart.plot(tree_surrogate)

tree_pred_valid <- predict(
  tree_surrogate,
  newdata = valid %>% select(all_of(predictors))
)


# 9. Evaluate decision tree surrogate fidelity ---------------------------

tree_fidelity_rmse <- sqrt(mean(
  (tree_pred_valid - teacher_pred_valid)^2
))

tree_fidelity_mae <- mean(abs(
  tree_pred_valid - teacher_pred_valid
))

tree_fidelity_r2 <- 1 -
  sum((tree_pred_valid - teacher_pred_valid)^2) /
    sum((teacher_pred_valid - mean(teacher_pred_valid))^2)

cat(sprintf(
  "\nDecision tree surrogate fidelity\nRMSE: %.3f\nMAE: %.3f\nR2: %.3f\n",
  tree_fidelity_rmse,
  tree_fidelity_mae,
  tree_fidelity_r2
))
