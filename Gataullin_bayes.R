
library(e1071)
data <- read.csv("C:/Users/arthur/PROG/r_practice/bayes_class/nbtrain.csv")
head(data)
str(data)

train_data <- data[1:9010, ]
test_data <- data[9011:10010, ]

nb_model <- naiveBayes(income ~ age + sex + educ, data = train_data)

print(nb_model$apriori / sum(nb_model$apriori))

print(nb_model$tables)

predictions <- predict(nb_model, test_data)

conf_matrix <- table(Факт = test_data$income, Прогноз = predictions)
print(conf_matrix)

overall_error <- 1 - sum(diag(conf_matrix)) / sum(conf_matrix)
print(overall_error)

class_errors <- numeric(nrow(conf_matrix))

for(i in 1:nrow(conf_matrix)) {
  class_errors[i] <- 1 - (conf_matrix[i,i] / sum(conf_matrix[i,]))
}

for(i in 1:length(class_errors)) {
  print(class_errors[i])
}

prob <- nb_model$tables$sex
print(prob)




model_a <- naiveBayes(sex ~ age + educ + income, data = train_data)
predictions_a <- predict(model_a, test_data)
conf_matrix_a <- table(Факт = test_data$sex, Прогноз = predictions_a)
print(conf_matrix_a)

total_error_a <- 1 - sum(diag(conf_matrix_a)) / sum(conf_matrix_a)
print(total_error_a)
female_error <- 1 - (conf_matrix_a["F", "F"] / sum(conf_matrix_a["F", ]))
print(female_error)
male_error <- 1 - (conf_matrix_a["M", "M"] / sum(conf_matrix_a["M", ]))
print(male_error)

print(model_a$apriori / sum(model_a$apriori))

print(model_a$tables)




females <- train_data[train_data$sex == "F", ]
males <- train_data[train_data$sex == "M", ]

females_balanced <- females[sample(nrow(females), 3500), ]
males_balanced <- males[sample(nrow(males), 3500), ]

balanced_train <- rbind(females_balanced, males_balanced)

model_b <- naiveBayes(sex ~ age + educ + income, data = balanced_train)

print(model_b$apriori / sum(model_b$apriori))

print(model_b$tables)

predictions_b <- predict(model_b, test_data)
conf_matrix_b <- table(Факт = test_data$sex, Прогноз = predictions_b)
print(conf_matrix_b)

total_error_b <- 1 - sum(diag(conf_matrix_b)) / sum(conf_matrix_b)
print(total_error_b)
female_error_b <- 1 - (conf_matrix_b["F", "F"] / sum(conf_matrix_b["F", ]))
print(female_error_b)
male_error_b <- 1 - (conf_matrix_b["M", "M"] / sum(conf_matrix_b["M", ]))
print(male_error_b)

