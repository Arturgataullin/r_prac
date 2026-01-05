library(readr)
library(readxl)
library(dplyr)
library(dplyr)   
library(purrr)    

survey <- read.csv("C:/Users/arthur/PROG/r_practice/logistic_regr/survey.csv")

survey$constant <- 1

survey$price20 <- ifelse(survey$Price == 20, 1, 0)
survey$price30 <- ifelse(survey$Price == 30, 1, 0)

survey$mydepv_bool <- as.logical(survey$MYDEPV)
str(survey)

survey2 <- survey %>%
  mutate(
    independent_vars = pmap(list(constant, Age, Income, price20, price30), c)
  ) %>%
  select(mydepv_bool, independent_vars)
head(survey2)

model <- glm(mydepv_bool ~ Age + Income + price20 + price30, 
             data = survey, 
             family = binomial)
summary(model)

coefficients <- coef(model)
coefficients

income_coef <- coefficients["Income"]
odds_ratio_income <- exp(income_coef)
percent_change_income <- (odds_ratio_income - 1) * 100

price30_coef <- coefficients["price30"]
odds_ratio_price <- exp(price30_coef)
percent_change_price <- (odds_ratio_price - 1) * 100


survey$prediction <- predict(model, type = "response")

survey <- survey %>%
  mutate(
    linear_comb = coef(model)[1] + 
      coef(model)[2] * Age + 
      coef(model)[3] * Income +
      coef(model)[4] * price20 +
      coef(model)[5] * price30,
    
    odds_ratio = exp(linear_comb),
    
    my_prediction = odds_ratio / (1 + odds_ratio)
  )


sum_actual <- sum(survey$mydepv)
sum_predicted <- sum(survey$prediction)


pers1 <- data.frame(
  Age = 25,
  Income = 58,
  price20 = 1,
  price30 = 0
)

probability1 <- predict(model, newdata = pers1, type = "response")

pers2 <- data.frame(
  Age = 70, 
  Income = 30.061,
  price20 = 0,
  price30 = 1
)

str(pers2)

probability2 <- predict(model, newdata = pers2, type = "response")




