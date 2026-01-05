library(readr)
library(readxl)
library(dplyr)

zeta <- read.csv("C:/Users/arthur/PROG/r_practice/linear_regr/zeta.csv")

zeta_clean <- zeta[zeta$sex == "F", ]
zeta_clean <- zeta_clean[!duplicated(zeta_clean$meanhouseholdincome), ]
zeta_clean <- zeta_clean %>% select(-zcta, -sex)

zeta_filtered <- subset(zeta_clean, 
                        meaneducation > 8 & meaneducation < 18 &
                          meanhouseholdincome > 10000 & meanhouseholdincome < 200000 &
                          meanemployment > 0 & meanemployment < 3 &
                          meanage > 20 & meanage < 60)

zeta_filtered$log_income <- log10(zeta_filtered$meanhouseholdincome)

zeta_filtered <- zeta_filtered %>% rename(
  "age" = "meanage" ,
  "education" =  "meaneducation",
  "employment" = "meanemployment"
)

plot(zeta_filtered$age, zeta_filtered$log_income,
     xlab = "age", ylab = "log_income")

model_age <- lm(log_income ~ age, data = zeta_filtered)
abline(model_age, col = "red")
summary(model_age)


plot(zeta_filtered$education, zeta_filtered$log_income,
     xlab = "education", ylab = "log_income")
model_edu <- lm(log_income ~ education, data = zeta_filtered)
abline(model_edu, col = "red")
summary(model_edu)



model_multi <- lm(log_income ~ age + education + employment, data = zeta_filtered)
summary(model_multi)

income_increase <- (10^0.0920728 - 1) * 100

predicted <- predict(model_multi)
actual <- zeta_filtered$log_income

plot(actual, predicted,
     xlab = "log_income",
     ylab = "predicted log_income")

abline(0, 1, col = "red", lwd = 2)
abline(lm(predicted ~ actual), col = "blue")
