if (!require(arules)) install.packages("arules")
if (!require(arulesViz)) install.packages("arulesViz")
library(arules)
library(arulesViz)
library(readr)
library(readxl)


transactions <- read.transactions("C:/Users/arthur/PROG/r_practice/assoc_rules/AssociationRules.csv", 
                                  format = "basket", sep = " ")

summary(transactions)

frequent_items <- itemFrequency(transactions)
frequent_table <- sort(frequent_items, decreasing = TRUE)
itemFrequencyPlot(transactions, topN = 15, main = "frequent items")

transaction_sizes <-  sort(size(transactions), decreasing = TRUE)
print(transaction_sizes) 

rules_all <- apriori(transactions, parameter = list(support = 0.01, confidence = 0))
length(rules_all)

rules_50 <- apriori(transactions, parameter = list(support = 0.01, confidence = 0.5))
length(rules_50)

plot(rules_50, measure = c("support", "confidence"), shading = "lift")

plot(rules_all, measure = c("support", "lift"), shading = "confidence")

coincidence_rules <- rules_all[quality(rules_all)$support >= 0.1 & 
                                quality(rules_all)$lift < 1.5]
inspect(head(coincidence_rules, 100))

hight_conf_rules <- rules_all[quality(rules_all)$confidence > 0.8]

high_lift_rules <- sort(hight_conf_rules, by = "lift")
inspect(head((high_lift_rules), 10))
inspect(tail((high_lift_rules), 10))

plot(high_lift_rules, method = "matrix", measure = c("confidence", "lift"))  

highest_lift_rules <- head(sort(rules_all, by = "lift"), 3)
inspect(highest_lift_rules)
plot(highest_lift_rules, method = "graph")



train <- transactions[1:8000]
test <- transactions[8001:10000]
train_rules <- apriori(train, 
                       parameter = list(support = 0.01, confidence = 0.5))

test_rules <- apriori(test,
                      parameter = list(support = 0.01, confidence = 0.5))

length(train_rules)
length(test_rules)
common_rules <- intersect(train_rules, test_rules)
length(common_rules)

common_in_train <- train_rules[train_rules %in% common_rules]
common_in_test <- test_rules[test_rules %in% common_rules]

train_quality <- quality(common_in_train)
test_quality <- quality(common_in_test)

mean(quality(train_rules)$lift)
mean(quality(test_rules)$lift)

mean(train_quality$support)
mean(test_quality$support)

mean(train_quality$confidence)
mean(test_quality$confidence)

mean(train_quality$lift)
mean(test_quality$lift)

