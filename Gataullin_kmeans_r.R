library(ggplot2)
library(dplyr)
library(factoextra)

temp_env <- new.env() #создаю новое окружение чтобы не засорять основное 
load("C:/Users/arthur/PROG/r_practice/kmeans/income_elec_state.Rdata", envir = temp_env)
start_data <- temp_env$income_elec_state
head(start_data)

#преобразую данные
renamed_data <- start_data %>%
  rename(
    "mean_income" = income,
    "mean_electricity" = elec
  )

#применение kmeans для data с centers центров
kmeans_n_centers <- function(data, centers) {
  set.seed(123)
  kmeans <- kmeans(data, centers, nstart = 25)
  return(kmeans)
}

#нахождение нужный k методом локтя
optimal_k_find_by_elbow <-function(x) {
  wss_plot <- fviz_nbclust(x, kmeans, method = "wss", nstart = 25) +
    labs(title = "elbow method for optimal k log")
  return(wss_plot)
}

#визуализация кластеризации
simple_visualization <- function(data, kmeans_data) {
  p_a <- ggplot() +
    geom_point(aes(x = mean_income, y = mean_electricity, color = as.factor(kmeans_data$cluster)), 
               data = data, size = 3, alpha = 0.7) +
    geom_point(aes(x = mean_income, y = mean_electricity), 
               data = as.data.frame(kmeans_data$centers), 
               color = "black", size = 5, shape = 17)
  return(p_a)
}

simple_visualization_log <- function(data, kmeans_data) {
  p_a <- ggplot() +
    geom_point(aes(x = log_mean_income, y = log_mean_electricity, color = as.factor(kmeans_data$cluster)), 
               data = data, size = 3, alpha = 0.7) +
    geom_point(aes(x = log_mean_income, y = log_mean_electricity), 
               data = as.data.frame(kmeans_data$centers), 
               color = "black", size = 5, shape = 17)
  return(p_a)
}



kmeans_10 <- kmeans_n_centers(renamed_data, centers = 10)
p_a <- simple_visualization(renamed_data, kmeans_10)
p_a

wss_plot <- optimal_k_find_by_elbow(renamed_data)
wss_plot

kmeans_opt <- kmeans_n_centers(renamed_data, centers = 4)
p_a_opt <- simple_visualization(renamed_data, kmeans_opt)
p_a_opt


#лографимическое преобразование
log_data <- renamed_data %>%
  mutate(
    log_mean_income = log10(mean_income),
    log_mean_electricity = log10(mean_electricity)
  ) %>%
  select(log_mean_income, log_mean_electricity)




optimal_k_log <- optimal_k_find_by_elbow(log_data)
optimal_k_log

kmeans_log <- kmeans_n_centers(log_data, 5)
p_a_log <- simple_visualization_log(log_data, kmeans_log)
p_a_log


#нахождение выбросов
find_outliers <- function(x) {
  Q1 <- quantile(x, 0.25)
  Q3 <- quantile(x, 0.75)
  IQR <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR
  upper <- Q3 + 1.5 * IQR
  outliers <- x < lower | x > upper
  return(outliers)
}

log_data_clear <- log_data[!find_outliers(log_data[,1]) & !find_outliers(log_data[,2]), ]

optimal_k_log_clear <- optimal_k_find_by_elbow(log_data_clear)
optimal_k_log_clear

kmeans_log_final <- kmeans_n_centers(log_data_clear, 4)

p_a_final <- simple_visualization_log(log_data_clear, kmeans_log_final)
p_a_final

library(usmap)

us_states_data <- us_map(region = "states")

state_clusters <- data.frame(
  state = rownames(log_data_clear),
  cluster = kmeans_log_final$cluster
)

map_cluster_data <- us_states_data %>%
  left_join(state_clusters, by = c("abbr" = "state"))

state_clusters <- state_clusters %>% mutate(
  clustr_factor = as.factor(state_clusters$cluster)
)

us_map_plot <- plot_usmap(data = state_clusters, values = "clustr_factor", regions = "states") +
  labs(title = "Кластеризация штатов США по доходам и потреблению электроэнергии")

us_map_plot






methods <- c("complete", "single", "average")

hc_results <- list()

par(mfrow = c(2, 2))
for (method in methods) {
  hc <- hclust(dist(log_data_clear), method = method)
  hc_results[[method]] <- hc
  
  plot(hc, main = paste("Hierarchical Clustering -", method),
       xlab = "", sub = "", cex = 0.3, hang = -1)
  rect.hclust(hc, k = 4, border = "red")  
}



