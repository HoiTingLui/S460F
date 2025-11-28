install.packages("MASS")
install.packages("glmnet")
install.packages("ggplot2")
install.packages("dplyr")
install.packages("maps")
install.packages("reshape2")
install.packages("tidyr")
library(MASS)
library(glmnet)
library(ggplot2)
library(dplyr)
library(maps)
library(reshape2)
library(tidyr)

data = read.csv("/happiness index/report_2018-2019.csv")
data1 = read.csv("/happiness index/2018.csv")
data2 = read.csv("/happiness index/2019.csv")

#bar chart
top3 = data1 %>% top_n(3, Score)
last3 = data1 %>% top_n(-3, Score)
combined = rbind(top3,last3)
combined$Type = ifelse(combined$Score >median(data1$Score),"Top3","Last3")
ggplot(combined, aes(x=reorder(Country.or.region,Score),y=Score,fill=Type))+
  geom_bar(stat= "identity")+
  labs(title = "Top 3 and Last 3 country 2018", x="Country", y="Score")+
  scale_fill_manual(values = c("Top3"="blue","Last3"="red")) +
  theme_minimal()

top3 = data2 %>% top_n(3, Score)
last3 = data2 %>% top_n(-3, Score)
combined = rbind(top3,last3)
combined$Type = ifelse(combined$Score >median(data1$Score),"Top3","Last3")
ggplot(combined, aes(x=reorder(Country.or.region,Score),y=Score,fill=Type))+
  geom_bar(stat= "identity")+
  labs(title = "Top 3 and Last 3 country 2019", x="Country", y="Score")+
  scale_fill_manual(values = c("Top3"="yellow","Last3"="orange")) +
  theme_minimal()

#map
world_map <- map_data("world")
map_data <- world_map %>%
  left_join(data, by = c("region" = "Country.or.region"))
ggplot(data = map_data, aes(x = long, y = lat, group = group, fill = Score)) +
  geom_polygon(color = "grey") +
  scale_fill_gradient(low = "red", high = "blue", name = "Happiness Score") +
  theme_minimal() +
  labs(title = "Happiness Index by Country")

#multiple linear regression
model <- lm(Score ~ GDP.per.capita + Social.support + Healthy.life.expectancy +
            Freedom.to.make.life.choices + Generosity + 
            Perceptions.of.corruption, 
            data = data)
summary(model)
ggplot(data, aes(x = Perceptions.of.corruption, y = Score)) +
  geom_point() +                            
  geom_smooth(method = "lm", se = FALSE) + 
  labs(title = "Happiness Score VS Perceptions of corruption   ",
       x = "Perceptions of corruption ",
       y = "Happiness Score") +
  theme_minimal()

#PCA
pca_data <- data %>%
  select(Score, GDP.per.capita, Social.support, Healthy.life.expectancy, 
         Freedom.to.make.life.choices, Generosity, Perceptions.of.corruption) %>%
  scale()  
pca_result <- prcomp(pca_data, center = TRUE, scale. = TRUE)
summary(pca_result)
biplot(pca_result, main = "Biplot of Principal Component")

pca_result.var <- pca_result$sdev^2
propve <- pca_result.var / sum(pca_result.var)

plot(propve, 
     xlab = "Principal Component",
     ylab = "Proportion of Variance Explained",
     ylim = c(0, 1), type = "b")

plot(cumsum(propve), 
     xlab = "Principal Component",
     ylab = "Cumulative Proportion of Variance Explained",
     ylim = c(0, 1), type = "b")

#regularization
X <- model.matrix(Score ~ GDP.per.capita + Social.support + Healthy.life.expectancy + 
                    Freedom.to.make.life.choices + Generosity + Perceptions.of.corruption, data = data)[, -1]
y <- data$Score
set.seed(123)
lasso_model <- cv.glmnet(X, y, alpha = 1)

plot(lasso_model)

best_lambda <- lasso_model$lambda.min
best_lambda

lasso_coefs <- coef(lasso_model, s = "lambda.min")
print(lasso_coefs)

ridge_model <- cv.glmnet(X, y, alpha = 0)
plot(ridge_model)

best_ridge_lambda <- ridge_model$lambda.min
best_ridge_lambda

ridge_coefs <- coef(ridge_model, s = "lambda.min")
print(ridge_coefs)

#LDA
data$Score <- as.numeric(as.character(data$Score))
data$Happiness_Level <- cut(data$Score, 
                            breaks = c(-Inf, 4, 5, Inf), 
                            labels = c("Low", "Medium", "High"))
lda_model <- lda(Happiness_Level ~ GDP.per.capita + Social.support + Healthy.life.expectancy + 
                   Freedom.to.make.life.choices + Generosity + Perceptions.of.corruption, data = data)

print(lda_model)
predictions <- predict(lda_model, data)

result <- data.frame(Actual = data$Happiness_Level, Predicted = predictions$class)
table(result)

lda_data <- as.data.frame(predictions$x)
lda_data$Happiness_Level <- data$Happiness_Level

ggplot(lda_data, aes(x = LD1, y = LD2, color = Happiness_Level)) +
  geom_point() +
  labs(title = "LDA: Happiness Level Classification") +
  theme_minimal()
