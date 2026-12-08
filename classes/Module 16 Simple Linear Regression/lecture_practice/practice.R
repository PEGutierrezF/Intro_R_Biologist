



library(ggplot2)
library(readxl)
library(dplyr)

data <- read_xlsx("wine_quality.xlsx", sheet="white")

data_random <- data %>%
  slice_sample(n = 200)


ggplot(data_random, aes(density, alcohol)) +  
  geom_point(alpha=0.5) +  
  geom_smooth(method = "lm") +  
  theme_minimal()


alcohol1 <- lm(alcohol ~ density, data=data_random)
summary(alcohol1)


alcohol = b_0  + b_1 * density + error
alcohol = 373.91 +  (-365.62) * density + error


par(mfrow = c(2, 2))
plot(alcohol1)

residuals1 <- residuals(alcohol1)
shapiro.test(residuals1)

sum(residuals1)


R² = ¿Cuánto de la variación explica mi modelo?
1 − R² = ¿Cuánto de la variación no explica mi modelo?
Residual standard error = ¿Qué tan dispersos están los 
valores observados alrededor de la regresión, 
en las unidades de alcohol? 

summary(alcohol1)$sigma
sqrt(sum(residuals1^2) / 198)
  