

# https://rdrr.io/github/ngay/kustats/man/ds16_Nobel_Laureates_and_Chocolate.html?utm_source=chatgpt.com
install.packages("remotes")
remotes::install_github("ngay/kustats")

library(kustats)
data("ds16_Nobel_Laureates_and_Chocolate")

write.csv(
  ds16_Nobel_Laureates_and_Chocolate,
  "Nobel_Chocolate.csv",
  row.names = FALSE
)


data <- read.csv("Nobel_Chocolate.csv")
names(data)

library(ggplot2)
library(ggrepel)

ggplot(data, aes(x = chocolate_consumption_kg_year_capita, 
                 y = number_of_Nobel_laureates_up_to_the_year_2018)) +
  geom_point(size = 3) +
  geom_text_repel(aes(label = country), size = 3.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Chocolate Consumption and Nobel Laureates",
    x = "Chocolate consumption (kg/year/capita)",
    y = "Nobel laureates per 10 million population"
  ) +
  theme_classic()


# Chocolate consumption
shapiro.test(data$chocolate.consumption..kg.year.capita.)
# Number of Nobel laureates
shapiro.test(data$number.of.Nobel.laureates..up.to.the.year.2018.)


par(mfrow = c(1, 2))

qqnorm(data$chocolate.consumption..kg.year.capita.,
       main = "Chocolate consumption")
qqline(data$chocolate.consumption..kg.year.capita., col = "red")

qqnorm(data$number.of.Nobel.laureates..up.to.the.year.2018.,
       main = "Nobel laureates")
qqline(data$number.of.Nobel.laureates..up.to.the.year.2018., col = "red")


cor.test(
  data$chocolate_consumption_kg_year_capita,
  data$number_of_Nobel_laureates_up_to_the_year_2018,
  method = "spearman",
  exact = FALSE
)
