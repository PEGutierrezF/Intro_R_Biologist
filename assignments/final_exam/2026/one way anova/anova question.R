



library(readxl)
library(dplyr)

# https://bookdown.org/kroppheather/IntEnvData/introduction-to-analysis-of-variance-anova.html
# https://datadryad.org/dataset/doi:10.5061/dryad.7d7wm37rd


insect_richess <- read_xlsx(
  "Adams_et_al_Ecological_Applications_data.xlsx",
  sheet = "BioSCAN Phase I"
)

insect_richess <- insect_richess %>%
  filter(`Urban Type` %in% c(1, 3, 8, 9)) %>%
  mutate(
    urbanName = case_when(
      `Urban Type` == 1 ~ "Natural",
      `Urban Type` == 3 ~ "Suburban",
      `Urban Type` == 8 ~ "Developed",
      `Urban Type` == 9 ~ "Dense"
    )
  ) %>%
  transmute(
    urbanType = `Urban Type`,
    urbanName,
    Richness,
    lawn = Lawn
  )

head(insect_richess)

insect_richess $urbanName <- as.factor(insect_richess$urbanName)
mod <- lm(insect_richess $Richness ~ insect_richess $urbanName)
aov <- aov(mod)
summary(aov)


student_data <- insect_richess %>%
  mutate(urbanType = recode(
      urbanType,
      `1` = "one",
      `3` = "three",
      `8` = "eight",
      `9` = "nine"
    )) %>%
  select(urbanType, urbanName, Richness, lawn)

write.csv(
  student_data,
  "insect_richness.csv",
  row.names = FALSE
)

# anova exam --------------------------------------------------------------
insect_richess <- read.csv("insect_richness.csv")
head(insect_richess)

mod <-  aov(Richness~ urbanName, data= insect_richess)
summary(aov)

resid <- resid(aov)
shapiro.test(resid)
bartlett.test(Richness~ urbanName, data= insect_richess)

