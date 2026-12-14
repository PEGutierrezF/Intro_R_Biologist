


# https://intro2r.com/simple_lm.html
# https://alexd106.github.io/intro2R/data.html

smoke <- read_xlsx("smoke.xlsx")


smoke_lm <- lm(mortality ~ smoking, data = smoke)
summary(smoke_lm)

smoke_res <- resid(smoke_lm)
shapiro.test(smoke_res)
