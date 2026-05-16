library(ggplot2)
data('mpg')

# Fit the model
model <- lm(hwy ~ cty, data = mpg)

# 95% Prediction Interval at cty = 17
predict(model, newdata = data.frame(cty = 17), interval = "prediction", level = 0.95)
