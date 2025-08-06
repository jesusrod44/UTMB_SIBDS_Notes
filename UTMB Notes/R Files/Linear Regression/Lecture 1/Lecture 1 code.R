## Load the package for reading xlsx file
library(readxl)
library(tidyverse)

## Read the data into R
weight_data <- read_excel("weight.xlsx")

## Examine the first a few lines of the data
weight_data

## Descriptive
summary(weight_data)
table(weight_data$gender)

## Let's focus on "height" and "weight"

## Height Histogram
weight_data %>% 
  ggplot(aes(height)) +
  geom_histogram()

## Weight Histogram
weight_data %>% 
  ggplot(aes(weight)) + 
  geom_histogram()

## Scatter plot
ggplot(weight_data, aes(x = height, y = weight)) + 
  geom_point()

## Simple linear regression
model <- weight_data %>% 
  lm(weight~height, .)
model

summary(model)

## predict Y given X
newData <- data.frame(height = c(10, 20, 30, 40))
predict(model, newData)

## summary of model 
summary(model)

## coefficient
model$coefficients

## modelted values for the observations
head(model$modelted.values)

## residual
head(model$residuals)

## Scatter plot + line
ggplot(weight_data, aes(x = height, y = weight)) + 
  geom_point(aes(color = gender)) + 
  geom_smooth(method=lm)

## confidence interval for predicted value
predict(model, newData, interval = 'confidence')




mean(c(1,2,3))

((1-2)*(1-2) + (2-2)*(3-2) + (3-2)*(2-2)) / ((1-2)^2 + (2-2)^2+ (3-2)^2)


2 - 0.5*2

x <- c(1,2,3)
y <- c(1,3,2)

xbar <- mean(x)
ybar <- mean(y)

beta1 <- sum((x - xbar)*(y-ybar)) / sum((x-xbar)^2)
beta0 <- ybar - beta1*xbar


(1 / (3-2))*sum((y-ybar)^2)

ssto <- sum((y-ybar)^2)

sse <- sum((y - beta1*x-beta0)^2)

sse/ssto

r_squared <- 1 - sse/ssto

# T = estimator - Expected Value under H0 / (estimated) SD of the estimator