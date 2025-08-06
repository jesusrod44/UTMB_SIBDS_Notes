library(readxl)
library(tidyverse)
########################################
## section 1: Multiple Linear Regression
########################################

# Load the dataset
weight_data <- read_excel("weight.xlsx")

# fit a simple linear model with height as a predictor
fit0 <- lm(weight ~ height, data = weight_data)

## adjusted R-squared: 0.6773
# weight = -31.34 + 1.91*height
# F test: p-value < 2.2e-16
summary(fit0)


# fit a linear model with age and height as predictors
fit1 <- lm(weight ~ age + height, data = weight_data)

# adjusted R-squared: 0.7802 <- age is really a stong predictor for weight
# weight = 1.91 + 0.45*age + 0.41*height
# F test: p-value < 2.2e-16
summary(fit1)


# add gender as a dummy variable
fit2 <- lm(weight ~ age + height + gender, data = weight_data)

# adjusted R-squared: 0.7796
# weight = 1.46 + 0.45*age + 0.41*height + 0.88 * Male
# t-test for male is not significant (p-value = 0.55)
# F test: p-value < 2.2e-16
summary(fit2)

weight_data %>% 
  ggplot(aes(height, weight)) +
  geom_point() + 
  geom_smooth(method ='lm')

weight_data %>% 
  ggplot(aes(age, weight)) +
  geom_point() + 
  geom_smooth(method ='lm')

weight_data %>% 
  ggplot(aes(gender, mean(weight))) +
  geom_col() + 
  geom_smooth(method ='lm')

########################################
## section 2: Confounding Variables
########################################

# simulate ice cream sales data
set.seed(123)
n <- 1000

temperature <- rnorm(n, mean = 80, sd = 5)

# causal link1: temperature affects ice cream sales
ice_cream_sales <- 50 + 2 * temperature + rnorm(n, sd = 10)

# causal link2: temperature affects sunburns
num_sunburns <- 10 + 0.5 * temperature + rnorm(n, sd = 2)

# create a tibble (similar to a data frame)
ice_cream_data <- tibble(
    temperature = temperature,
    ice_cream_sales = ice_cream_sales,
    num_sunburns = num_sunburns
)

# visualize the data
ggplot(ice_cream_data, aes(x = ice_cream_sales, y = num_sunburns)) +
  geom_point() +
  geom_smooth(method = 'lm') +
  theme_minimal()

ice_cream_data %>% 
  ggplot(aes(temperature, num_sunburns)) + 
  geom_point() + 
  geom_smooth(method = 'lm') + 
  theme_bw()

# fit a linear model without confounding variable
fit_no_confounder <- lm(num_sunburns ~ ice_cream_sales, data = ice_cream_data)

# p-val for ice_cream_sales: <2e-16
summary(fit_no_confounder)


# fit a linear model with confounding variable
fit_with_confounder <- lm(num_sunburns ~ ice_cream_sales + temperature, data = ice_cream_data)

# p-val for ice_cream_sales: 0.372
summary(fit_with_confounder)


# Interpolation vs Extrapolation

########################################
## section 3: overfitting
########################################

set.seed(123)
n <- 100

# generate 100 samples with 90 predictors
X <- matrix(rnorm(n * 90), nrow = n, ncol = 90)

X %>% as_tibble()
# generate a response variable with some noise
# This response has nothing to do with X
y <- rnorm(n)

# fit a linear model with only one predictor
fit_underfit <- lm(y ~ X[, 1])

# adjusted R-squared: -0.008
# F-test p-value: 0.72
summary(fit_underfit)


# fit a linear model with all predictors
fit_overfit <- lm(y ~ X)

# adjusted R-squared: 0.42
# F-test p-value: 0.17
summary(fit_overfit)


########################################
## section 4: Transformation
########################################
# We add a quadratic term to height to see if it improves the fit
fit_quadratic <- lm(weight ~ poly(height, 2), data = weight_data)

# weight = 38.38 + 322.45*height + 79.19*height^2
# Adjusted R-squared:  0.71
summary(fit_quadratic)

# Adjusted R-squared:  0.6773
summary(fit0)

# Visualize the linear and quadratic fit
ggplot(weight_data, aes(x = height, y = weight)) +
    geom_point() +
    geom_smooth(method = "lm", formula = y ~ x, color = "red") +
    geom_smooth(method = "lm", formula = y ~ poly(x, 2), color = "blue") 



########################################
## section 5: Interaction Terms
########################################
# Fit a model with an interaction term between height and gender
fit_interaction <- lm(weight ~ height * gender, data = weight_data)

# This is equivalent to:
# lm(weight ~ height + gender + height:gender, data = weight_data)

# P-value for interaction: 0.00087
# The interaction term is significant, indicating that the effect of height on weight differs by gender.
summary(fit_interaction)


# Visualize the linear model by gender groups
ggplot(weight_data, aes(x = height, y = weight, color = gender)) +
    geom_point() +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE)
