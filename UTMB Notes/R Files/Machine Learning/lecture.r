# install.packages("tensorBSS")
library(tensorBSS)

#######################
# Read and explore the dataset
#######################
data(zip.train)

# Format:
# rows: each row is a digit image
# col: the first column is the digit (0-9)
#       the rest are pixel values (0-255)
dim(zip.train)

view_image <- function(zip, i){
    pixels <- zip2image(zip, i)
    image(pixels, col=gray(256:0/256), zlim=c(0,1))
}


# View the first image
view_image(zip.train, 1)  
# Label of the first image
first_image <- zip.train[1,]
first_image[1]

#######################
# Fit a simple  logistic regression model
#######################

library(glmnet)
target_label <- 3

# fit on the training set
X_mat <- as.matrix(zip.train[, -1]) 
y_factor <- ifelse(zip.train[, 1] == target_label, 1, 0)  # binary classification for digit '6'
fit <- glmnet(x = X_mat, y = y_factor, family = "binomial", lambda = 1e-8)

# test on the test set
data(zip.test)
X_test <- as.matrix(zip.test[, -1])
y_test <- ifelse(zip.test[, 1] == target_label, 1, 0)

# This is a n x 1 matrix to predict the probability of being '6'
predicted_probs <- predict(fit, newx = X_test, type = "response")
dim(predicted_probs)

# Compare with actual labels
predicted_classes <- ifelse(predicted_probs > 0.5, 1, 0)
predicted_classes <- factor(predicted_classes, levels = 0:1)
table(predicted_classes, y_test)

accuracy <- mean(predicted_classes == y_test)
print(paste("Accuracy:", accuracy))

# Check one correct prediction
correct_idx <- which(predicted_classes == 1 & y_test == 1)
view_image(zip.test, correct_idx[3])

# Check one incorrect prediction (false positive)
incorrect_idx <- which(predicted_classes == 1 & y_test == 0)
view_image(zip.test, incorrect_idx[2])

# Check one incorrect prediction (false negative)
false_negative_idx <- which(predicted_classes == 0 & y_test == 1)
view_image(zip.test, false_negative_idx[1])



#######################
# The big gun for ML models
#######################
library(h2o)
h2o.init()

X_mat <- as.matrix(zip.train[, -1])
y_factor <- as.factor(zip.train[, 1])
df <- data.frame(y = y_factor, X_mat)

# Convert to H2O Frame
h2o.init()
df_h2o <- as.h2o(df)
response <- "y"
predictors <- setdiff(colnames(df_h2o), response)


aml <- h2o.automl(
  x = predictors,
  y = response,
  training_frame = df_h2o,
  max_runtime_secs = 60,  # max waiting times
  nfolds = 5, # cross-validation
  seed = 1
)

# View the leaderboard of models
lb <- aml@leaderboard
print(lb)

# Access best model
best_model <- aml@leader

colnames(X_test) <- predictors
new_h2o <- as.h2o(X_test) 
pred <- h2o.predict(best_model, new_h2o)
# first column is the class label, followed by probabilities for each class
dim(pred)

# Compare with actual labels
df_pred <- as.data.frame(pred)
predicted_classes <- as.numeric(df_pred[, 1]) - 1
y_test <- zip.test[, 1]
table(predicted_classes, y_test)



# Check one incorrect prediction
incorrect_idx <- which(predicted_classes != y_test)[1]
view_image(zip.test, incorrect_idx)
# predicted label
predicted_classes[incorrect_idx]
# actual label
y_test[incorrect_idx]
