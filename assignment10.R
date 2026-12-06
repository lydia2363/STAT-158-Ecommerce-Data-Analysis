#############################################################################
# ASSIGNMENT 10
# Author: Lydia Girma
#
### CLEAR YOUR RSTUDIO ENVIRONMENT. RESTART YOUR R SESSION. ###
#
# NOTE: you need to assign objects you create to variables if you plan to use it
#   later. Make sure your variable names are descriptive.
#############################################################################

# We will use the data in train_data to create a predictive model, and use the data in test_data to
#  see how the model performs on data it has never seen before.

# Create a dataframe from the ecom_train.csv data (created in the previous assignment) 
#   and assign it to a variable called ecom_train
ecom <- read.csv("assignment9/ecommerce1.csv")


# Create a dataframe from the ecom_test.csv data (created in the previous assignment) 
#   and assign it to a variable called ecom_test
set.seed(1)
train_index <- sample(1:nrow(ecom), 0.7 * nrow(ecom))

ecom_train <- ecom[train_index,]
ecom_test <- ecom[-train_index,]

train_data <- ecom_train
test_data <- ecom_test
#### Model 1 ####
# The most basic way to predict is to use the sample average value for every observation. 
# Calculate the average of transaction_amt from the train_data. Assign this to a variable 
#   called pred_mean
pred_mean <- mean(train_data$transaction_amt)

# Calcuate the training MAE (mean absolute error) as follows:
# 1. find the absolute values of differences between pred1 found above and all the values 
#    of transaction_amt in train_data. Assign the resulting vector to a variable 
#    called tr_abserr_mean
tr_abserr_mean <- abs(pred_mean - train_data$transaction_amt)



# 2. Find the average of tr_abserr_mean. Assign this value to a variable called tr_MAE_mean
tr_MAE_mean <- mean(tr_abserr_mean)


# Calculate the testing MAE in the same way, but now using transaction_amt from test_data. 
#  Be sure to use the same pred_mean that you used before. Assign this value 
#  to a variable called te_MAE_mean
te_abserr_mean <- abs(pred_mean - test_data$transaction_amt)
te_MAE_mean <- mean(te_abserr_mean)

# Print tr_MAE_mean and te_MAE_mean. 
print(tr_MAE_mean)
print(te_MAE_mean)

str(train_data)

#### Model 2 ####
# We will now use a simple LOBF (Line of Best Fit) to estimate transaction_amt. Using the
#    lm() function, fit a line with transaction_amt as the dependent variable and 3 other columns
#    of your choice from the data as the independent (predictor) variable. Use train_data for this.
#    Assign the model to a variable called mod_LOBF

mod_LOBF <- lm(transaction_amt ~ transaction_hr + product_qty + customer_age + account_days,
               data = train_data)
# Print a summary of mod_LOBF

summary(mod_LOBF)
# Plot mod_LOBF
  plot(mod_LOBF)
# Calculate the training MAE as follows:
# 1. Use the predict() function to use your model to predict the values of transaction_amt in train_data.
#    assign the resulting vector to a variable called pred_LOBF

pred_LOBF <- predict(mod_LOBF, newdata = train_data)

# 2. Calculate the absolute value of the differences between each value in pred_LOBF and the corresponding
#    true value in transaction_amt in train_data. Assign the resulting vector to a variable called tr_abserr_LOBF

tr_abserr_LOBF <- abs(pred_LOBF - train_data$transaction_amt)

# 3. Calculate the mean of tr_abserr_LOBF. Assign this value to a variable called tr_MAE_LOBF

tr_MAE_LOBF <- mean(tr_abserr_LOBF)

# Calculate the testing MAE in the same way, but using test_data in the predict function instead of train_data.
#   Do not change mod_LOBF. Assign the resulting value to a variable called te_MAE_LOBF
te_pred_LOBF <- predict(mod_LOBF, newdata = test_data)
te_abserr_LOBF <- abs(te_pred_LOBF - test_data$transaction_amt)
te_MAE_LOBF <- mean(te_abserr_LOBF)


# Print tr_MAE_LOBF and te_MAE_LOBF
print(tr_MAE_LOBF)
print(te_MAE_mean)

#### Model 3 ####
# The final model we will use to estimate transaction_amt is a decision tree. 
# Load the rpart and the rpart.plot libraries.
library(rpart)
library(rpart.plot)
# DO NOT ALTER THIS LINE OF CODE -----
tree_ctrl <- rpart.control(minsplit = 10, minbucket = 3, xval = 0, maxdepth = 20)
# ------------------------------------

# Using the rpart() function from the rpart package, fit a regression tree with transaction_amt 
#   as the dependent variable and ALL of the other numeric columns in the data as the independent 
#   (predictor) variables. Use train_data for this.
#   set the control parameter equal to tree_ctrl. Assign the model to a variable called mod_tree.
mod_tree <- rpart(transaction_amt ~ ., data = train_data, control = tree_ctrl)

# Print a summary of mod_tree
summary(mod_tree)


# Use the rpart.plot() function from the rpart.plot package to draw the decision tree

rpart.plot(mod_tree)

# Calculate the training MAE and testing MAE for the tree model in the same 
#   way that you did for the LOBF model (but using mod_tree instead of mod_LOBF). 
#   Assign the values to tr_MAE_tree and te_MAE_tree, respectively. 

pred_tree_train <- predict(mod_tree, newdata = train_data)
tr_MAE_tree <- mean(abs(pred_tree_test - test_data$transaction_amt))
# Print tr_MAE_tree and te_MAE_tree.

print(tr_MAE_tree)
print(te_MAE_tree)
# Print the test MAE values for the three models you created. Which model has the lowest
#   (and therefore best) test MAE?

pred_tree_test <- predict(mod_tree, newdata = test_data)
te_MAE_tree <- mean(abs(pred_tree_test - test_data$transaction_amt))

print(tr_MAE_tree)
print(te_MAE_tree)
# Read the pre submission checklist before downloading your assignment




############# PRE SUBMISSION CHECKLIST #############
# Clear your environment and restart your R session. Rerun each code line-by-line
#   and fix any errors that occur. Repeat this until your code runs with no errors.
# SAVE your R script, download the R script, and submit the R script on Canvas.