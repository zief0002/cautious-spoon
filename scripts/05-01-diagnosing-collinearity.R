##################################################
### Load libraries
##################################################

library(broom)
library(car)
library(corrr)
library(educate)
library(tidyverse)
library(patchwork)


# Load residual_plots() function
source("scripts/residual_plots.R")



##################################################
### Import data
##################################################

eeo = read_csv("https://raw.githubusercontent.com/zief0002/cautious-spoon/main/data/equal-education-opportunity.csv")

# View data
eeo



##################################################
### Fit regression and examine assumptions
##################################################

# Fit the regression model
lm.1 = lm(achievement ~ faculty + peer + school, data = eeo)


# Examine assumptions
residual_plots(lm.1)


# Index plots of several regression diagnostics
influenceIndexPlot(lm.1)


# Model-level information
glance(lm.1) |>
  print(width = Inf)

# Coefficient-level information
tidy(lm.1, conf.int = 0.95)



##################################################
### Compute sampling variance for faculty predictor
##################################################

r2_j = glance(lm(faculty ~ 1 + peer + school, data = eeo))$r.squared
r2_j

s2_e = glance(lm.1)$sigma^2
s2_e

n = 70

s2_j = var(eeo$faculty)
s2_j



var_fac = 1 / (1 - r2_j) * s2_e / ((n - 1) * s2_j)
var_fac


sqrt(var_fac)



##################################################
### Toy example showing perfect collinearity
##################################################

# Create design matrix
X = data.frame(
  b_0 = rep(1, 5),
  employed = c(1, 1, 0, 0, 1),
  not_employed = c(0, 0, 1, 1, 0)
)

# View design matrix
X

# Check matrix rank
Matrix::rankMatrix(X)


# Create vector of outcomes
Y = c(15, 15, 10, 15, 30)

# Create data frame of Y and X
my_data = cbind(Y, X)
my_data

# Coefficients (including all three terms)
coef(lm(Y ~ 1 + employed + not_employed, data = my_data))

tidy(lm(Y ~ 1 + not_employed, data = my_data))


# Coefficients (omitting intercept)
tidy(lm(Y ~ 0 + employed + not_employed, data = my_data))


# WHat happens to the sampling variance of predictors?
r2_j = glance(lm(employed ~ 1 + not_employed, data = my_data))$r.squared
r2_j



##################################################
### Correlation between predictors
##################################################


eeo |>
  select(faculty, peer, school) |>
  correlate()


##################################################
### Regress each predictor on the other predictors
##################################################

# Use faculty as outcome; obtain R2
summary(lm(faculty ~ 1 + peer + school, data = eeo))$r.squared

# Use faculty as outcome; obtain R2
summary(lm(peer ~ 1 + faculty + school, data = eeo))$r.squared

# Use faculty as outcome; obtain R2
summary(lm(school ~ 1 + faculty + peer, data = eeo))$r.squared



##################################################
### Variance inflation factors
##################################################

# VIF
vif(lm.1)

# Square root of VIF
sqrt(vif(lm.1))



##################################################
### Eigenvalues of the correlation matrix
##################################################

# Correlation matrix of predictors
r_xx = cor(eeo[c("faculty", "peer", "school")])
r_xx


# Compute eigenvalues and eigenvectors
eigen(r_xx)$values


# Sum of reciprocal of eigenvalues
sum(1 / eigen(r_xx)$values)



##################################################
### Condition indices
##################################################

# Sort eigenvalues from largest to smallest
lambda = sort(eigen(r_xx)$values, decreasing = TRUE)

# View eigenvalues
lambda

# Compute condition indices
sqrt(max(lambda) / lambda)


#1. Eigenvalues
eigenvals = eigen(r_xx)$values


#1.5
X = model.matrix(lm.1)

# 2. Eigenvectors (Columns = Eigenvalues/Dimensions, Rows = Predictors)
eigenvecs <- eigen(r_xx)$vectors
rownames(eigenvecs) <- c("faculty", "peer", "school")
colnames(eigenvecs) <- c("Dim1", "Dim2", "Dim3")

condition_indices <- sqrt(max(eigenvals) / eigenvals)

# 3. Calculate Variance Decomposition Proportions Matrix
phi <- sweep(eigenvecs^2, 2, eigenvals, "/")
vdp <- sweep(phi, 1, rowSums(phi), "/")


# Combine into a single diagnostic table
diagnostic_table <- data.frame(
  Eigenvalue = round(eigenvals, 4),
  Condition_Index = round(condition_indices, 2),
  round(t(vdp), 4) # Transposed so dimensions are rows, predictors are columns
)

diagnostic_table



