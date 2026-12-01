# HDB Resale Price Analysis - Organised Original Script
# Original analysis and learning comments preserved; section headings added.
# Save this file in the same folder as HDB_Resale.csv.

# Step 1: Load packages and data
# install.packages("tidyverse") # Run only once if not installed
library(tidyverse)
hdb <- read.csv("HDB_Resale.csv")

# Step 1A: Inspect the original dataset
head(hdb)
str(hdb)
summary(hdb)
nrow(hdb)
ncol(hdb)
dim(hdb)
# View(hdb) # Optional: opens the data viewer

# Step 1B: Select variables
# First argument is the dataset; remaining arguments are column names.
hdb_small <- select(hdb, town, floor_area_sqm, resale_price)
summary(hdb_small)

# Step 1C: Filter observations
# Text matching is case-sensitive: BISHAN, not Bishan.
hdb_bishan <- filter(hdb_small, town == "BISHAN")

# Step 1D: Create a derived variable
# Without assignment, mutate() prints a changed copy but does not save it.
# Save the result using <-.
hdb_bishan <- mutate(hdb_bishan,
                     price_per_sqm = resale_price / floor_area_sqm)
head(hdb_bishan)
summary(hdb_bishan$price_per_sqm)

# Step 2: Descriptive statistics
# Unlike summary(), summarise() lets you specify the measures you want.
summarise(hdb_bishan, average_price = mean(resale_price))
summarise(hdb_bishan, average_psm = mean(price_per_sqm))

# Step 2A: Compare towns
# %>% passes the result of one step into the next step.
hdb_town_summary <- hdb_small %>%
  group_by(town) %>%
  summarise(average_resale_price = mean(resale_price)) %>%
  arrange(desc(average_resale_price))
head(hdb_town_summary, 3)

# Step 2B: Visualise average prices by town
# reorder() sorts the town labels by the corresponding average price.
# coord_flip() makes the bars horizontal.
ggplot(hdb_town_summary,
       aes(x = reorder(town, average_resale_price),
           y = average_resale_price)) +
  geom_col() +
  scale_y_continuous(labels = scales::label_dollar(prefix = "S$")) +
  coord_flip() +
  labs(title = "Average HDB Resale Price by Town",
       x = "Town", y = "Average Resale Price (SGD)")

# Step 2C: Explore floor area and resale prices
# This is the final exercise visible in the recovered history.
# Each dot represents one resale transaction.
ggplot(hdb_bishan, aes(x = floor_area_sqm, y = resale_price)) +
  geom_point() +
  labs(title = "Bishan HDB Resale Price by Floor Area",
       x = "Floor Area (sqm)", y = "Resale Price (SGD)") +
  scale_y_continuous(labels = scales::label_dollar(prefix = "S$"))

# Step 3: Begin regression analysis

# Regression 1, Simple Regression with one variable 
# Price = B0 + B1 Floor Area + e
model1 <- lm(resale_price ~ floor_area_sqm, data = hdb)

summary(model1)

# model1 <- means to store it in model 1, lm() is to estimate a LINEAR MODEL using OLS, 
# then your explanatory variable is the floor_area_sqm
# data = hdb means where u get your data from ie in this case it is from the hdb

# Results: price = 98406.46 + 4536.46 Floor Area + e
# R square: 0.3157, 31% of the observed variation in HDB prices is explained by floor area alone
# p-value is <2e-16; reject the null hypothesis that the floor-area coefficient equals zero
# Floor area is statistically significant 

# Step 3A: Model 2 - add town 
# Model 2, Controlling for town
model2 <- lm(resale_price ~ floor_area_sqm + town, data = hdb)
summary(model2)

# There is no townAMK because it is used as the reference town. 
# ie townBISHAN is 115320, which means flats in Bishan sell for approx $115,321 more than flats in AMK
# AMK is being compared, used as the baseline


# Step 3B: Examine categorical variables
# Currently, town is being stored as a character, can convert it into a factor.
# Convert town into categorical variable
hdb$town <- factor(hdb$town)

# See the different town categories
levels(hdb$town)

# this is to group repeated towns into distinct categories 
# doing hdb$town <- factor(hdb$town) is telling R that town is a categorical variable

# We do this to see the different flat types and the number of each flat type
# We want to add this in our regression
unique(hdb$flat_type)
table(hdb$flat_type)

# Step 3C: Model 3 - add flat type
model3 <- lm(resale_price ~ floor_area_sqm + town + flat_type, data = hdb)
# Price = B0 + B1 Floor Area + B2 Town + B3 Flat_Type

summary(model3)

# using summary will give alot of results, so if we want to only see one coefficient, 
# we use coef, which will extract a single co-efficient 
coef(model3)["floor_area_sqm"]
# This shows us the coefficient for floor_area_sqm only

summary(model3)$r.squared
# this extracts the R squared for model 3

# Key pointer, flat type and floor area sqm are multicollinear, since higher flat type results in higher flooor area sqm

# Comparing floor area across floor type
hdb %>%
  group_by(flat_type) %>%
  summarise(avg_area = mean(floor_area_sqm)) %>%
  arrange(avg_area)

# Install packages

# Loading package 
library(car)

# Car is Companion to Applied Regression

# Step 3D: Examine multicollinearity
# Check for multicollinearity
vif(model3)
  # GVIF means Generalised Variance Inflation Factor 
  # Df means degree of freedom
    # Df means how many regression coefficient are used to represent the variable
      # Eg for town, have 26 towns but 1 is used as reference, hence Df is 25
  # GVIF^(1/(2*Df)) means a degree of freedom adjusted measure

# VIF measures how much variance of an estimated coefficient is inflated because of its relationship with other explanatory variables
# VIF = 1 / (1 - R^2)
# A high VIF indicates high multicollinearity -> larger standard error, less stable coefficient

# Results from vif(model3): 
# Floor area GVIF is 12.89
  # Standard Error is Sq root 12.89 = 3.59, which means standard error is inflated by a factor of approx 3.59

# Adjusted GVIF accounts for the number of coefficients in each term

# A GVIF of 12.89 means that floor area is highly predictable from the other explanatory variables
# Floor area VIF of 12.89 measures how strongly floor area sqm can be explained by ALL the other independent variables in the regression
  # R runs an auxiliary regression, Floor Area = a0 + Town Controls + Flat Type Controls + u
# VIF of 12.89 means R square is 92%, means town and flat type together explain approx 92% of the variation in floor area

# Town has a GVIF of 1.006, which means it has little inflation 

# Predict floor area using the other independent variable
area_model <- lm(floor_area_sqm ~ town + flat_type, data = hdb)
# This is our auxiliary regression

summary(area_model)

# Extract R square
summary(area_model)$r.squared
# We get 0.922 ie 92%

# Manually calculating to verify VIF
1 / (1-summary(area_model)$r.squared )

# This matches our VIF from earlier

# $ means to extract a named component from an object 
# %>% is to pass an object 

# Since the VIF measures town and flat_type, we run 2 separate auxiliary regression to measure the individual impact of town and flat type
# Auxiliary regression 1 - Town
area_town <- lm(floor_area_sqm ~ town, data = hdb)
# Auxiliary regression 2 - Flat Type
area_type <- lm(floor_area_sqm ~ flat_type , data = hdb)

# Compare explanatory power
summary(area_town)$r.squared
summary(area_type)$r.squared

# R sq for town is 12%, for flat type is 91%
# This confirms our hypothesis that flat type explains substantially more variation in floor area than town 

# Additional R-square from adding town
summary(area_model)$r.squared - summary(area_town)$r.squared

# Additional R-square from flat type
summary(area_model)$r.squared - summary(area_type)$r.squared

# Step 4: Compare regression models with broom 
  # Broom converts statistical model outputs into data frames that are easier to manipulate

# tidy() in broom

# Installing Broom Package
library(broom)
tidy(model3)
# Tidy only shows 10 rows, so now we want to display everything
print(tidy(model3), n = Inf)

# Now, we want to create a clean comparison table using glance()
# Glance gives us a one row summary of the entire regeression model

# Step 1: Extract Model Statistics
glance(model1)
glance(model2)
glance(model3)

# Step 2: Combine results into one table
model_comparison <- bind_rows(
  Model_1 = glance(model1),
  Model_2 = glance(model2),
  Model_3 = glance(model3),
  .id = "Model"
)

# id means identifier, it is just to create one extra column to identify what goes to what model
# bind_rows means to stack the dataframe vertically

# Step 3: Select the important statistics
model_comparison <- model_comparison %>%
  select(Model,
         r.squared,
         adj.r.squared,
         sigma,
         AIC,
         BIC,
         p.value)

# AIC balances model fit against complexity, BIC similar to AIC but penalises complexity more strongly
# Lower AIC is preferred when comparing models fitted to the same response and observations

# Step 4: Display comparison
print(model_comparison, n = Inf)


# Step 4A: Examine Model 3 residuals
# Extracting residuals from Model 3
residuals_model3 <- residuals(model3)

# Summarise residuals
summary(residuals_model3)

# Visualising residuals

# Plot residuals against fitted values
plot(
  fitted(model3),
  residuals(model3),
  xlab = "Predicted HDB Prices ($)",
  ylab = "Residual($)",
  main = "Residuals vs Fitted Values",
  pch = 16,
  cex = 0.3
)

# Add horizontal reference line at zero
# Abline means to add straight line, lwd means length width and col means setting the line colour
abline(h=0, col = "red", lwd = 2)

# From the plot, we see that there are signs of heteroskedasticity
library(lmtest)

# Step 4B: Test for heteroskedasticity
# We want to do the Breusch-Pagan test for Model 3 to test for heteroskedasticity
bptest(model3)
  # For BP test, Null Hypothesis is Homoskedasticity, Alt Hypothesis is Heteroskedasticity

# From the bptest, since our p-value is extremely small. We reject null hypothesis
# We find strong statistical evidence of heteroskedasticity

# Since there is heteroskedasticity, we need to use heteroskedasticity-robust standard errors
library(sandwich)

# Step 4C: Apply HC1 robust standard errors
# Obtain heteroskedasticity-robust inference for Model 3
coeftest(model3, vcov. = vcovHC(model3, type = "HC1"))
  # coeftest: test individual regression coefficient
  # vcov: tells coeftest which covariance matrix to use
  # vcovHC: calculates a heteroskedasticity consistent covariance matrix

# Main difference is now we are changing how R calculates the standard error.
# Basically it just adjusts for the robust standard error because of heteroskedasticity

# Now, we want to compare our original regression vs the robust regression to see the difference

# This will give a variance-covariance matrix
vcovHC(model3, type = "HC1")

# This will only focus on the variance matrix
diag(vcovHC(model3, type = "HC1"))

# OLS Regression
original_se <- coef(summary(model3))[, "Std. Error"]

# Robust OLS Regression
robust_se <- sqrt(diag(vcovHC(model3, type = "HC1")))
# diag means diagonal, we use this because vcovHC ouputs a matrix, and the variance is in the diagonals
# sqrt means square root, use it because Sq Root of Variance is Standard Error

# Compare them
# We want to create a data frame for ease of comparison
se_comparison <- data.frame(
  Variable = names(original_se),
  Original_SE = original_se,
  Robust_SE = robust_se
)
rownames(se_comparison) <- NULL
# ^This is just to remove the row names because it was duplicated

# Displaying the first 10 rows
head(se_comparison,10)

# We add 1 more column to show the percentage change
se_comparison <- data.frame(
  Variable = names(original_se),
  Original_SE = original_se,
  Robust_SE = robust_se,
  Percentage_Change = (robust_se - original_se) / original_se * 100
)

rownames(se_comparison) <- NULL

head(se_comparison, 10)

# Interesting observations: Central Area has the highest % Change of 73%, some have negative 


# Step 4D: Inspect the residual distribution
# Now we need to check the normality of residuals using a Q-Q plot

# Create a Q-Q Plot for Model 3 Residuals
qqnorm(residuals(model3),
       main = "Normal Q-Q Plot - Model 3",)
# Adding a reference line
qqline(residuals(model3), col = "red", lwd = 2)

# From our Q-Q Plot, left tail & right tail is above reference line
  # This suggests that negative residuals (left tail) are less extreme than a normal distribution
  # For right tail, means large positive residuals
  # Middle tail the points are aligned with resiudal line, distribution is approx normal
# We conclude that our residuals are not normally distributed

# Residual: ei = Actual - Predicted
# Q-Q Plot suggests that there are some flats with actual resale prices much higher than what our model predicts

# Interpretation of Q-Q Plot:
# The residuals deviate substantially from normality.
# The right tail shows large positive residuals,
# suggesting that Model 3 substantially underpredicts the prices of some HDB flats.

# This does not automatically invalidate OLS estimates.
# Robust standard errors help address heteroskedasticity for large-sample statistical inference.

# Lets find the 10 largest positive residuals
head(sort(residuals(model3), decreasing = TRUE),10)

# Highest residual is +$987,389! This means that the actual price was $987,939 higher than the predicted price 
# Why is our model inaccurate??
  # Possible reason could be because our model lacks controlling for other variables
    # We only control for 3 variables

# Examining the actual flats

# Extract the row labels of the 10 largest positive residuals 
  # This is where the actual price is way higher than what our model predicts
top_10 <- names(
  head(sort(residuals(model3), decreasing = TRUE), 10))

# View their charateristics
hdb[top_10,]


# Omitted Variable Bias
  # Because we left out variables in our model 3 which affects price and also correlated with explanatory variable
  # One such example is the storey_range, aka how high the flat is
  # Or could be lease of flat, higher lease sells for higher price

summary(model3)
# Our R square on Model 3 is 49%, meaning that our model 3 explains approx 49% of the variation in resale prices

# Now, then lets incorporate more additional variables so that we can understand the variation better

# Step 5: Investigate storey level
# Lets investigate if high storey flats have higher resale prices
  # We have to convert storey_range into a numeric value

# Examine the storey range variable, use str() to see whats in the variable
str(hdb$storey_range)
unique(hdb$storey_range)

# Since our range has lower and upper bounds, we will use the midpoint as reference
hdb$storey_midpoint <- as.numeric(substr(hdb$storey_range, 1, 2)) + 1
# as.numeric() will converts it from text to number
# substr() is substring, we use it since storey_range is in text
  # substr(..., 1,2 ) will extract the lower floor. We +1 to get the midpoint.  
    # 1, 2 is just the first 2 characters ie the lower floor

head(hdb[, c("storey_range", "storey_midpoint")])
  # This gives a table with all the rows but the column is storey_range and storey_midpoint

# Now that we have made it into a number, lets examine the relationship with resale price
plot(hdb$storey_midpoint, hdb$resale_price,
     main = "Floor Level vs HDB Resale Price",
     xlab = "Storey Midpoint",
     ylab = "Resale Price",
     col = "blue",
     pch = 16)

# Interpretation:
# Each blue dot represents an HDB resale transaction.
# The vertical lines occur because flats share the same storey midpoint.
# Lower floors show a wider range of resale prices.
# Higher floors, especially around the 50th floor, appear to have less price variation.
# However, there are fewer transactions at higher floors, which may explain the narrower spread.
# There appears to be a positive relationship between floor level and resale price,
# but the relationship is difficult to assess due to overlapping observations.
# We should examine average prices and standard deviations by floor level.

# Calculate Average Resale Price by Floor Level
avg_price_floor <- aggregate(
  resale_price ~ storey_midpoint,
  data = hdb,
  FUN = mean)
  # resale_price ~ storey_midpoint means calculating resale_prices grouped by floor_midpoint
  # FUN = mean means to calculate the average for each group

# Viewing our results
avg_price_floor

# From the output, as floor level increases, average resale prices generally increases

# Lets plot a graph to see it easier
  # type o just means to include both lines and points
plot(avg_price_floor$storey_midpoint ,
     avg_price_floor$resale_price,
     type = "o",
     col = "blue",
     pch = 16,
     main ="Average HDB Resale Price By Floor Level",
     xlab = "Storey Midpoint",
     ylab = "HDB Resale Price")

# Interpretation:
# There is a strong positive association between storey midpoint
# and average HDB resale price.
# Average prices generally increase as floor level increases.
# The relationship is not perfectly linear, with a slight dip
# between storey midpoints 32 and 35.
# However, this graph does not control for other housing characteristics.
# Multiple regression is needed to examine the relationship
# while holding other included variables constant.

# This retrives the exact formula used to construct model 3
formula(model3)

# Step 5A: Model 4 - add storey midpoint
# Lets run Model 4
model4 <- lm(
  resale_price ~ floor_area_sqm + town + flat_type + storey_midpoint,
  data = hdb)

summary(model4)

# Our R square now explains approx 56%, a better improvement
  # For our storey_midpoint variable, p-value is small, hence 
  # strong statistical evidence that there is an association between floor level and resale price

# Model 4 Interpretation:
# Adding storey_midpoint increases R-squared from 0.499 to 0.5634.
# Model 4 explains approximately 56.34% of resale price variation.

# The storey_midpoint coefficient is positive (8813.76).
# Holding floor area, town and flat type constant,
# each additional floor is associated with approximately
# $8,814 higher predicted resale price.

# The coefficient is statistically significant (p < 0.001).
# Residual standard error decreases from 137373 to 128200.
# Overall, Model 4 provides a better in-sample fit than Model 3.

library(dplyr)
library(broom)

# Lets compare Models 1 - 4
model_comparison <- bind_rows(
  glance(model1),
  glance(model2),
  glance(model3),
  glance(model4),
 .id = "Model")

View(model_comparison)

# Model Comparison:
# R-squared increases from 0.316 in Model 1 to 0.563 in Model 4.
# This suggests that adding explanatory variables improves model fit.

# Residual standard error decreases from 160473 to 128190.
# Model 4 also has the lowest AIC and BIC.

# Therefore, Model 4 currently provides the best in-sample fit among the four models.

# Step 5B: Diagnose Model 4
# Breusch-Pagan test for Model 4
library(lmtest)

bptest(model4)

# Model 4 still suffers from heteroskedasticity
# So, we also need to calculate robust standard error for Model 4

library(lmtest)
library(sandwich)

coeftest(model4, vcov = vcovHC(model4, type = "HC1"))

# Robust SE Interpretation - Model 4:
# Storey midpoint remains highly statistically significant
# after applying HC1 robust standard errors.

# Tampines is the exception among the town coefficients.
# Its coefficient is approximately +2211 relative to Ang Mo Kio.
# However, its robust p-value is 0.1796 > 0.05.
# Therefore, we fail to reject H0: beta_Tampines = 0.

# There is insufficient evidence that Tampines resale prices
# differ from Ang Mo Kio, holding other variables constant.
# This does not imply that the true difference is exactly zero.


# Step 6: Prepare remaining lease variable
# Our fifth model examines whether remaining lease is associated with HDB prices
# Lets first examine our variable
str(hdb$remaining_lease)
head(hdb$remaining_lease)
View(hdb$remaining_lease)
  # remaining_lease is stored as character (texts), stored in year and months. 243,874 obs
  # We want to convert it into a numeric value

hdb$lease_years <- as.numeric(
  sub(" years?.*", "", hdb$remaining_lease)
)
  # .* removes the characters after years ie 61 years 04 months, the .* will remove the 04 months
head(hdb$lease_years)

# That was for years, now lets do for months
hdb$lease_months <- ifelse(
  grepl("month", hdb$remaining_lease),
  as.numeric(sub(".* ([0-9]+) months?.*", "\\1", hdb$remaining_lease)),
  0
)

head(hdb$lease_months)

# Extract the number of months from the remaining lease
# grepl() checks if "month" exists (TRUE/FALSE)
# ifelse() extracts months if TRUE, assigns 0 if FALSE
# .* matches any number of characters
# [0-9]+ matches one or more digits (0–9)
# () captures the matched digits
# months? matches both "month" and "months"
# \\1 retrieves the first captured group (month digits)
# as.numeric() converts the extracted text into a number
# head() displays the first 6 extracted values

# Now we need to convert the months into years to get overall in terms of years
hdb_remaining_lease_numeric <- hdb$lease_years + hdb$lease_months / 12
hdb_remaining_lease_numeric
summary(hdb_remaining_lease_numeric)

hdb$remaining_lease_numeric <- hdb_remaining_lease_numeric

# Now, the remaining lease is in our hdb data set


# Before running Model 5, lets see if flats with higher leases tend to sell higher
plot(
  hdb$remaining_lease_numeric,
  hdb$resale_price,
  main = "Remaining Lease vs Resale HDB Price" ,
  xlab = "Remaining Lease in Years",
  ylab = "Resale Price",
  pch = 16,
  col = rgb(0,0,1,0.1)
)

# For RGB, it follows red green blue in the seq, with 0 indicating no and 1 indicating yes

# In our plot, generally flats with longer lease years tend to have higher resale prices
# Spread of resale prices increases as remaining lease increases
# Since variance isnt constant, this suggests heteroskedasitcity,
# Need to examine the residuals of Model 5

# Now lets construct Model 5

# Step 6A: Model 5 - add remaining lease
# MODEL 5: Adding Remaining Lease
# Dependent variable: HDB resale price
# Independent variables: Floor area, town, flat type, storey midpoint,
# and remaining lease (years).

model5 <- lm(
  resale_price ~ floor_area_sqm + town + flat_type + storey_midpoint + remaining_lease_numeric,
  data = hdb)
summary(model5)


# 1. MODEL FIT
# R-squared = 0.6325, meaning Model 5 explains 63.25% of the
# variation in HDB resale prices.
# Compared to Model 4 (R² = 0.5634), explanatory power increased
# by 6.91 percentage points after adding remaining lease.
# Residual standard error decreased from ~$128,200 to ~$117,600,
# suggesting an improvement in model fit.

# 2. REMAINING LEASE COEFFICIENT
# Coefficient = 4709.75, p-value < 0.001.
# Holding other variables constant, an additional year of remaining
# lease is associated with a $4,709.75 higher resale price on average.
# The coefficient is statistically significant.
# However, statistical significance does not imply causation.

# 3. STOREY MIDPOINT COEFFICIENT
# Coefficient = 6065.41, p-value < 0.001.
# Holding other variables constant, an additional floor is associated
# with a $6,065.41 higher resale price on average.
# The coefficient decreased from $8,813.76 in Model 4 to $6,065.41
# in Model 5 (approximately 31.2% decrease).
# This suggests that Model 4's storey coefficient may have partly
# captured differences associated with remaining lease.
# Possible omitted variable bias (OVB), but further investigation needed.

# 4. FLOOR AREA COEFFICIENT
# Coefficient = 3948.28, p-value < 0.001.
# Holding other variables constant, an additional 1 sqm of floor area
# is associated with a $3,948.28 higher resale price on average.

# 5. TOWN AND FLAT TYPE
# Town coefficients represent price differences relative to the
# omitted reference town, holding other variables constant.
# For example, Bishan flats are associated with ~$99,652 higher
# resale prices relative to the reference town.
# Most town coefficients are statistically significant, except
# Serangoon (p = 0.491).
# Flat type coefficients are interpreted relative to the omitted
# reference flat type, holding other variables constant.

# 6. STATISTICAL SIGNIFICANCE
# Most coefficients have p-values < 0.001.
# The overall F-test is statistically significant (p < 2.2e-16),
# suggesting that the explanatory variables are jointly significant.
# However, conventional standard errors may be unreliable if
# heteroskedasticity is present.

# 7. NEXT STEPS
# Investigate correlation between storey midpoint and remaining lease.
# Examine residual plots for possible heteroskedasticity.
# Conduct Breusch-Pagan test to formally test for heteroskedasticity.
# Apply HC1 robust standard errors if heteroskedasticity is detected.
# Compare conventional and robust standard errors.


# Step 6B: Correlation and partial correlation
# Investigating correlation between storey midpoint and remaining lease
cor(
  hdb$storey_midpoint,
  hdb$remaining_lease_numeric
)
# Correlation gives an output of 0.27, 27%. Weak positive linear correlation between storey midpoint and remaining lease

# Investigate this further with partial correlation of the residual of storey midpoint and remaining lease
storey_residual <- resid(
  lm(storey_midpoint ~ floor_area_sqm + town + flat_type, data = hdb)
)
  # resid() is to extract out the residual

lease_residual <- resid(
  lm(remaining_lease_numeric ~ floor_area_sqm + town + flat_type, data = hdb)
)

# Partial Correlation of the residuals
cor(storey_residual, lease_residual)

# After controlling for floor area, town and flat type, the correlation between
# storey midpoint and remaining lease increased slightly from 0.273 to 0.289.


# CORRELATION ANALYSIS

# Raw correlation = 0.2727
# Weak positive linear correlation between storey midpoint
# and remaining lease.

# Partial correlation = 0.2889
# After controlling for floor area, town and flat type,
# the positive correlation increases slightly but remains weak.

# This suggests that higher-floor flats tend to have somewhat
# longer remaining leases, even after accounting for other controls.

# Remaining lease is also positively associated with resale prices.
# Therefore, excluding remaining lease from Model 4 may have caused
# upward omitted variable bias in the storey midpoint coefficient.

# This is consistent with the storey coefficient decreasing
# from $8,813.76 (Model 4) to $6,065.41 (Model 5).

# Note: Correlation does not imply causation.

# Step 6C: Diagnose Model 5
# Testing Model 5 for heteroskedasticity

library(lmtest)
bptest(model5)
  # Since p value is small, there is strong evidence of heteroskedasticity in Model 5

# Heteroskedasticity does not automatically bias OLS coefficients,
# but conventional standard errors may be unreliable.

# Therefore, use HC1 robust standard errors for inference.

# Calculate HC1 heteroskedasticity robust standard error

# MODEL 5: HC1 ROBUST STANDARD ERRORS
library(sandwich)
library(lmtest)
coeftest(model5, vcov. = vcovHC(model5, type = "HC1"))

# Floor area SE increased from 36.22 to 42.36 (+16.9%).
# Storey midpoint SE increased from 44.40 to 51.77 (+16.6%).
# Remaining lease SE increased from 21.98 to 22.09 (+0.5%).

# Since the SEs increased, the corresponding t-statistics decreased.
# However, all three variables remain highly statistically significant
# with robust p-values < 0.001.

# Remaining lease coefficient = 4709.75.
# Holding other variables constant, one additional year of remaining
# lease is associated with approximately $4,710 higher resale price.

# Serangoon remains statistically insignificant (robust p = 0.5314).
# Fail to reject H0 that its coefficient equals zero.

# Conclusion:
# Model 5 explains 63.25% of resale price variation.
# Key numerical predictors remain statistically significant
# after adjusting for heteroskedasticity.

# Now, we want to calculate our confidence interval
robust_vcov <- vcovHC(model5, type = "HC1")
# We are storing the HC1 robust variance-covariance matrix in an object so we can reuse it.

# Calculate 95% confidence interval using HC1 Robust Standard Error
  #coefci is the syntax for confidence level

coefci(model5, vcov. = robust_vcov, level = 0.95)

# Remaining lease: [4666.46, 4753.03]
# The entire interval is positive and excludes zero.
# Hence, remaining lease is statistically significant at 5%.

# Holding other variables constant, each additional year
# of remaining lease is associated with approximately
# $4,666 to $4,753 higher resale price (95% robust CI).

# Storey midpoint: [5963.95, 6166.88]
# The interval excludes zero, indicating statistical significance.

# Serangoon: [-6158.54, 3177.35]
# The interval includes zero, so we fail to reject H0
# that Serangoon's coefficient equals zero at the 5% level.

# HC1 robust confidence intervals account for heteroskedasticity.
# A 95% confidence level means the interval construction
# procedure captures the true coefficient in 95% of repeated
# samples under the appropriate assumptions.

# Step 7: Train-test split for predictive modelling
# We now want to move from explaining HDB resale prices to predicting them
# Predictive Modelling
# To predict, we need to split our data set
  # We split the data to evaluate predictions on observations not used for model fitting

# The model will learn from one set of data, and try to predict for the other set

# Set a random seed for reproductibility
  # We do this so that the model picks the same set of observation each time and it is consistent
set.seed(123)
  # 123 is just a random number, can input anything else

# Randomly select 80% of observations for training
train_index <- sample(
  1:nrow(hdb),
  size = 0.8 * nrow(hdb)
)
  # 1:nrow(hdb) creates a sequence from 1 to the total no of rows in hdb

# Create training and testing datasets
train_data <- hdb[train_index, ]
test_data <- hdb[-train_index, ]

# hdb[train_index] is just to select all the rows corresponding to training indices and vice versa
# We use [] and not () because () is for function, [] is for select data

# Check the no of rows 
nrow(train_data)
nrow(test_data)

# Step 7A: Train Model 5
# Now, lets fit Model 5 with the training dataset (80% of the original one)
model5_train <- lm(
  resale_price ~ floor_area_sqm + town + flat_type + storey_midpoint + remaining_lease_numeric,
  data = train_data
)

summary(model5_train)

# MODEL 5: TRAINING DATA REGRESSION

# Model estimated using 195,099 observations (80% of dataset).
# Remaining 48,775 observations reserved for testing.

# Training R-squared = 0.6321.
# Model explains 63.21% of resale price variation in training data.

# Original Model 5 R-squared = 0.6325.
# Small difference suggests similar in-sample explanatory power.

# Coefficients remain relatively stable across both models.
# However, this does not guarantee good out-of-sample predictions.

# Next: Use the trained model to predict prices in the test dataset.

# Step 7B: Predict test prices
# Predict prices for observations in test dataset
test_prediction <- predict(
  model5_train, newdata = test_data
)

# Understanding the code
# predict() Uses an estimated regression model to generate predictions.
# model5_train. This is the regression model we trained using 80% of our observations.
#newdata = test_data 
# Tells R to generate predictions using the explanatory variables from our testing dataset.

# View the first 6 predicted resale prices
head(test_prediction)

# Now, lets calculate prediction errors to see how far our predictions are from actual resale prices
test_errors <- test_data$resale_price - test_prediction
head(test_errors)
summary(test_errors)

# SUMMARY OF TEST PREDICTION ERRORS

# Mean prediction error = +$556.30.
# Average signed error is close to zero, suggesting little overall
# directional bias in the test sample.

# Median error = -$5,933.30.
# The median prediction slightly overestimates the actual price.

# Minimum error = -$322,209.20 (largest overprediction).
# Maximum error = +$796,957.60 (largest underprediction).

# Prediction errors include both positive and negative values.
# Therefore, examining only the first six observations using head()
# is insufficient to understand the overall distribution.

# Mean signed error can be misleading because positive and
# negative errors cancel each other out.

# Next: Calculate MAE to measure average prediction accuracy.

# Step 7C: Evaluate MAE, RMSE and test R-squared
# Calculate the average magnitude of prediction errors
# abs stands for absolute. we are calculating the mean absolute errors (positive only)
mae <- mean(abs(test_errors))
mae
# On average, our model's predicted HDB resale prices differ from the actual resale prices
# by approximately $95,086, regardless of whether the model overpredicts or underpredicts.

# MODEL 5: MEAN ABSOLUTE ERROR (MAE)

# MAE = $95,086.35
# On average, predicted resale prices differ from actual prices
# by approximately $95,086 in the test dataset.

# WHY USE MAE?
# Mean signed error can be misleading because positive and negative
# prediction errors cancel each other out.
# For example, our mean signed error is only +$556.30,
# despite our predictions being off by $95,086 on average.

# MAE solves this by taking the absolute value of each prediction
# error before calculating the mean.
# This measures the average magnitude of errors in actual dollar terms.

# MAE VS RMSE
# MAE measures the average absolute prediction error.
# RMSE also measures prediction accuracy but penalises large errors
# more heavily because errors are squared before averaging.

# MAE is useful for understanding how far off predictions are
# on average, while RMSE highlights particularly large errors.

# Lower MAE and RMSE generally indicate better predictive accuracy
# when comparing models on the same test dataset.

# For our HDB project, we use both metrics to evaluate Model 5.

# RMSE
# Root Mean Sq Error is similar to MAE but it penalises large prediction errors more heavily
# Dont need abs because squaring it means its positive
rmse <- sqrt(mean(test_errors^2))
rmse

# RMSE = $117,589.60
# RMSE measures prediction error, giving greater weight
# to large errors because they are squared.

# RMSE is higher than MAE ($95,086.35).
# This reflects the greater influence of large prediction errors.

# MAE is easier to interpret as average dollar error.
# RMSE is useful when large prediction mistakes are costly.

# Lower RMSE indicates better predictive accuracy
# when comparing models on the same test dataset.

# Since we have greater influence of large prediction erraors, we want to know how 
# well does our model explain variations in prices for data it has never seen

# Calculate the sum of squared errors
# We square it so that all errors are now positive
ss_res <- sum(test_errors^2)
# SS Res is Actual Price - Model Predicted Price (the residual)


# Calculate the total variation in actual resale price (TSS)
ss_total <- sum((test_data$resale_price - mean(test_data$resale_price))^2)
# This is taking the difference between the actual price and the average price

# Calculate R square on the test dataset
test_r2 <- 1 - (ss_res / ss_total)
test_r2

# SS_res measures the squared differences between actual and predicted prices
# SS_total measures the squared differences between actual and average prices
# R-squared = 1 - (SS_res / SS_total)
# Test R-squared = 0.6344, meaning the model explains 63.44% of test price variation
# Similar training and test R-squared suggests no obvious severe overfitting

# Step 7D: Investigate the largest prediction errors
# Identify the 10 largest absolute prediction errors
largest_errors <- order(abs(test_errors), decreasing = TRUE)[1:10]
largest_errors

# Extract the 10 HDB transactions with the largest prediction errors
top_10_errors <- test_data[largest_errors, ]
  # blank space after comma means to keep all the columns

# View the transactions
top_10_errors

# These are the 10 HDB flats that our model made the largest absolute prediction error
# largest difference in Actual - Predicted Price

# Observing the result, many are expensive or unusual HDB (Loft, Adjoined, DBSS)
# This suggests our model might struggle to capture the price premium associated with speical flat model charateritics 

# Since these flats our model struggled to predict, we want to see how wrong our prediction was
# Add actual prediction error to the 10
top_10_errors$prediction_error <- test_errors[largest_errors]

# View actual prices and predicted error
top_10_errors[ ,c("town", "flat_model", "resale_price", "prediction_error")]
  # the first is rows so we leave it blank to include all the rows
  # the next is c(), which stands for columns. So we input what columns we want to see

# Error = Actual - Predicted, Actual = resale_price

# Calculate average prediction error for expensive flats
mean(test_errors[test_data$resale_price >= 1000000])

# Even though R square is 63%, our model still underpredicts and struggles with expensive flats
# An explanation could be because of flat model

# Lets count how many number of transactions are for each flat model
table(hdb$flat_model)

# Our models so far only account for Flat type, but not flat model. which also plays a part

# Step 8: Model 6 - add flat model
# Model 6. Add flat model to improve price prediction
model6 <- lm(resale_price ~ floor_area_sqm + town + flat_type + storey_midpoint + remaining_lease_numeric + flat_model, data = train_data)
# We use train_data as data because we are doing predictive modelling

summary(model6)
# R now estimates different prices for each model

# For Multi Generation, the output is NA
  # This coefficient is omitted because of perfect multicollinearity.
  # flat_type MULTI-GENERATION and flat_model Multi Generation may encode the same category.
  # Verify this using table(train_data$flat_type, train_data$flat_model).


# Step 8A: Evaluate Model 6 on the same test set
# Now including flat model, we want to see if our predictions have improved. 
# This predicts our y-variable, or in this case resale prices
test_prediction1 <- predict(model6, newdata = test_data)

# Calculate prediction error
test_error1 <- test_data$resale_price - test_prediction1

# Calculate MAE
mae1 <- mean(abs(test_error1))

# Calculate RMSE
rmse1 <- sqrt(mean(test_error1^2))

# Calculate R square
ss_res1 <- sum(test_error1^2)
test_r2_1 <- 1 - (ss_res1 / ss_total)

# View results
mae1
rmse1
test_r2_1

# Difference between training R-square and test R-sqaure
# Training R-square is from the regression model we ran, it tells us how much
# Model 6 explains price variation from the data used to train it
# Test R-square tells us how well 
# Model 6 explains price variation in unseen test data

# Compare Model 5 and Model 6 predictive performance
# Model 6 test R-squared = 0.6532, compared to 0.6344 for Model 5
# Model 6 MAE = $92,795, compared to $95,086 for Model 5
# Model 6 RMSE = $114,527, compared to $117,590 for Model 5
# Adding flat_model improves predictive performance on the test dataset

# Step 9: Visualise actual versus predicted prices
# Moving on to Data Visualisation, to see how accurately Model 6 predicts HDB resale prices
# Plot actual and predicted resale prices for Model 6
plot(
  test_data$resale_price,
  test_prediction1,
  main = "Actual vs Predicted Price",
  xlab = "Actual Resale Price ($)",
  ylab = "Predicted Resale Price ($)",
  pch = 16,
  col = rgb(0,0,1, 0.1)
)

# Adding a reference line
# ab line means the eqn Y = a + bX, so ref line is Y = X , a = 0, b = 1
abline(a = 0, b = 1, col = "red", lwd = 2)


# Compare actual and predicted resale prices using Model 6
# The red line represents perfect predictions (actual = predicted)
# Points above the line indicate overprediction
# Points below the line indicate underprediction

# The model appears to overpredict some cheaper flats
# The model tends to underpredict expensive flats
# Predictions appear compressed towards the middle of the price distribution
# This suggests the model struggles to capture extreme resale prices


# Step 9A: Visualise prediction errors
# Plot predicted errors against predicted resale prices
plot(
  test_prediction1,
  test_error1,
  main = "Predicted Errors vs Predicted Prices",
  xlab = "Predicted Prices",
  ylab = "Predicted Error",
  pch = 16,
  col = rgb(0,0,1,0.1)
)

# Add a horizontal line to represent 0 prediction error
abline(h=0, col = "red", lwd = 2)

# Examine Model 6 prediction errors against predicted resale prices
# The red horizontal line represents zero prediction error
# Positive errors indicate underprediction
# Negative errors indicate overprediction

# Prediction errors are distributed on both sides of zero
# The spread of errors varies across predicted resale prices
# This suggests heteroskedasticity
# Some transactions have very large positive prediction errors
# Model 6 does not predict all HDB transactions equally accurately

# Step 9B: Examine million-dollar flat prediction errors
# WE want to check if Model 6 still underpredicts million-dollar hdb flats
# Calculate average prediction error for million-dollar flats using Model 6
mean(test_error1[test_data$resale_price >= 1000000])

# Evaluate Model 6 predictions for million-dollar HDB flats
# Model 5 average signed error: +$286,225
# Model 6 average signed error: +$261,876

# Adding flat_model reduced average underprediction by about $24,349 (8.5%)
# However, Model 6 still substantially underpredicts expensive flats
# This suggests that additional factors may help explain premium resale prices
# Note: Grouping by actual prices can contribute to this observed pattern

