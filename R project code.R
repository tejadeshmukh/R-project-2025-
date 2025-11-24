#importing important libraries
library(tidyverse)
library(car)
library(lmtest)
library(GGally)
library(broom)
library(corrplot) 


#reading the dataset 
df =read.csv("C:/Users/OneDriveDesktop/Sem-I/R project/financial_stress_dataset")

head(df,10)

as.list(colnames(df))
dim(df)

#distribution of numeric variables with kde plot
numeric_vars = df

for (i in 1:ncol(numeric_vars)) {
  
  x <- numeric_vars[, i]
  var_name <- names(numeric_vars)[i]
  
  # Histogram + density together
  hist(
    x,
    main = paste("Distribution of Stressindex"),
    xlab = var_name,
    col = "lightblue",
    freq = FALSE              # Important: to overlay density
  )
  
  lines(density(x), lwd = 2)  # Add density curve
}

#correlation between the features
corrplot(cor(df), method="color", type="upper", tl.cex=0.7)

#model fitting 
model =lm(StressIndex ~ WorkHours + SleepHours + WorkPressure +
            WorkLifeBalance + FinancialStress + PhysicalActivity +
            SocialSupport + JobSatisfaction, data = df)

summary(model)



#analysis # 1. Residuals vs Fitted
plot(model, which = 1)

# 2. Normal Q–Q Plot
plot(model, which = 2)

# 3. Scale–Location Plot
plot(model, which = 3)

# 4. Residuals vs Leverage (Cook's Distance)
plot(model, which = 5)




#checking assumptions of linear regression

#linearity checking 
# 1. Residuals vs Fitted
plot(model, which = 1)

# 2. Normal Q–Q Plot
plot(model, which = 2)

# 3. Scale–Location Plot
plot(model, which = 3)

# 4. Residuals vs Leverage (Cook's Distance)
plot(model, which = 5)



#checking multicollinearity
vif(model)
std_res <- rstandard(model)
outliers <- which(abs(std_res) > 3)
outliers
boxplot(std_res, main="Boxplot of Standardized Residuals")


# Normality
shapiro.test(residuals(model))
qqnorm(residuals(model))
qqline(residuals(model), col="red", lwd=2)


# Heteroscedasticity
bptest(model)


#influence diagnostics 

cooksD <- cooks.distance(model)

plot(cooksD, type="h", main="Cook's Distance", ylab="D")
abline(h = 4/n, col="red", lty=2)

influential_points <- which(cooksD > 4/n)
influential_points

#checking autocorrelation
dwtest(model)


























