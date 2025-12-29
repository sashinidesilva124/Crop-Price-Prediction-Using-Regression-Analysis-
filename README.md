library(readr)

##to set the working directory
setwd("E:/2nd Yr/2nd Sem/Case study 1/Datasets")

##to import the dataset
crop_price_data<-read.csv("Crop_price_dataset.csv")
View(crop_price_data)

##to get 1st six rows from the dataset
head(crop_price_data)

##to assign the numerical values to the State column
state_num<-c("Andhra Pradesh"=13,"Bihar"=12,"Gujarat"=11,"Haryana"=10,"Karnataka"=9,"Madhya Pradesh"=8,"Maharashtra"=7,"Orissa"=6,"Punjab"=5,"Rajasthan"=4,"Tamil Nadu"=3,"Uttar Pradesh"=2,"West Bengal"=1)
state_num
crop_price_data$state_numeric<-state_num[crop_price_data$State]

##to assign the numerical values to the Crop column
crop_num<-c("ARHAR"=1,"COTTON"=2,"GRAM"=3,"GROUNDNUT"=4,"MAIZE"=5,"MOONG"=6,"PADDY"=7,"MUSTARD"=8,"SUGARCANE"=9,"WHEAT"=10)
crop_num
crop_price_data$crop_numeric<-crop_num[crop_price_data$Crop]
crop_price_data$crop_numeric

##to get 1st six rows from the new dataset
head(crop_price_data)

##to find the missing values
missing_values<-colSums(sapply(crop_price_data,is.na))
missing_values

##to find the null values
null_values<-is.null(crop_price_data)
null_values

##to draw boxplots
boxplot_Price<-boxplot(crop_price_data$Price,xlab="Price")
boxplot_Yield<-boxplot(crop_price_data$Yield,xlab="Yield")
boxplot_Temp<-boxplot(crop_price_data$Temperature,xlab="Temperature")
boxplot_Production<-boxplot(crop_price_data$Production,xlab="Production")
boxplot_Rainfall<-boxplot(crop_price_data$RainFall.Annual,xlab="Rainfall Annual")
boxplot_state<-boxplot(crop_price_data$state_numeric,xlab="State")
boxplot_crop<-boxplot(crop_price_data$crop_numeric,xlab="Crop")


library(dplyr)

# Function to identify outliers using IQR method
remove_outliers <- function(data, columns) {
  for (col in columns) {
    Q1 <- quantile(data[[col]], 0.25, na.rm = TRUE)
    Q3 <- quantile(data[[col]], 0.75, na.rm = TRUE)
    IQR <- Q3 - Q1
    
    lower_bound <- Q1 - 1.5 * IQR
    upper_bound <- Q3 + 1.5 * IQR
    
    data <- data %>% filter(data[[col]] >= lower_bound & data[[col]] <= upper_bound)
  }
  return(data)
}

# Specify the columns from which you want to remove outliers
columns_to_clean <- c("Price", "Production", "Yield","Temperature")

# Apply the function to the dataset
cleaned_data <- remove_outliers(crop_price_data, columns_to_clean)

##draw boxplots after removing outliers
After_outlier_price<-boxplot(cleaned_data$Price,xlab="Price after removing outliers")
After_outlier_Produc<-boxplot(cleaned_data$Production,xlab="Production after removing outliers")
After_outlier_Yield<-boxplot(cleaned_data$Yield,xlab="Yield after removing outliers")
After_outlier_temp<-boxplot(cleaned_data$Temperature,xlab="Temperature after removing outliers")

model1<-lm(Price~Yield + Production + Temperature + RainFall.Annual +state_numeric+crop_numeric,data=crop_price_data)
summary(model1)
r_squared_before<-summary(model)$r.squared
r_squared_before

model_new<-lm(Price~Yield + Production + Temperature + RainFall.Annual +state_numeric+crop_numeric,data=cleaned_data)
summary(model_new)
r_sq_after<-summary(model_new)$r.squared
r_sq_after

library(car)

vif_before<-vif(model)
vif_before

vif_after<-vif(model_new)
vif_after

##to get summary statistics
library(psych)
descriptive_stat<-describe(cleaned_data)
descriptive_stat

##to get quantiles
# Select only numeric columns from the cleaned_data
numeric_data <- cleaned_data[sapply(cleaned_data, is.numeric)]

# Apply the quantile function to the numeric data
quantiles <- sapply(numeric_data, quantile)
quantiles

##to draw barcharts
dev.off()
# Step 3: Load necessary package
library(ggplot2)
# Step 4: Check the structure of cleaned_data
str(cleaned_data)
# Step 5: Create and display the plot
bar_chart <- ggplot(data = cleaned_data, aes(x = Crop)) +geom_bar(fill = "blue", color = "black") +theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(bar_chart)

dev.off()
# Step 3: Load necessary package
library(ggplot2)
# Step 4: Check the structure of cleaned_data
str(cleaned_data)
# Step 5: Create and display the plot
bar_chart <- ggplot(data = cleaned_data, aes(x = State)) +geom_bar(fill = "blue", color = "black") +theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(bar_chart)

## to draw Hisograms
######### Price
hist(cleaned_data$Price, 
     main = "Price", 
     xlab = "Price", 
     ylab = "Frequency", 
     breaks = 12, 
     col = "lightblue", 
     probability = TRUE)  # Set probability = TRUE for density

# Compute the density
density_data <- density(cleaned_data$Price)

# Add a normal distribution fit line
x <- seq(min(cleaned_data$Price), max(cleaned_data$Price), length = 100)
y <- dnorm(x, mean = mean(cleaned_data$Price), sd = sd(cleaned_data$Price))
lines(x, y, col = "black", lwd = 2)

### Production
hist(cleaned_data$Production, 
     main = "Production", 
     xlab = "Production", 
     ylab = "Frequency", 
     breaks = 12, 
     col = "lightblue", 
     probability = TRUE)  # Set probability = TRUE for density

# Compute the density
density_data <- density(cleaned_data$Production)

# Add a normal distribution fit line
x <- seq(min(cleaned_data$Production), max(cleaned_data$Production), length = 100)
y <- dnorm(x, mean = mean(cleaned_data$Production), sd = sd(cleaned_data$Production))
lines(x, y, col = "black", lwd = 2)

### Yield
hist(cleaned_data$Yield, 
     main = "Yield", 
     xlab = "Yield", 
     ylab = "Frequency", 
     breaks = 12, 
     col = "lightblue", 
     probability = TRUE)  # Set probability = TRUE for density

# Compute the density
density_data <- density(cleaned_data$Yield)

# Add a normal distribution fit line
x <- seq(min(cleaned_data$Yield), max(cleaned_data$Yield), length = 100)
y <- dnorm(x, mean = mean(cleaned_data$Yield), sd = sd(cleaned_data$Yield))
lines(x, y, col = "black", lwd = 2)

### Temperature
hist(cleaned_data$Temperature, 
     main = "Temperature", 
     xlab = "Temperature", 
     ylab = "Frequency", 
     breaks = 12, 
     col = "lightblue", 
     probability = TRUE)  # Set probability = TRUE for density

# Compute the density
density_data <- density(cleaned_data$Temperature)

# Add a normal distribution fit line
x <- seq(min(cleaned_data$Temperature), max(cleaned_data$Temperature), length = 100)
y <- dnorm(x, mean = mean(cleaned_data$Temperature), sd = sd(cleaned_data$Temperature))
lines(x, y, col = "black", lwd = 2)

### Rainfall annual
hist(cleaned_data$RainFall.Annual, 
     main = "Rainfall annual", 
     xlab = "Rainfall annual", 
     ylab = "Frequency", 
     breaks = 12, 
     col = "lightblue", 
     probability = TRUE)  # Set probability = TRUE for density

# Compute the density
density_data <- density(cleaned_data$RainFall.Annual)

# Add a normal distribution fit line
x <- seq(min(cleaned_data$RainFall.Annual), max(cleaned_data$RainFall.Annual), length = 100)
y <- dnorm(x, mean = mean(cleaned_data$RainFall.Annual), sd = sd(cleaned_data$RainFall.Annual))
lines(x, y, col = "black", lwd = 2)

##### Scatterplots
###Scatterplot for the independent variable Production
while (!is.null(dev.list())) dev.off()

library(ggplot2)

# Define your plot
plot_production <- ggplot(cleaned_data, aes(x = Production, y = Price)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(
    title = "Scatter Plot of Price vs Production",
    x = "Production",
    y = "Price"
  ) +
  theme_minimal()

# Print the plot
print(plot_production)

###Scatterplot for the independent variable yield
while (!is.null(dev.list())) dev.off()

library(ggplot2)

# Define your plot
plot_yield <- ggplot(cleaned_data, aes(x = Yield, y = Price)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(
    title = "Scatter Plot of Price vs Yield",
    x = "Yield",
    y = "Price"
  ) +
  theme_minimal()

# Print the plot
print(plot_yield)

###Scatterplot for the independent variable temperature
while (!is.null(dev.list())) dev.off()

library(ggplot2)

# Define your plot
plot_Temp <- ggplot(cleaned_data, aes(x = Temperature, y = Price)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Scatter Plot of Price vs Temperature",
    x = "Temperature",
    y = "Price"
  ) +
  theme_minimal()

# Print the plot
print(plot_Temp)

#### rainfall annual
while (!is.null(dev.list())) dev.off()

library(ggplot2)

# Define your plot
plot_rain <- ggplot(cleaned_data, aes(x = RainFall.Annual, y = Price)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Scatter Plot of Price vs Rainfall annual",
    x = "Rainfall annual",
    y = "Price"
  ) +
  theme_minimal()

# Print the plot
print(plot_rain)

##### check normality
# Assuming `model` is your linear model
model_residuals <- model_new$residuals

# Plot the histogram
hist(model_residuals, breaks = 12, col = "lightblue", probability = TRUE, main = "Histogram of Model Residuals", xlab = "Residuals")
# Add a normal distribution line
x <- seq(min(model_residuals), max(model_residuals), length = 100)
y <- dnorm(x, mean = mean(model_residuals), sd = sd(model_residuals))
lines(x, y, col = "black", lwd = 2)

# Plot the Q-Q plot
qqnorm(model_residuals, main = "Q-Q Plot of Model Residuals")
qqline(model_residuals, col = "black", lwd = 2)

### normality test
shapiro_test <- shapiro.test(model_residuals)
print(shapiro_test)

## Multicollinearity
library(car)
vif_before<-vif(model)
vif_before

vif_after<-vif(model_new)
vif_after

#multicollinearity
# Compute correlation matrix
colnames(cleaned_data)
correlation_matrix <- cor(cleaned_data[,c("Price","Production","Yield","Temperature","RainFall.Annual","state_numeric","crop_numeric")])
print(correlation_matrix)

## correlation heatmap
library(corrplot)
corrplot(correlation_matrix, 
         method = "color", 
         type = "lower", 
         order = "hclust", 
         addCoef.col = "black", 
         tl.col = "black", 
         main = "Correlogram", 
         tl.srt = 90,
         col = colorRampPalette(c("red", "white", "blue"))(200), 
         cl.lim = c(-1, 1))

### Homoscedasticity
# Extract standardized residuals
standardized_residuals <- rstandard(model_new)
standardized_residuals
# Extract predicted values(Fitted values)
predicted_values <- predict(model_new)
predicted_values
# Plot standardized residuals against predicted values
plot(predicted_values, standardized_residuals, xlab = "Predicted Values", ylab = "Standardized Residuals", main = "Plot of Predicted Values vs. Standardized Residuals", pch = 16, col = "blue") 
abline(h = 0, col = "red")  # Add horizontal line at y = 0

####### Estimate model parameters
##### Backward elimination method
###### step 1
full_model1<-lm(Price~Yield + Production + Temperature + RainFall.Annual +state_numeric+crop_numeric,data=cleaned_data)
summary(full_model1)
###### Rainfall has highest p value so we remove rainfall from the model

#### Step 2
reduced_model_1<-lm(Price~Yield + Production + Temperature +state_numeric+crop_numeric,data=cleaned_data)
summary(reduced_model_1)
### state_numeric has the highest p value so we remove state_numeric from the model

##### partial f test
anova(full_model1,reduced_model_1)

### step 3
reduced_model_2<-lm(Price~Yield + Production + Temperature+ crop_numeric,data=cleaned_data)
summary(reduced_model_2)
### temperature has the highest p value so we remove temperature from the model

##### partial f test
anova(reduced_model_1,reduced_model_2)

##### step 4
reduced_model_3<-lm(Price~Yield + Production+crop_numeric,data=cleaned_data)
summary(reduced_model_3)
### crop_numeric has the highest p value so we remove crop_numeric from the model

##### partial f test
anova(reduced_model_2,reduced_model_3)

### step 5
reduced_model_4<-lm(Price~Yield + Production,data=cleaned_data)
summary(reduced_model_4)

##### partial f test
anova(reduced_model_3,reduced_model_4)

#################### Anova table for full model
ANOVA_full_model<-anova(full_model1)
ANOVA_full_model

ANOVA_reduced_model1<-anova(reduced_model_1)
ANOVA_reduced_model1

ANOVA_reduced_model2<-anova(reduced_model_2)
ANOVA_reduced_model2

ANOVA_reduced_model3<-anova(reduced_model_3)
ANOVA_reduced_model3

ANOVA_reduced_model4<-anova(reduced_model_4)
ANOVA_reduced_model4

###### Anova table for reduced model
ANOVA_reduced_model<-anova(reduced_model_4)
ANOVA_reduced_model

