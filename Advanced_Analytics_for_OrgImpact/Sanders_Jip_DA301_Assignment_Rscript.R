## LSE Data Analytics Online Career Accelerator 
# DA301:  Advanced Analytics for Organisational Impact

###############################################################################

# Assignment 5 scenario
## Turtle Games’s sales department has historically preferred to use R when performing 
## sales analyses due to existing workflow systems. As you’re able to perform data analysis 
## in R, you will perform exploratory data analysis and present your findings by utilising 
## basic statistics and plots. You'll explore and prepare the data set to analyse sales per 
## product. The sales department is hoping to use the findings of this exploratory analysis 
## to inform changes and improvements in the team. (Note that you will use basic summary 
## statistics in Module 5 and will continue to go into more detail with descriptive 
## statistics in Module 6.)

################################################################################

## Assignment 5 objective
## Load and wrangle the data. Use summary statistics and groupings if required to sense-check
## and gain insights into the data. Make sure to use different visualisations such as scatterplots, 
## histograms, and boxplots to learn more about the data set. Explore the data and comment on the 
## insights gained from your exploratory data analysis. For example, outliers, missing values, 
## and distribution of data. Also make sure to comment on initial patterns and distributions or 
## behaviour that may be of interest to the business.

################################################################################

# Module 5 assignment: Load, clean and wrangle data using R

## 1. Open your RStudio and start setting up your R environment. 

## 2. Import all the required libraries for the analysis and view the data. 
# Import the necessary libraries.
install.packages("corrplot")

library(tidyverse)
library(readr)
library(dplyr)
library(tidyr)
library(skimr)
library(DataExplorer)
library(ggplot2)
library(purrr)

getwd()

# Load the data ('turtle_reviews.csv').
df <- read.csv(file.choose(), header=T)
df = read.csv('~/Desktop/LSE_DA301_assignment_files_new/turtle_reviews.csv', header=TRUE)

# View data.
view(df)
dim(df)
str(df)


## 2. Open a new R script and import the turtle_review.csv data file, which you can download from 
##      Assignment: Predicting future outcomes. (Note: You can use the clean version of the data 
##      you saved as csv in module 1, or, can manually drop and rename the columns as per the instructions 
##      in module 1. Drop ‘language’ and ‘platform’ and rename ‘remuneration’ and ‘spending_score’) 
# Check columns.
colnames(df)

# Check whether any useful information can be extracted from these columns.
unique(df$platform)
unique(df$language)
# No unique values, so it's not relevant for analysis.

# Drop columns.
df <- subset(df, select= -c(language,platform,review,summary))
names(df)

# Rename columns.
df <- df %>%
  rename(remuneration=remuneration..k..,
         spending_score=spending_score..1.100.)

## 4. Load and explore the data.
##    - View the head the data.
##    - Create a summary of the new data frame.
# View new df.
glimpse(df)

# Check for empty values.
sum(is.na(df))

# Summary statistics.
skim(df)
DataExplorer::create_report(df,
                            output_file = "EDA_Report.html",
                            output_dir = getwd())

## 5. Perform exploratory data analysis by creating tables and visualisations to better understand 
##      groupings and different perspectives into customer behaviour and specifically how loyalty 
##      points are accumulated. Example questions could include:
##    - Can you comment on distributions, patterns or outliers based on the visual exploration of the data?
##    - Are there any insights based on the basic observations that may require further investigation?
##    - Are there any groupings that may be useful in gaining deeper insights into customer behaviour?
##    - Are there any specific patterns that you want to investigate

# Correlation between numerical variables.
cor(df %>% select_if(is.numeric))

# Visualise correlations using a heatmap.
library(corrplot)
corrplot(cor(df %>% select_if(is.numeric)), 
         method = "square",
         tl.col='black')

## 6. Create
##    - Create scatterplots, histograms, and boxplots to visually explore the loyalty_points data.
##    - Select appropriate visualisations to communicate relevant findings and insights to the business.

# Loyalty points distribution.
# Histogram.
ggplot(df, aes(x = loyalty_points)) +
  geom_histogram(binwidth = 600, fill = 'salmon', color='black') +
  theme_classic() +
  labs(title = 'Distribution of Loyalty Points',
       x = 'Loyalty Points',
       y = 'Count of Turtle Games Customers')

# Compare Age and Loyalty points.
# Scatter plot.
ggplot(df,
       mapping=aes(x=jitter(age), y=loyalty_points, col=gender)) +
  geom_point(alpha=.75, size=1) +
  geom_smooth(lwd=1,se=FALSE) +
  scale_x_continuous(breaks=seq(0, 100, 5), "Age of Customer") +
  scale_y_continuous(breaks=seq(0, 8000, 1000), "Turtle Games Loyalty Points") +
  # Add a title and subtitle.
  labs(title="Relationship between Age and Loyalty Points per Gender") +
  # Facet by Gender
  facet_wrap(~gender) +
  theme_minimal()

# Loyalty points per Gender
# Boxplot
ggplot(df, aes(x=gender, y=loyalty_points)) +
  geom_violin(fill='salmon') +
  geom_boxplot(fill='white', width=.25,
               outlier.color = 'black', outlier.size = .8,
               outlier.shape = 'circle') +
  labs(title='Loyalty Points by Gender',
       x='Gender',
       y = 'Loyalty Points') +
  theme_classic()

# Loyalty points per Education
# Boxplot
ggplot(df, aes(x=education, y=loyalty_points)) +
  geom_violin(fill='lightyellow') +
  geom_boxplot(fill='white', width=.25,
               outlier.color = 'black', outlier.size = .8,
               outlier.shape = 'circle') +
  labs(title='Loyalty by education level',
       x='Education',
       y = 'Loyalty Points') +
  theme_classic()

# Age  distribution
ggplot(df, aes(x = age)) +
  geom_histogram(binwidth = 6, fill = 'violet', color='black') +
  theme_classic() +
  labs(title = 'Distribution of Age',
       x = 'Age',
       y = 'Count of Turtle Games Customers')

# Spending Score distribution
ggplot(df, aes(x = spending_score)) +
  geom_histogram(binwidth = 10, fill = 'lightblue', color='black') +
  theme_classic() +
  labs(title = 'Distribution of Spending Score',
       x = 'Spending Score (1-100)',
       y = 'Count of Turtle Games Customers')

# Loyalty points vs Spending Score
# Scatter
ggplot(df,
       mapping=aes(x=spending_score, y=loyalty_points, col=education)) +
  geom_point(alpha=.75, size=.3) +
  geom_smooth(lwd=1,se=FALSE) +
  scale_x_continuous(breaks=seq(0, 100,20), "Spending Score") +
  scale_y_continuous(breaks=seq(0, 8000, 1000), "Turtle Games Loyalty Points") +
  # Add a title and subtitle.
  labs(title="Relationship between Spending Score and Loyalty Points per Education") +
  # Facet by Education
  facet_wrap(~education) +
  theme_minimal()

# Outliers/Distribution check: Spending Score and education.
ggplot(df, aes(x=education, y=spending_score)) +
  geom_violin(fill='lightblue') +
  geom_boxplot(fill='white', width=.25,
               outlier.color = 'black', outlier.size = .8,
               outlier.shape = 'circle') +
  labs(title='Spending Score by education level',
       x='Education',
       y = 'Spending Score - 1 to 100') +
  theme_classic()

# Wage distribution.
ggplot(df, aes(x = remuneration)) +
  geom_histogram(binwidth = 10, fill = 'lightgreen', color='black') +
  theme_classic() + 
  labs(title = 'Wage Distribution of Turtle Games Customer Pool',
       x = 'Remuneration (in GBP x1000)',
       y = 'Count of Turtle Games Customers')

# Outliers/Distribution check: Remuneration and Education.
ggplot(df, aes(x=education, y=remuneration)) +
  geom_violin(fill='lightgreen') +
  geom_boxplot(fill='white', width=.25,
               outlier.color = 'black', outlier.size = .8,
               outlier.shape = 'circle') +
  labs(title='Wage by Education level',
       x='Education',
       y = 'Wage - in GBP x1000') +
  theme_classic()

# Loyalty points vs Spending Score
# Scatter
ggplot(df,
       mapping=aes(x=remuneration, y=loyalty_points, col=education)) +
  geom_point(alpha=.75, size=.3) +
  geom_smooth(lwd=1,se=FALSE) +
  scale_x_continuous(breaks=seq(0, 100,20), "Remuneration (in GBP x1000)") +
  scale_y_continuous(breaks=seq(0, 8000, 1000), "Turtle Games Loyalty Points") +
  # Add a title and subtitle.
  labs(title="Relationship between Remuneration and Loyalty Points per Education") +
  # Facet by Education
  facet_wrap(~education) +
  theme_minimal()

## 7. Note your observations and recommendations to the technical and business users.

### Age seems to have a fairly balanced distribution.
### Remuneration and loyalty points are both positively skewed, 
### indicating the presence of higher earners or larger point earners, which may represent outliers or a tiered system.
### Spending score is somewhat symmetric with moderate variance, 
### but the histogram suggests potential mild skew.
### As outliers offer actionable insights, they are kept for analysis,
### they are true to the data and represent customers.

###############################################################################
###############################################################################

# Assignment 6 scenario

## In Module 5, you were requested to redo components of the analysis using Turtle Games’s preferred 
## language, R, in order to make it easier for them to implement your analysis internally. As a final 
## task the team asked you to perform a statistical analysis and create a multiple linear regression 
## model using R to predict loyalty points using the available features in a multiple linear model. 
## They did not prescribe which features to use and you can therefore use insights from previous modules 
## as well as your statistical analysis to make recommendations regarding suitability of this model type,
## the specifics of the model you created and alternative solutions. As a final task they also requested 
## your observations and recommendations regarding the current loyalty programme and how this could be 
## improved. 

################################################################################

## Assignment 6 objective
## You need to investigate customer behaviour and the effectiveness of the current loyalty program based 
## on the work completed in modules 1-5 as well as the statistical analysis and modelling efforts of module 6.
##  - Can we predict loyalty points given the existing features using a relatively simple MLR model?
##  - Do you have confidence in the model results (Goodness of fit evaluation)
##  - Where should the business focus their marketing efforts?
##  - How could the loyalty program be improved?
##  - How could the analysis be improved?

################################################################################

## Assignment 6 assignment: Making recommendations to the business.

## 1. Continue with your R script in RStudio from Assignment Activity 5: Cleaning, manipulating, and 
##     visualising the data.
## 2. Load and explore the data, and continue to use the data frame you prepared in Module 5.
## 3. Perform a statistical analysis and comment on the descriptive statistics in the context of the 
##     review of how customers accumulate loyalty points.
##  - Comment on distributions and patterns observed in the data.
##  - Determine and justify the features to be used in a multiple linear regression model and potential
##.    concerns and corrective actions.
## 4. Create a Multiple linear regression model using your selected (numeric) features.
##  - Evaluate the goodness of fit and interpret the model summary statistics.
##  - Create a visual demonstration of the model
##  - Comment on the usefulness of the model, potential improvements and alternate suggestions that could 
##     be considered.
##  - Demonstrate how the model could be used to predict given specific scenarios. (You can create your own 
##     scenarios).
## 5. Perform exploratory data analysis by using statistical analysis methods and comment on the descriptive 
##     statistics in the context of the review of how customers accumulate loyalty points.
## 6. Document your observations, interpretations, and suggestions based on each of the models created in 
##     your notebook. (This will serve as input to your summary and final submission at the end of the course.)

################################################################################

# Summarise key stats for selected features
summary(df)

# Compute descriptive statistics.
### Call the function to calculate the descriptive statistics of loyalty points
mean(df$loyalty_points) 
median(df$loyalty_points)

# Determine the minimum and maximum value.
min(df$loyalty_points)  
max(df$loyalty_points) 

# Range = Max - Min.
max(df$loyalty_points)- min(df$loyalty_points) 

# Calculate Q1 and Q3.
quantile(df$loyalty_points, 0.25)  
quantile(df$loyalty_points, 0.75)

# Calculate IQR.
IQR(df$loyalty_points)  

# Use the summary() function.
summary(df$loyalty_points)

# Determine the variance.
var(df$loyalty_points)  

# Return the standard deviation.
sd(df$loyalty_points)  

# Distribution of the data.
# Specify boxplot function.
boxplot(df$loyalty_points)

# Specify histogram function.
hist(df$loyalty_points)

# Determine normality of data.
# Specify qqnorm function (draw a qqplot).
qqnorm(df$loyalty_points)
# Specify qqline function.
qqline(df$loyalty_points) 

## Shapiro-Wilk test:
# Specify shapiro.test function (Shapiro-Wilk test).
shapiro.test(df$loyalty_points)

### loyalty_points are not normally distributed,
### the Shapiro-Wilks test indicates a significant deviation from normality. 
### p-value is very small, we conclude that the data doesn't follow a normal distribution.

## Skewness and Kurtosis
# Install the moments package and load the library.
install.packages('moments') 
library(moments)

# Specify the skewness and kurtosis functions.
skewness(df$loyalty_points) 
kurtosis(df$loyalty_points)

### Skewness of 1.46 shows distribution is skewed to the right.
### Kurtosis of 4.71 indicates that there are more outliers than expected.
### Loyalty points are not normally distributed, concentrated among low/mid loyalty points
### with a few customers with significant points.

### Call the function to calculate the descriptive statistics of spending score
mean(df$spending_score) 
median(df$spending_score)

# Determine the minimum and maximum value.
min(df$spending_score)  
max(df$spending_score) 

# Range = Max - Min.
max(df$spending_score)- min(df$spending_score) 

# Calculate Q1 and Q3.
quantile(df$spending_score, 0.25)  
quantile(df$spending_score, 0.75)

# Calculate IQR.
IQR(df$spending_score)  

# Use the summary() function.
summary(df$spending_score)

# Determine the variance.
var(df$spending_score)  

# Return the standard deviation.
sd(df$spending_score)  

# Distribution of the data.
# Specify boxplot function.
boxplot(df$spending_score)

# Specify histogram function.
hist(df$spending_score)

# Determine normality of data.

# Specify qqnorm function (draw a qqplot).
qqnorm(df$spending_score)

# Specify qqline function.
qqline(df$spending_score) 

## Shapiro-Wilk test:
# Specify shapiro.test function (Shapiro-Wilk test).
shapiro.test(df$spending_score)

### similar to loyalty points, spending score also doesn't follow normal distribution,
### the W-value is close to one, indicating that data is 'almost' normal.

## Skewness and Kurtosis
# Specify the skewness and kurtosis functions.
skewness(df$spending_score) 
kurtosis(df$spending_score)

### Skewness of -.04 indicates almost symmetrical distribution
### Kurtosis of 2.11 is flatter than normal, most of data is around the mean.
### Custmomer base is not extreme in spending, spending_score has a well-calibrated metric.

######

### Call the function to calculate the descriptive statistics of remuneration.
mean(df$remuneration)
median(df$remuneration)

# Determine the minimum and maximum value.
min(df$remuneration)  
max(df$remuneration) 

# Range = Max - Min.
max(df$remuneration)- min(df$remuneration) 

# Calculate Q1 and Q3.
quantile(df$remuneration, 0.25)  
quantile(df$remuneration, 0.75)

# Calculate IQR.
IQR(df$remuneration)  

# Use the summary() function.
summary(df$remuneration)

# Determine the variance.
var(df$remuneration)  

# Return the standard deviation.
sd(df$remuneration)  

# Distribution of the data.

# Specify boxplot function.
boxplot(df$remuneration)


# Specify histogram function.
hist(df$remuneration)

######

# Determine normality of data.

# Specify qqnorm function (draw a qqplot).
qqnorm(df$remuneration)

# Specify qqline function.
qqline(df$remuneration) 

## Shapiro-Wilk test:
# Specify shapiro.test function (Shapiro-Wilk test).
shapiro.test(df$remuneration)

### Remuneration also doesn't follow normal distribution,
### however, a W-value of .97 indicates that the data is 
### close to normal distribution.

## Skewness and Kurtosis
# Specify the skewness and kurtosis functions.
skewness(df$remuneration) 
kurtosis(df$remuneration)

### Skewness .41 is slightly positively skewed.
### Majority of customers earns lower than average, with a few high earners
### Kurtosis of 2.59 shows values is well-spread, similar to spending score.
### Slight skewness indicates that there is a small premium customer-group.

###############################################################################


# Visualise distributions with density lines
par(mfrow = c(1, 3))
# Loyalty Points
hist(df$loyalty_points, col = "lightblue", main = "Loyalty Points", xlab = "Loyalty Points", prob = TRUE)
lines(density(df$loyalty_points), col = "darkblue", lwd = 2)
# Remuneration
hist(df$remuneration, col = "salmon", main = "Remuneration (£k)", xlab = "Income", prob = TRUE)
lines(density(df$remuneration), col = "darkred", lwd = 2)
# Spending Score
hist(df$spending_score, col = "lightgreen", main = "Spending Score", xlab = "Score", prob = TRUE)
lines(density(df$spending_score), col = "darkgreen", lwd = 2)

### 
install.packages('psych')
library('psych')

# Keep only numeric columns
num_df <- df[sapply(df, is.numeric)]
str(num_df)

# Generate the correlation plot
corPlot(num_df, cex = 2)

# Test MLR
model1 <- lm(loyalty_points~remuneration+spending_score+age,data =num_df)
summary(model1)

# Check multicollinearity
library(car)
vif(model1)

## VIF close to one indicates that there is no multicollinearity 
## between remuneration, age and spending score.
## age is not correlated strongly enough to be added to the MLR

# Determine normality of the MLR model
qqnorm(residuals(model1))
qqline(residuals(model1), col='blue')

# Test MLR without age
model2 <- lm(loyalty_points~remuneration+spending_score, data =num_df)
summary(model2)

# Check multicollinearity
library(car)
vif(model2)

#Residual plot
plot(model2)

## VIF closer to one indicates that there is no multicollinearity 
## between remuneration and spending score.

# Determine normality of the MLR model
qqnorm(residuals(model2))
qqline(residuals(model2), col='orange')

# Test the model
model2_test <- data.frame(
  remuneration = c(15.58, 15.58, 16.4, 57.4, 58.22, 58.22, 58.22),
  spending_score = c(14, 99, 15, 77, 35, 95, 11))

# Check test set
head(model2_test)

# Create predict function
predictTest <- predict(model2, newdata=model2_test,
                      interval='confidence')

# Display the prediction data frame
predictTest


#########################
# K-means library
library(factoextra)

fviz_nbclust(num_df, kmeans, method='wss')+
  labs(subtitle='Elbow Method')

# Create the cluster
model <- kmeans(num_df, centers=5, nstart=100)
print(model)

# Visualise K-means
fviz_cluster(model, data=num_df)
table(model$cluster)

# Display interactive chart
library(plotly)

# Create a subset of the dataframe with selected columns
df_3d <- subset(df, select= -c(age,product))
names(df_3d)

# View the first few rows to confirm
head(df_3d)

# 3D Scatter Plot 
plot_ly(df_3d,
        x=~remuneration,
        y=~spending_score,
        z=~loyalty_points,
        color=~factor(education))

### View individual customers clustered together from different angles.

# Interactive chart Spending Score on Loyalty Points
viz_1 <- plot_ly(df,
               x=~spending_score,
               y=~loyalty_points,
               type='scatter',
               mode='markers',
               frame=~education,
               showlegend=FALSE)
viz_1 %>%
  animation_button(x=1,xanchor = 'right', y = 1, yanchor = 'bottom')%>%
  animation_slider(currentvalue = list(prefix='Education ', font= list(color='blue'))
  ) %>%
  animation_opts(frame=3000000, easing='circle-in')

# Interactive chart Remuneration on Loyalty Points
viz_2 <- plot_ly(df,
               x=~remuneration,
               y=~loyalty_points,
               type='scatter',
               mode='markers',
               frame=~education,
               showlegend=FALSE)
viz_2 %>%
  animation_button(x=1,xanchor = 'right', y = 1, yanchor = 'bottom')%>%
  animation_slider(currentvalue = list(prefix='Education ', font= list(color='orange'))
  ) %>%
  animation_opts(frame=3000000, easing='circle-in')

###############################################################################
###############################################################################