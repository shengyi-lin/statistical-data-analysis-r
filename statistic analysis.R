(Q1)
setwd("/Users/ella/Desktop")
hls_data=read.csv("health_lifestyle_survey.csv", sep = ",", header = TRUE)
summary(hls_data$BMI)
sd(hls_data$BMI)
hist(hls_data$BMI,breaks ="Sturges",prob=TRUE,xlab="BMI",main="Histogram of BMI")
lines(density(hls_data$BMI,na.rm=TURE))
#Comments:The BMI in the hsl_data seems to be roughly symmetric. Most participants seems to have the regular BMI within the range (20~30). The univariate is not perfectly normal distributed with the sd of 2.398696, due to the shrink between 25-26 on the mid of BMI, so it is not obviously skewed.

(Q2)
(i)edulevel <- c("High School", "College", "Bachelors", "Masters", "PhD")
hls_data$Education_Level <- factor(hls_data$Education_Level, levels = edulevel)
boxplot(hls_data$BMI~hls_data$Education_Level,range=1.5,main="Boxplot of BMI by Education",col="blue",xlab="Education Level",ylab="BMI")
(ii)boxplot(hls_data$Income~hls_data$Gender,range=1.5,main="Boxplot Income by Gender",col="yellow",xlab="Gender",ylab="Income")
#Comments:Higher education level may lead to slightly lower BMI as shown on the boxplot. For the Income, the male group seems to earn more.But we have to pay attention to the different sample size,because some smaller group would be more unstable and have wider box.

(Q3)
library(MASS)
x <-hls_data$BMI
y <-hls_data$Income
dens_emp <- kde2d(x, y, n = 100)
plot(x, y, main = "BMI vs Income with Contours",xlab = "BMI", ylab = "Income", col = "grey")#scatterplot
contour(dens_emp, add = TRUE, drawlabels = FALSE, col = "blue")#empirical contour
install.packages("ellipse")
library(ellipse)
mu <- c(mean(x, na.rm = TRUE), mean(y, na.rm = TRUE))
Sigma <- cov(cbind(x, y), use = "everything", method=c("pearson"))
lines(ellipse(Sigma, centre = mu), col = "red", lwd = 2)#theoratical noraml contour
#Comment: the blue empirical contour and the red theoratical normal contour are not perfectly aligned. The data seem to be more spread and not fit to the ellipse, giving the point that the bivariate normal model may not fit it perfectly.

(Q4)
#Prompt made to AI: I have a dataset 'health_lifestyle_survey.csv' with variables including Age, BMI, Exercise_Hours_per_Week, Alcohol_Units_per_Week, Sleep_Hours, Income, Gender, Smoker, Diet_Quality, Chronic_Condition, Stress_Level, Education_Level, Region. Suggest one potentially important association (pair of variables) to investigate statistically, and recommend which correlation or association test would be appropriate (Pearson, Spearman, point-biserial, chi-square, etc.), briefly justify your choice.
#AI's response: A plausible and important association to investigate is between 'Exercise_Hours_per_Week' and 'BMI'. Rationale: Exercise is expected to influence body mass index; typically increased exercise associates with lower BMI. Both variables are continuous, so Pearson's correlation is a reasonable first choice to test for linear association. If outliers or non-normality are present, Spearman's rank correlation can be used as a robust alternative.

# Hypotheses
# Null hypothesis(H0): rho is 0(there is no linear correlation between Exercise Hours Per Week and BMI)
# Alternative hypothesis(H1): rho is not 0(there is a linear correlation between Exercise Hours Per Week and BMI)

cor.test(hls_data$Exercise_Hours_per_Week, hls_data$BMI, method="pearson")
r = cor(hls_data$Exercise_Hours_per_Week, hls_data$BMI, use="complete.obs")
#r=-0.5822079, which gives a relatively strong negative linear relationship between Exercise_Hours_Per_Week and BMI.
#p-value=5.522e-15(<<0.05), which is far smaller than alpha=0.05. So at the 5% significance level, we reject H0. 

clean = complete.cases(hls_data$Exercise_Hours_per_Week, hls_data$BMI)
n = sum(clean)
z = (1/2)*log((1+r)/(1-r))
se = 1/sqrt(n-3)
z_low = z - 1.96*se; z_high = z + 1.96*se
r_lo = tanh(z_low); r_hi = tanh(z_high)
print(paste("DIY Fisher Z 95% CI:", r_lo, r_hi))