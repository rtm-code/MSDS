# Quiz 2
# Measurement System Analysis

require(lolcat)
require(car)
library(dplyr)
require(dplyr)

# Question 1 --> Dependent variable is surface qual CORRECT

# Question 2 --> Cleanliness CORRECT

# Question 3 --> Treatment variable is vendor CORRECT

# Question 4 --> Degrees of freedom: 7, 6  CORRECT
# WRong: None of the above, (20, 19)
# 7 vendors, 20 samples 

# Question 5
# Acme == 1
summary.continuous(Wash)
acme = summary.continuous(Wash$Cleanliness[1:20])
round(acme$mean, 4)

# Question 6
# Variance of Quality R Us, Vendor 2
QRS = summary.continuous(Wash[Wash$Vendor == 2, ])
QRS$var

# Question 7
# Test for quality of means --> Normality CORRECT
# WRong: None of the above

# Question 8
# g3 = 0, =/= 0  CORRECT
# WRong: mu1 = mu2 ... mu(n); Not H0

# Question 9 CORRECT
# True

# Question 10 CORRECT
# p < 0.05, using confidence interval of 0.95

# Question 11
# Accept Null hypothesis CORRECT
(abc <- summary.continuous(Cleanliness ~ Vendor, Wash))
str(abc)
means = abc$mean
means

vars = abc$var
# Variance between group means
var(means)

# mean square within
msw = mean(vars)
msw

n = unique(abc$n)
n

# Mean square between
msb = round(n * var(means), 4)
msb

# F ratio
f.ratio = msb / msw
f.ratio

# was any of that necessary

# Question 11 continued

wash.aov = aov(formula = Cleanliness ~ Vendor, data = Wash)
summary(wash.aov)

sourcetable.aov = summary(wash.aov)

anova.temp = sourcetable.aov[[1]]

totaldf = sum(anova.temp$Df)
totalss = sum(anova.temp$`Sum Sq`)
total = data.frame(totaldf, totalss, "", "", "")



# Question 12
# ADA correct

Wash$ada = compute.group.dispersion.ADA(fx = Cleanliness ~ Vendor, data = Wash)
Wash$adm = compute.group.dispersion.ADM(fx = Cleanliness ~ Vendor, data = Wash)
Wash$admn1 = compute.group.dispersion.ADMn1(fx = Cleanliness ~ Vendor, data = Wash)

wash.ada = aov(formula = ada ~ Vendor, data = Wash)
summary(wash.ada)

wash.adm = aov(formula = adm ~ Vendor, data = Wash)
summary(wash.adm)

wash.admn1 = aov(formula = admn1 ~ Vendor, data = Wash)
summary(wash.admn1)

# Question 13 --> Dispersion CORRECT

# Question 14 --> Sigma1 = sigma 2 ...etc., Alt = NOT; CORRECT

# Question 15 --> F(6, 133) df  CORRECT
# WRONG: One Way Anova for location given equal variances with F(6, 53) df
# WRONG: Welch

# Question 16 --> True CORRECT

# Question 17 --> Reject CORRECT

# Question 18 --> 0 (only one that makes sense for a p-value) CORRECT

# Question 19 --> There are UNEQUAL var  CORRECT
# WRONG There is reliable difference ... 
# WRONG: There are equal var...

# Question 20 --> 25.7%
# WRONG 39.8%, 50.2%, 7.4%, 75.7%

# Question 21 --> Spikey chart (Mean ADA values)  CORRECT
# WRONG: IQR chart

# Question 22 --> Tukey HSD CORRECT

# Question 23 --> True CORRECT

# Question 24 --> True CORRECT

# Question 25 --> Location  CORRECT

# Question 26 --> Welch  CORRECT
# WRONG F (6, 133) df
# WRONG F = MSW  / MSB, F (7, 134) df

# Question 27 --> Reject CORRECT

# Question 28 --> is reliable difference between...  CORRECT
# WRONG: Reject
# Try ignoring Normality options and variance

# Question 29 --> 75.7%  CORRECT
# WRONG: 50.2%, 39.8%, 7.4%

# Question 30 --> Mean Vals chart  CORRECT
# Wrong: spiky line chart, IQR

# Question 31 --> False  CORRECT

# Question 32 --> WashUp  CORRECT
# Wrong: ACME


