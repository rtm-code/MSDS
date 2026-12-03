# Quiz 1

require(lolcat)
require(car)
require(PerformanceAnalytics)
require(devtools)

# Question 1 --> Going with 0.0029 --> Wrong. Try: -0.054
# Question 2 --> Going with 0 --> we are testing if Rho == 0
# Question 3 --> T-Test
# Question 4 --> 0.821 (from T-Test)
# Question 5 --> Fail to reject

# Rho = population correlation coefficient
# r = sample correlation coefficient
# r^2 is a sample statistic

idk = cor(CapPull)
idk

r2 = idk^2
r2
# correlation coeff = -0.05399405
# Not cor.pearson.r.onesample() --> numbers came up wrong

cor.pearson$estimate

cor.pearson.r.onesample.simple(sample.r = -0.0539,
                               sample.size = 20,
                               null.hypothesis.rho = 0,
                               alternative = "two.sided",
                               conf.level = 0.9)
# None of these values match the multiple choice options

# Problem 2
# Rivet hardness
n = 75
rho = 0.73 # process correlation coeff
r = 0.84
alpha = 0.05

# Question 6 --> 0.7056 --> wrong, try 0.84
# Question 7 --> 0.7300
# Question 8 --> Fisher Test
# Question 9 --> 0.013(08)
# Question 10 --> Reject
r^2

cor.pearson.r.onesample.simple(sample.r = r,
                               sample.size = n,
                               null.hypothesis.rho = rho,
                               alternative = "two.sided",
                               conf.level = 0.95)

# Problem 3
# Lawn Chairs
# Surface_Quality (1-10), Speed_FPM (categoricals)
# Should be Spearman

# Question 11 --> -0.084
# Question 12 --> 0?
# Question 13 --> Spearman
# Question 14 --> 0.725
# Question 15 --> Fail to Reject
alpha = 0.05

abc = rank(LawnChr$Surface_Quality, ties.method = "average")
# abc
def = rank(LawnChr$Speed_FPM, ties.method = "average")
#def

round(cor(abc, def, method = "spearman"), 3)


cor.spearman.rank(x1 = abc, x2 = def)

# Problem 4
# Sales data

# Question 16 --> 0.502
# Question 17 --> 0
# Question 18 --> point biserial
# Question 19 --> 0.0046 (rounded: 0.005)
# Question 20 --> Reject
alpha = 0.05

# round(summary.continuous(clerk ~ time, Sales), 4)

cor.point.biserial(discrete_var = Sales$clerk,
                   continuous_var = Sales$time,
                   conf.level = 0.95)#ordered = TRUE)


round(0.004691, 3)

# Problem 5

# Question 21 --> 0
# Question 22 --> Pearson Phi or Cramer V --> Try Pearson
# Question 23 --> 
# Question 24 --> 

# Beverage data
# ct region count
bevtable = transform.independent.format.to.xt(x_row = Beverage$ct,
                                              x_col = Beverage$region,
                                              weight = Beverage$count,
                                              x_row_name = "Container",
                                              x_col_name = "Region")
bevtable

bchisq = chisq.test(bevtable, correct = F)
bchisq
# Astronomically small p value, Chi Squared = 106.09

cor.pearson.phi(bevtable)
cor.cramer.v(bevtable)



round(2.2e-16, 4)







