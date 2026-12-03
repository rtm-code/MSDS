require(devtools)
require(lolcat)

# Question 1
# which hypothesis is generally related to the research question?
# Main / Null / Alternate / Rejection
# NOT Main / Null
# Try: Alternate

# Question 2
# Test statistics are:
# not used when testing hypothesis
# never used for calculating probabilities
# standardized statistics that have defined probability distributions --> C
# better to use since they don't have their own random sampling distributions
# C

# Question 3
# A researcher is more likely to make a Type I error with a directional (one-tailed)
# test than with a non-directional (two-tailed) test.
# True / False
# True

# Question 4
# True or False: Power is the ability to detect a true difference when it exists.
# True / False --> True

# Question 5
# A new drug therapy is being tested for efficacy as compared to a placebo. 
# The results of the study say that a statistically significant difference exists, 
# but in reality, there is no difference from the placebo. 
# This is an example of [answer]
# Type 1 error / Type 2 error / Power / Confidence
# Type 1

# Question 6
# When H0 is false and we accept H0, which of the following describe what occurred?
# Large list
# Select all --> Remove on review --> Type 2 Error, Probability = Beta

# Question 7
# If management has initially identified the requirements of a hardness test to be ⍺ = 0.01, Δ𝛍 = 1, n = 20
# and 𝛔 was estimated to be 2.0, what would the power be for to detect a change in the Mean? 
# Record your answer to 4 places after the decimal point (e.g. X.XXXX)

# 0.9325--> ????
se = 2.0 / sqrt(20)
se



q7 = power.mean.t.onesample(sample.size = 20,
                       effect.size = 1,
                       variance.est = 2.0^2,
                       alpha = 0.01,
                       alternative = "two.sided")
q7
round(q7$power, 4)

# Question 8
# If management has initially identified the requirements of a hardness test to be ⍺ = 0.01, β = 0.05, Δ𝛍 = 1, 
# and 𝛔 was estimated to be 2.0, what would be the minimum sample size needed to to detect a change in the Mean? 
# Record your answer as an integer (e.g. XX).

q8 = sample.size.mean.t.onesample(effect.size = 1,
                             variance.est = 2.0^2,
                             alpha = 0.01,
                             beta = 0.05,
                             alternative = "two.sided")
q8
round(q8$sample.size, 4)

# Question 9
# In a two-tailed situation, there are two different effects and sample sizes that need to be computed
# when doing the computations based on variances.
# True / False
# True

# Question 10
# Brute force this one
# Dependent by Design

# Question 11, 12
q11 = t.test.twosample.independent.simple(sample.mean.g1 = 72,
                                    sample.variance.g1 = 15^2,
                                    sample.size.g1 = 12,
                                    sample.mean.g2 = 64,
                                    sample.variance.g2 = 19^2,
                                    sample.size.g2 = 15,
                                    conf.level = 0.95)
q11

# Question 11 --> t statistic = 1.1903
# Question 12 --> p-value = 0.2451
# Question 13 --> Accept / Fail to Reject

# Question 14, 15
q14 = t.test.twosample.independent(g1 = ToolLife$life[ToolLife$vendor == 1],
                             g2 = ToolLife$life[ToolLife$vendor == 2])

q14
# Vendor means
# 5.237500 * 10
# 3.797500 * 10

# Vendor Variances
# 7.824038 * 10
# 2.543840 * 100

# Question 16: Means

# Question 17
# NOT: Pairing / Subdividing
# Repeat Measures


summary.continuous(Straight)[-1,]

Straight$Diff = Straight$before - Straight$after
summary.continuous(Straight)[-1,]

Straight = Straight[-c(3)]

Straight.1 = transform.dependent.format.to.independent.format(data = Straight)
Straight.1

# str(Straight.1)
Straight.1$cell = as.factor(Straight.1$cell)


t.test.twosample.dependent(x1 = Straight$before, x2 = Straight$after)

Straight$Diff = Straight$before - Straight$after

t.test.twosample.dependent.simple.dbar(pair.differences.mean = mean(Straight$Diff),
                                       pair.differences.variance = var(Straight$Diff),
                                       sample.size = 20)

# Question 19: Accept / Fail to Reject

# Question 20:
# NOT: Pairing / Repeated Measure
# Try: Matching


# Question 21
t.test.twosample.dependent.simple.meandiff(sample.mean.g1 = 3671,
                                           sample.mean.g2 = 4228,
                                           sample.variance.g1 = 246^2,
                                           sample.variance.g2 = 182^2,
                                           sample.size = 50,
                                           rho.estimate = 0.78)

# Q22 --> Try: Reject

# Question 23
variance.test.twosample.independent.simple(sample.variance.g1 = 15^2,
                                              sample.size.g1 = 12,
                                              sample.variance.g2 = 19^2,
                                              sample.size.g2 = 15)

round(0.62327, 4)
# Question 26
r = cor(Temper$before, Temper$after)


variance.test.twosample.dependent.simple(sample.variance.g1 = var(Temper$before),
                                         sample.variance.g2 = var(Temper$after),
                                         sample.size = 20,
                                         rho.estimate = r,
                                         conf.level = 0.95)


t.test.twosample.dependent.simple.meandiff(sample.mean.g1 = mean(Temper$before),
                                           sample.mean.g2 = mean(Temper$after),
                                           sample.variance.g1 = var(Temper$before),
                                           sample.variance.g2 = var(Temper$after),
                                           sample.size = 20,
                                           rho.estimate = r)
# Question 29 --> False
# Question 30 --> Yes
# 31 --> Nominal
# NOT Continuous / Ordinal

# Question 32
proportion.test.twosample.exact.simple(sample.proportion.g1 = 0.054,
                                       sample.size.g1 = 500,
                                       sample.proportion.g2 = 0.036,
                                       sample.size.g2 = 500,
                                       conf.level = 0.95)
# Question 33 --> Fail Rejection
# Question 34 --> NOT Subdividing / Matching / Pairing
  # REPEATED MEASURES

# Question 35
# NOT: 0.001, 1.000, 0.002
  # 0.000

ct = c(10, 4, 102, 34)

(ct.new = matrix(ct, nrow = 2,
                 dimnames = list("Status Before Buffing" = c("Reject",  "Accept"),
                                 "Status After Buffing" = c("Reject", "Accept"))))

mcnemar.out = proportion.test.mcnemar.simple(b = 4, c= 102)
mcnemar.out

# Question 36 --> Reject

# Question 37/38
# Time lost accident = 15
# 2 year span
# next 1 year, accident = 10
# conf level = 95%
# sample count = n * lambda
# NOT: no way to tell, Yes --> therefore No
# Sample size = lambda, not multiplying for count
# add: alternative = "two.sided"
poisson.test.twosample.simple(sample.count.g1 = 15,
                              sample.size.g1 = 2,
                              sample.count.g2 = 10,
                              sample.size.g2 = 1,
                              alternative = "two.sided"
                              )

# p-value from line 214 = 0.05281 --> round 4 digit --> 0.0528


# Test: 0.4795 --> Correct









