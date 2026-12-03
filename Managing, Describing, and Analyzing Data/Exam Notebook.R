# Final Exam
# Part 1
require(lolcat)
require(devtools)
# For all exam parts: test in the following order: Normality, Variance, Means

# IMPORTANT: The order of the statistical tests for continuous data is important. 
# Be sure to perform them in this order:
# Normality 
# Variance
# Means

# Begin

# Dataset rules
# height.dat -> height values of 5000 cans
# defectives -> number of cans (r) per sample size of 100 (n) found to be defective
# for 75 different samples
# defects.dat -> the number of defects (total) counted on each individual can for 50 cans

skewness.test(height$inches)

summary.continuous(height$inches, stat.sd = T)

# test.skew(height$inches)

threshold = 4.802

n =length(height$inches)
n # 5k

frequency.dist.grouped(height$inches)
0.002 * 100

frequency.dist.ungrouped(height$inches)


# P > 3 defectives in defectives\

frequency.dist.grouped(defectives$cans)
0.16 + 0 + 0.08 + 0.013333333 
19/75

round(mean(height$inches), 4)

mu = 4.812
pop.var = var(height$inches)
conf.level = 0.95

z.test.onesample.simple(sample.mean = 4.812,
                        known.population.variance = pop.var,
                        sample.size = length(height$inches),
                        conf.level = 0.95)
round(4.811903, 4)
round(4.812097, 4)

mu.1 = mean(defectives$cans)
n.1 = length(defectives$cans)

round(proportion.test.onesample.exact.simple(sample.proportion = 0.75,
                                       sample.size = n,
                                       conf.level = 0.90)$conf.int, 4)
####################################################################
# Part 2

alpha = 0.025
beta = 0.01
delta_mu = 5
sigma = 2
delta_sigma = 1

# What is the minimum sample size required for a CHANGE IN THE MEAN

sample.size.mean.t.onesample(effect.size = delta_mu,
                             variance.est = 2^2,
                             alpha = alpha,
                             beta = beta,
                             alternative = "two.sided") 

# What is the appropriate minimum sample size required for a change IN THE STANDARD DEVIATION
ogsigma = 2 # var = 4
newsigma1 = 1 # var =1 
newsigma2 = 3 # var = 9

sample.size.variance.onesample(null.hypothesis.variance = ogsigma^2,
                               alternative.hypothesis.variance = newsigma1^2,
                               alpha = alpha,
                               beta = beta,
                               alternative = "two.sided")

sample.size.variance.onesample(null.hypothesis.variance = ogsigma^2,
                               alternative.hypothesis.variance = newsigma2^2,
                               alpha = alpha,
                               beta = beta,
                               alternative = "two.sided")

########################################################## 
##########################################################
# Part 3 of Exam

summary.continuous(pushforce$Force[pushforce$Line == 1])
summary.continuous(pushforce$Force[pushforce$Line == 2])

hist.grouped(pushforce$Force[pushforce$Line == 1])
hist.grouped(pushforce$Force[pushforce$Line == 2])

frequency.polygon.ungrouped(pushforce$Force)


dagostino.normality.omnibus.test(pushforce$Force)

dagostino.normality.omnibus.test(pushforce$Force[pushforce$Line == 1])
dagostino.normality.omnibus.test(pushforce$Force[pushforce$Line == 2])

mean(pushforce$Force[pushforce$Line == 1])
mean(pushforce$Force[pushforce$Line == 2])

summary.continuous(pushforce$Force)

# Test variance
v1 = var(pushforce$Force[pushforce$Line == 1])
v2 = var(pushforce$Force[pushforce$Line == 2])

m1 = mean(pushforce$Force[pushforce$Line == 1])
m2 = mean(pushforce$Force[pushforce$Line == 2])


variance.test.twosample.independent.simple(sample.variance.g1 = v1,
                                           sample.size.g1 = 40,
                                           sample.variance.g2 = v2,
                                           sample.size.g2 = 40)
v1
v2
m1
m2

t.test.twosample.independent.simple(sample.mean.g1 = m1,
                                    sample.variance.g1 = v1,
                                    sample.size.g1 = 40,
                                    sample.mean.g2 = m2,
                                    sample.variance.g2 = v2,
                                    sample.size.g2 = 40,
                                    conf.level = 0.95)


###############################################################################
###############################################################################
# Part 4

summary.continuous(spa)

# Test for variance

rho = cor.pearson.r.onesample.simple(sample.r = cor(spa$Before, spa$After), sample.size = length(spa$Before))
  #cor(spa$Before, spa$After)
rho

r1 = rho$estimate[1]
r1

variance.test.twosample.dependent.simple(sample.variance.g1 = var(spa$Before),
                                         sample.variance.g2 = var(spa$After),
                                         sample.size = 10,
                                         rho.estimate = r1,
                                         conf.level = 0.95)


t.test.twosample.dependent.simple.dbar(pair.differences.mean = mean(spa$Difference),
                                       pair.differences.variance = var(spa$Difference),
                                       sample.size = 10)

###############################################################################
###############################################################################
# Part 5

alpha = 0.10
conf = 0.9

summary.continuous(cracked$Result[cracked$Line == 1])
summary.continuous(cracked$Result[cracked$Line == 2])


m1 = mean(cracked$Result[cracked$Line == 1])
m1

m2 = mean(cracked$Result[cracked$Line == 2])
m2

v1 = summary.continuous(cracked$Result[cracked$Line == 1])$var
v1

v2 = summary.continuous(cracked$Result[cracked$Line == 2])$var
v2


t.test.twosample.independent.simple(sample.mean.g1 = m1,
                                    sample.variance.g1 = v1,
                                    sample.size.g1 = 50,
                                    sample.mean.g2 = m2,
                                    sample.variance.g2 = v2,
                                    sample.size.g2 = 50,
                                    conf.level = 0.9)































