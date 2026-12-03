# Week 4 Quiz

install.packages("devtools")
require(devtools)
install_github("burrm/lolcat")
require(lolcat)

nqtr <- function(x, d){noquote(t(round.object(x, d)))}


# Question 1
# Create a vector of normally distributed numbers with a sample size of 10,000, 
# a mean of 5 and a standard deviation of 1. Set the seed value to 145 prior to creating the vector, 
# and answer the following questions.
# What is the mean of the data?

set.seed(145)
q1 = rnorm(n = 10000, mean = 5, sd = 1)
q1

summary.continuous(q1, stat.sd = T)

# Question 2 & 3

# THIS IS A PROBLEM FOR OFFICE HOURS


# Next, set the seed value to 100. 
# Take the random samples from an exponential population with a mean of 5, a sample size of 100, 
# and repeat 5000 times.  
# Calculate the averages for each sample of 100, then answer the following questions.
# What is the value for skewness, g3,  of the means of the sampled data? 
# Record your answer to 4 places after the decimal point (e.g. X.XXXX).

set.seed(100)
reps = 5000
n = 100 # sample size
samples = replicate(reps, rexp(n, rate = 0.2))
#View(samples)
nqtr(summary.continuous(samples, stat.sd = T), 5)
summary.continuous(samples, stat.sd = T)
mean(summary.continuous(samples, stat.sd = T)$g3.skewness)
round(mean(summary.continuous(samples, stat.sd = T)$g3.skewness), 4)
# Trying: 0.1642 WRONG
# Gives 1.9533, really high skewness. Could be possible
# TRYING: 0.1291 --> followed from lecture video, should be correctish

sampleavgs = colMeans(samples)
nqtr(summary.continuous(sampleavgs, stat.sd = T), 5)
nqtr(summary.continuous(sampleavgs, stat.sd = T), 4)

# Re-running on Feb 18:
# g3.skewness = 0.2089
# g4.kurtosis = 0.2043
# THESE ARE CORRECT

#mean(summary.continuous(samples, stat.sd = T)$g4.kurtosis)
#summary.continuous(samples[1], stat.sd = T)
# Trying 2.9876 WRONG

# Question 4
hist.grouped(samples, anchor.value = 0)
# NOT exponential, Unknown
# Try : Normal (Central Limit Theorem correct in question 5)

# Question 5
# Which of the following influence the shape of the distribution selected in Question 4?
# Sample size --> CORRECT
# Central Limit Theorem --> CORRECT
# Original Shape of Distribution --> WRONG
# Cluster Sampling --> WRONG
# Picking all and eliminating in next iteration

# Question 6
# A process has a mean of 150 and a standard deviation of 10. The sample size is n=15. 
# What is the standard error of the mean? Record your answer to 4 places after the decimal point (e.g. X.XXXX).
sd = 10
mean = 150
n = 15
sem = sd / sqrt(n)
round(sem, 4)
# Correct

# Question 7
# A stamping operation presently displays statistical control as related to a part’s outer diameter for both location 
# and dispersion. The estimated process mean is 1.575” with a standard deviation of 0.01”. 
# Given a sample size of 5, what is the probability of drawing a sample with a mean of 1.580” or more? 
# Record your answer to 4 places after the decimal point (e.g. X.XXXX).

mu = 1.575
sd = 0.01
n = 5
sem = sd / sqrt(n)
sem

z = (1.580 - mu) / sem
z
z1 =1 - pnorm(z)
z1
round(z1, 4)
# Correct

# Question 8
# Same as 7, numbers changed
mu = 1.575
sd = 0.01
n = 10
smu = 1.572

sem = sd / sqrt(n)
sem

z = (smu - mu) / sem
z
# Correct
z2 = pnorm(z)
z2
round(z2, 4)
#

# Question 9/10

# Question 11
mean(preforms$weight)
# Correct

# Question 12 & 13
# Get lower confidence limit of dataset with no other info
t.test(preforms$weight)
# Trying t test technique
round(t.test(preforms$weight)$conf.int, 4)


m = mean(preforms$weight)
s = sd(preforms$weight)

z.test.onesample.simple(sample.mean = m, known.population.variance = s^2,
                        sample.size = length(preforms$weight),
                        conf.level = 0.95)

z.test.onesample.simple(sample.mean = m, known.population.variance = s^2,
                        sample.size = length(preforms$weight),
                        conf.level = 0.75)

z.test.onesample.simple(sample.mean = m, known.population.variance = s^2,
                        sample.size = length(preforms$weight),
                        conf.level = 0.99)

# 0.75 --> 41.67, 43.9
# 0.95 --> 40.88, 44.71
# 0.99 --> 40.29, 45.31

# Question 14
# Get the variance
var = var(preforms$weight)
var

# Question 15 & 16
# variance.test.onesample

ci.var = variance.test.onesample.simple(sample.variance = s^2,
                                        sample.size = length(preforms$weight),
                                        conf.level = 0.9)
ci.var
# ci.var$conf.int
# Trying 11.9827 & 35.7022



print(sd^2)

# Question 12, 13
length(preforms$weight)


# Question 18 & 19
n = 500
m = 15
level = 0.95

proportion.test.onesample.exact.simple(sample.proportion = m / n,
                                          sample.size = n,
                                          conf.level = level)


round(proportion.test.onesample.exact.simple(sample.proportion = m / n,
                                             sample.size = n,
                                             conf.level = level)$conf.int, 4)

# Questions 20 & 21
samp = 250 # 18 ft, 2 in
c = 2.58 # lambda?
csamp = samp * c

level = 0.9

poisson.test.onesample.simple(sample.count = csamp,
                              sample.size = samp,
                              conf.level = level)

round(poisson.test.onesample.simple(sample.count = csamp,
                                    sample.size = samp,
                                    conf.level = level)$conf.int, 4)








