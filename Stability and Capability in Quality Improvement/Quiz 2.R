# Quiz 2 

require(lolcat)

# Bag Weight Questions
# All correct except Question 8
# Question 1 --> 109.9781 Correct
# Question 2 --> 2.062 Correct
spc.chart.variables.mean.and.meanrange(data = BagWeight$Bag_Weight,
                                       sample = BagWeight$Week,
                                       chart1.main = "Xbar",
                                       chart2.main = "R Chart")


xbar.r.eval = spc.chart.variables.mean.and.meanrange(data = BagWeight$Bag_Weight,
                                                     sample = BagWeight$Week)
xbar.r.eval

xbar.r.eval$chart2.center.line

# Question 3 Correct
xbar.r.eval$chart1.control.limits.ucl
# Question 4 Correct
xbar.r.eval$chart1.control.limits.lcl
# Question 5 Correct
round(xbar.r.eval$chart2.control.limits.ucl[1], 4)
# Question 6 Correct
xbar.r.eval$chart2.control.limits.lcl
# Question 7 --> Guessing it's this: "is control violation: False" --> Yes Correct
xbar.r.eval$chart1.is.control.violation
# Question 8 --> Try: Office Hours
# Still wrong: 0.3965, 0.8672, 0.798

# TRYING: SD(X) first

# SD(R) = d3 * Rbar / (d2)
# SD(X) = Rbar / d2 * sqrt(n)
n = 5
d2 = 2.326
d3 = 0.864
xbar.r.eval$chart2.center.line

d2 * sqrt(n)

n.0.5 = sqrt(n)

d2

sd.xbar = (xbar.r.eval$chart2.center.line) / (d2 * sqrt(n))
sd.xbar
round(sd.xbar, 4)
Rbar = xbar.r.eval$chart2.center.line[1]
Rbar

moo = 0.864 * 2.062 / 2.2326
moo
round(moo, 4)

########################################################################################################
# Data set 2
# n = 8, therefore move to X and S chart
# k = 31
# This section was done incorrectly, Retry section. Q9, Q15, Q16 correct

spc.chart.variables.mean.and.meanstandarddeviation(data = ShearedSheet$Width_Deviation,
                                                   sample = ShearedSheet$Subgroup,
                                                   chart1.main = "Mean Chart",
                                                   chart2.main = "S Chart",
                                                   chart1.ylab = "Avg",
                                                   chart2.ylab = "Std Dev")



xbar.r.eval.2 = spc.chart.variables.mean.and.meanstandarddeviation(data = ShearedSheet$Width_Deviation,
                                                     sample = ShearedSheet$Subgroup)
xbar.r.eval.2

# Question 9 Correct
round(xbar.r.eval.2$chart1.center.line[1], 4)
# Question 10 --> did it wrong first time. Try: 1.1342
round(xbar.r.eval.2$chart2.center.line[2], 4)
# Question 11
round(xbar.r.eval.2$chart1.control.limits.ucl[1], 4)
# Question 12
round(xbar.r.eval.2$chart1.control.limits.lcl[1], 4)
# Question 13
round(xbar.r.eval.2$chart2.control.limits.ucl[1], 4)
# Question 14
round(xbar.r.eval.2$chart2.control.limits.lcl[1], 4)
# Question 15 --> Yes, in state of stat control

# Question 16 --> Not normal
shapiro.test(ShearedSheet$Width_Deviation)
qqnorm(ShearedSheet$Width_Deviation)

# Question 17 --> Try: Exponential
# NOT Lognormal (full guess), also likely not normal

# Question 18 --> Select all, eliminate out
# ONLY: Skewness/Kurtosis, Epps Pulley

# Question 19 --> Guessing, Normal
# NOT: lognormal
qqnorm(xbar.r.eval.2$chart1.series)

# Question 20 --> Guessing: Central Limit Theorem
# NOT: Measurement Scales

xbar.r.eval.2

# Question 21 --> Yes, normal CORRECT
shapiro.test(Furnace$Furnace_Temperature)

# Question 22 --> Try: Skewness AND Kurtosis
# NOT: Anderson Darling / Shapiro Wilks

summary.continuous(Furnace)

# Question 23 --> 1.2744 CORRECT
summary.continuous(Furnace$Furnace_Temperature)
# Question 24 --> 0.0175 CORRECT
# Question 25 --> 1.3209 CORRECT
round(abc$chart1.control.limits.ucl[1], 4)
# Question 26 --> 1.2279 CORRECT
round(abc$chart1.control.limits.lcl[1], 4)


spc.chart.variables.individual.and.movingrange.normal.simple(Furnace$Furnace_Temperature)

abc = spc.chart.variables.individual.and.movingrange.normal.simple(Furnace$Furnace_Temperature)

abc

# spc.individuals.chart(Furnace$Furnace_Temperature, n.sigma = 3)

# Question 27 --> 0.0572 CORRECT
round(abc$chart2.control.limits.ucl, 4)

# Question 28 --> NA CORRECT
round(abc$chart2.control.limits.lcl, 4)

# Question 29 --> Yes CORRECT
abc$chart1.is.control.violation

abc$chart2.is.control.violation

# Question 30: Try: sample.size = 2 --> MR / d2 = 0.0155

sd.furnace = sd(Furnace$Furnace_Temperature)
sd.furnace

#uclx.sd = unique(abc$chart1.center.line) + 3 * sd.furnace
#lclx.sd = unique(abc$chart1.center.line) - 3 * sd.furnace

mr.bar = unique(abc$chart2.center.line)
mr.bar

d2 = spc.constant.calculation.d2(sample.size = 1)
d2

d3 = spc.constant.calculation.d2(sample.size = 2)
d3

sigma = mr.bar / d3
sigma
round(sigma, 4)

# Sigma = MR / d2


