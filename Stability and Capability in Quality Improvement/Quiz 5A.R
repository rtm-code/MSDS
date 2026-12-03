# Quiz 5

require(lolcat)
require(formattable)
ro<-round.object
nqtr<-function(x,d){noquote(t(round.object(x, d)))}
options(scipen=999)

# Question 1 CORRECT
# YES 

# Question 2 CORRECT
# Period 1 = before intervention
# proportion of dropped calls?
# try: 0.1409

calls$prop = calls$dropped_calls / calls$call_sample_size

mean(calls$prop[calls$call_period == 1])

# Question 3
# CPK of period 1? 0.3588

ro(table.dist.binomial(n = 250, p = 0.1409), 4)[1:20,]

#spc.p.chart<-spc.chart.attributes.proportion.p.binomialdistribution.simple(
#  proportions = p.Chart$prop, sample.size = p.Chart$n)

spc.p.chart.calls = spc.chart.attributes.proportion.p.binomialdistribution.simple(
  proportions = calls$prop,
  sample.size = calls$call_sample_size
)

spc.p.chart.calls

(calls.UCL = unique(spc.p.chart.calls$chart1.control.limits.ucl))
(calls.LCL = unique(spc.p.chart.calls$chart1.control.limits.lcl))


# Subset data
calls.sub1 = subset(x = calls, subset = calls$call_period == 1)
calls.sub2 = subset(x = calls, subset = calls$call_period == 2)

calls.sub2

# Proportion by set

spc.sub1 = spc.chart.attributes.proportion.p.binomialdistribution.simple(
  proportions = calls.sub1$prop,
  sample.size = calls.sub1$call_sample_size,
  chart1.main = "Chart Before"
)

spc.sub2 = spc.chart.attributes.proportion.p.binomialdistribution.simple(
  proportions = calls.sub2$prop,
  sample.size = calls.sub2$call_sample_size,
  chart2.main = "Chart After"
)

par(mfrow = c(1,2))
spc.chart.attributes.proportion.p.binomialdistribution.simple(proportions = calls.sub1$prop,
                                                              sample.size = calls.sub1$call_sample_size,
                                                              chart1.ylim = c(0, 0.5),
                                                              combine.charts = "leave.par.alone",
                                                              chart1.main = "Chart 1")

spc.chart.attributes.proportion.p.binomialdistribution.simple(proportions = calls.sub2$prop,
                                                              sample.size = calls.sub2$call_sample_size,
                                                              chart1.ylim = c(0, 0.5),
                                                              combine.charts = "leave.par.alone",
                                                              chart1.main = "Chart 2")





(set1.ucl = unique(spc.sub1$chart1.control.limits.ucl))
(set1.lcl = unique(spc.sub1$chart1.control.limits.lcl))
(set1.center = unique(spc.sub1$chart1.center.line))

(set2.ucl = unique(spc.sub2$chart1.control.limits.ucl))
(set2.lcl = unique(spc.sub2$chart1.control.limits.lcl))
(set2.center = unique(spc.sub2$chart1.center.line))

#set1.center
#set2.center
proportion.test.twosample.exact.simple(sample.proportion.g1 = set1.center,
                                       sample.size.g1 = 250,
                                       sample.proportion.g2 = set2.center,
                                       sample.size.g2 = 250,
                                       alternative = "two.sided")

set2.center

zed1 = qnorm(p = set1.center, lower.tail = F)
zed1
(cpk.calls1 = zed1 / 3)
round(cpk.calls1, 4)

# Skip the whole control charting out of period 1/2
# take U/LCLs, check proportion test with it
# Take center points as the parameters
# compare via proportion test
# pnorm the average out of spec

# Question 4
# Capable? No CORRECT
# Try: Yes WRONG

# Question 5 CORRECT
# State of control for period 2? Yes/No
# Try: yes

# Question 6 CORRECT
# Proportion of dropped calls period 2
mean(calls$prop[calls$call_period == 2])
# 0.2212

# Question 7
# CPK of period 2?
# WRONG
zed2 = qnorm(p = set2.center, lower.tail = F)
zed2
(cpk.calls2 = zed2 / 3)
round(cpk.calls2, 4)




# Question 8
# Capable period 2? No CORRECT
# Try: Yes WRONG

# Question 9
# Did intervention improve performance? No
# Try: Yes WRONG

# -------------------------------------------------------------------------
# New data/problem

# Question 10 CORRECT
# State of control?
# Yes

# Question 11
# P-value of poisson test

# Question 12
# Assembly error rate before training

# Question 13 CORRECT
# State of control after training (period 2)
# Try: Yes

# Question 14
# P-value of poisson test for period 2

# Question 15
# Assembly error rate period 2

# Question 16 CORRECT
# Training result in performance improvement?
# Try: Yes

# Question 17 CORRECT
# which statistical test used?
# Multiple choice
# Try: poisson.test.twosample.simple()

# Question 18
# Percentage of time will any randomly sampled group of 5 consecutive
# assemblies have 11 or more errors?







































