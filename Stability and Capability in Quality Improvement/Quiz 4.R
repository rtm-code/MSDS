# Quiz 4
require(lolcat)
require(formattable)
ro<-round.object
nqtr<-function(x,d){noquote(t(round.object(x, d)))}
options(scipen=999, digits=7)


# QUESTIONS 1-10: CORRECT


# Question 1-7: Bag Weight Data
# random sample = 5
# 30 consecutive shipments, n =  150
# nominal/target value = 110
# USL = 112, LSL = 108

# Question 1
# State of control? True

# Question 2: p-values for normality
nqtr(summary.continuous(BagWeight$Bag_Weight),4)

anderson.darling.normality.test(BagWeight$Bag_Weight)

# Question 3: value of Cp
spcxbar.r<-spc.chart.variables.mean.and.meanrange(data = BagWeight$Bag_Weight,
                                                  sample = BagWeight$Week,
                                                  stat.lsl = 108,
                                                  stat.target = 110,
                                                  stat.usl = 112,
                                                  chart1.main = "Mean Chart - Diameter",
                                                  chart2.main = "Range Chart")

ro(spcxbar.r$capability[1,1:4], 4)

# Question 4: value of cpk
ro(spcxbar.r$capability[2, 1:4], 4)

# Question 5: value of cpm
ro(spcxbar.r$capability)

# Question 6: Process capable? No
# Wrong True

# Question 7: PPM out of specs
# Take PPM lower, PPM upper. Add together
# divide by 1 million
# Taaaadaaaa
spcxbar.r
ppm1 = 20000 / 1000000
ppm1
ppm1 * 100

ppm2 = 24114 / 1000000
ppm2
ppm2 * 100

# 2% WRONG
# Try: 2.4114 CORRECT

# Question 8: state of control? Yes

# Question 9: Distribution? Exponential
# NOT lognormal

# Question 10: Cp value?

(nt.exp.low<-natural.tolerance.exp.low(x = ShearedSheet$Width_Deviation, low = min(ShearedSheet$Width_Deviation)))

min(ShearedSheet$Width_Deviation)

# Find the UNPL and LNPL --------------------------
(LNPL.exp.low<-nt.exp.low$lower.limit)
(UNPL.exp.low<-nt.exp.low$upper.limit)

# mc<-rexp.low(n = 100000, low = 6.76, mean = mean(RFP$Time))
# mc = rexp.low(n = 100000, low = nt.exp.low$lower.limit, mean = mean(ShearedSheet$Width_Deviation))

# Inputs # what if 0 LSL --> That's worse
LSL = NA
# is target 0?
USL = 7
target = 0 # "nominal"

d = ShearedSheet$Width_Deviation

nt.d = natural.tolerance.exp.low(x = d, low = min(d))
nt.d
# min(d)
# proportion out of spec?
#(l.out = pexp.low(q = LSL, low = min(d), mean = mean(d), lower.tail = T))
#l.out = pexp(q = LSL, )
# l.out --> SHOULD be NA
(u.out = pexp.low(q = USL, low = min(d), mean = mean(d), lower.tail = F))
# u.out
(tot.out = l.out + u.out)
# tot.out
med = median(d)
mean.d = mean(d)
nat.tol.est = nt.exp.low$natural.tolerance
nat.tol.est
s = sd(d)
s
# observed above/below spec
obs.above.spec = sum(d > USL)
obs.above.spec
obs.below.spec = sum(d < LSL)
# obs.below.spec # --> this is NA because LSL is NA
totaln = length(d)
totaln

abc = spc.capability.summary.ungrouped.nonnormal.simple.R(stat.lsl = LSL,
                                                          stat.target = target,
                                                          stat.usl = USL,
                                                          process.center.capability = med,
                                                          process.center.performance = mean.d,
                                                          process.variability = s^2,
                                                          process.n.upper = obs.above.spec,
                                                          process.n.lower = obs.below.spec,
                                                          process.n = totaln,
                                                          natural.tolerance = nat.tol.est,
                                                          p.lower = l.out,
                                                          p.upper = u.out)

ro(formattable(abc), 4)

abc[1:4]
# spec limit
round((2 * abs(med - 7) / nat.tol.est), 4)
# Try: 0.2052 WRONG

# Question 10 - 14
# 10: 
# Wrong 1.5055 Cp
# 11: 
# Wrong 0.8981 Cpk
# 12: 
# Wrong 1.2795 Cpm
# 13: No
# Wrong Yes?
# 14:
# Wrong 0.3527, 0
(ppm.exp = 3527 / 1000000)
(ppm.exp.pct = ppm.exp * 100)

# TRY Lecture 2 Exponential Stuff --> Do the manual equations, see if that changes anything


# Question 15

# Question 16

# Question 17 

# Question 18

# Question 19

# Question 20

# Question 21