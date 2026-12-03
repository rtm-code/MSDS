# Quiz 3
install.packages("fitdistrplus")
require(fitdistrplus)
require(lolcat)
install.packages("SuppDists")
require(SuppDists)

# OFFICE HOURS
# Question 4, 5
# Questions 16 - 21

# Question 1
# ASSUME: data can be transformed with lognormal transformation
# 2 * abs(min) + log(etc...)

# Question 2, 3: Upper/Lower Natural Process Limit on transformed data
BagWeightsDev$Transformed = (2 * abs(min(BagWeightsDev$Deviation))) + BagWeightsDev$Deviation
BagWeightsDev$LogTransformed = log(BagWeightsDev$Transformed)
shift = 2 * abs(min(BagWeightsDev$Deviation))
# Upper = 3 * sigma
# Lower = -3 * sigma

nat.tol = natural.tolerance.normal(x = BagWeightsDev$LogTransformed)
nat.tol

# Unrounding
#lnpl.ln.unround = nat.tol$lower.limit
#unpl.ln.unround = nat.tol$upper.limit

#lnpl.ln.unround # 1.443423
#unpl.ln.unround # 2.740509

#lnpl.abc = exp(lnpl.ln.unround)
#lnpl.abc # 4.235169
round(4.235169, 4)
round(15.49486, 4)
#unpl.abc = exp(unpl.ln.unround)
#unpl.abc # 15.49486

lnpl.ln = round(nat.tol$lower.limit, 4)
unpl.ln = round(nat.tol$upper.limit, 4)

lnpl.ln
unpl.ln

# Question 4, 5: Upper/Lower Natural Process Limit of Original Values
# -6.1848, 5.0749 --> CORRECT
# Untransform the data

lnpl = exp(nat.tol$lower.limit) - shift
unpl = exp(nat.tol$upper.limit) - shift

round(lnpl, 4)
round(unpl, 4)

orig.nat.tol = unpl - lnpl
orig.nat.tol

# Question 6: Yes

# Question 7: Tests for Shape
# n > 25
# Moment tests, Shapiro Wilk Exponentiality (n < 100),
# Wrong: Epps Pulley
# Unsure about the Epps Pulley answer

summary.continuous(Store.Greeting$Time, stat.min = T)
shapiro.wilk.exponentiality.test(x = Store.Greeting$Time)

# Question 8, 9 Upper/Lower Nat Process Limits for INDIVIDUAL values

# use .exp.low(), minimum != 0
# If answers wrong: use minimum = 0
nat.tol.exp = natural.tolerance.exp.low(x = Store.Greeting$Time, low = 0)
unpl.exp = round(nat.tol.exp$upper.limit, 4)
lnpl.exp = round(nat.tol.exp$lower.limit, 4)

unpl.exp
lnpl.exp

# Question 10: Mean (average) from Monte Carlo sim
set.seed(100)
round(mean(Store.Greeting$Time), 4)

# Question 11, 12: Upper/Lower Natural Process Limit for MOVING RANGE values, 5 decimals
mc = rexp.low(n = 100000, low = 0, mean = mean(Store.Greeting$Time))



mr.exp.low = c(abs(diff(mc)))
# mr.exp.low

summary.continuous(mr.exp.low, stat.min = T)

hist.grouped(mr.exp.low, jmain = "Hist of Move Range")

# shapetest.exp.epps.pulley.1986(mr.exp.low)

nte.rexp = natural.tolerance.exp(x = mr.exp.low)

mc.lnpl = nte.rexp$lower.limit
mc.unpl = nte.rexp$upper.limit

round(mc.lnpl, 5)
round(mc.unpl, 4)

# Question 13 --> Yes

# From the README page
# Get parameters for gamma fit for the individuals
data<-Furnace2$RZT

# Get starting parameters for gamma distribution using moment estimation
start.gamma<-mmedist(data = data, distr = "gamma")
start.gamma$estimate

# Create a named list for starting parameters
start<-as.list(start.gamma$estimate)
fit.gamma<-fitdist(data, distr = "gamma", start = start)
#######################################################

# Question 14, 15: Shape parameter? Rate parameter?
# Purely running given code from README
# These are wrong: 1763.767, 1371.607
# Try: fit.gamma
#start$shape
#start$rate
fit.gamma


# Question 16, 17: Upper/Lower Natural Process Limit
fit.gamma
start

# Cut out the Johnson nonsense
# Stay with gamma
# compute Move Range
# then fit data (to gamma)
# Use MR Fit parameters to get nat tol + U/Lnpl



parms = JohnsonFit(t = data)
parms

(fit.john = fitdist(
  data = data, 
  distr = "john", 
  start = list(gamma = parms$gamma, 
               delta = parms$delta, 
               xi = parms$xi, 
               lambda = parms$lambda 
  )
  ,method="qme"
  ,probs = c(0.25, 0.5, 0.75, 0.99)
))

p = 0.00135
lower.tail = FALSE

f = function(p, lower.tail)
{qJohnson(p = p, parms = parms, lower.tail = lower.tail)
} 
(nt.john<-natural.tolerance(f))
(LNPL.john<-nt.john$lower.limit)
(UNPL.john<-nt.john$upper.limit)

round(LNPL.john, 4)
round(UNPL.john, 4)


# Question 18: shape param for moving range
# Question 19: rate param for moving range

(fit.g<-fitdist(data = data, distr = "gamma"))
(shape<-fit.g$estimate[1])
(rate<-fit.g$estimate[2])

# Question 20, 21: UNPL, LNPL for gamma moving range
# Get natural tolerance of Gamma distribution
p<-.00135 
lower.tail<-FALSE 
f<-function(p,lower.tail) 
{qgamma(p, shape = shape, rate = rate, lower.tail = lower.tail)
} 
(nt.gamma<-natural.tolerance(f))
(LNPL.gamma<-nt.gamma$lower.limit)
(UNPL.gamma<-nt.gamma$upper.limit)

round(LNPL.gamma, 4)
round(UNPL.gamma, 4)

# Question 21 --> Yes


