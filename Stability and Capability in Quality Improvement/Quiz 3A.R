# Quiz 3A
# Gamma dist fun stuff

install.packages("fitdistrplus")
require(fitdistrplus)
require(lolcat)
install.packages("SuppDists")
require(SuppDists)

# Copying in the given info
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

# Cut out the Johnson nonsense
# Stay with gamma
# compute Move Range
# then fit data (to gamma)
# Use MR Fit parameters to get nat tol + U/Lnpl

fit.gamma

(shape = fit.gamma$estimate[1])
# shape
(rate = fit.gamma$estimate[2])
# Seems unnecessary at the moment
#fit.gam.gof = gofstat(fit.gamma, fitnames = "gamma")
#fit.gam.gof

p = 0.00135
lower.tail = FALSE
f = function(p, lower.tail)
{qgamma(p, shape = shape, rate = rate, lower.tail = lower.tail)
  }

nt.gamma = natural.tolerance(f)
nt.gamma



# fit.exp, fitnames = "Exponential"
# These are wrong: 1763.767, 1371.607
# For shape + parameter, trying: 1782.207 / 1385.945

# 16, 17
# Find Upper + Lower Nat Process Limit for INDIVIDUAL
# Try: 1.1965, 1.3792
LNPL.gam = nt.gamma$lower.limit
UNPL.gam = nt.gamma$upper.limit

round(LNPL.gam, 4)
round(UNPL.gam, 4)

hist.grouped(data
             ,stat.lsl = LNPL.gamma
             ,stat.lsl.label = "LNPL"
             ,stat.usl = UNPL.gamma
             ,stat.usl.label = "UNPL"
             ,xlim = c(0,8)
             ,anchor.value = 0
             ,main = "Gamma Distribution"
             ,freq = F)

# 18, 19
# Value for Shape/Rate of Moving Range Values (respect to gamma fit)

# Moving ranges
mr.ms<-abs(diff(data))
mr.ms

start.mr <- mmedist(data = mr.ms, distr = "gamma")
start.mr <- as.list(start.mr$estimate)

question.mark = fitdist(data = mr.ms, distr = "gamma", start = start.mr)
question.mark

# Added: start = start.mr

round(question.mark$estimate, 4)

# CORRECT

round(question.mark$estimate, 4)
######################################################

data2<-abs(diff(Furnace2$RZT))
fit.gamma.mr.1<-fitdist(data2, distr = "gamma")
fit.gamma.mr.1$estimate

round(fit.gamma.mr.1$estimate, 4)

# 20, 21
# Upper/Lower Natural Process Limit for Moving range values

# Finding Nat Tol --> Upper/Lower Natural Process Limits
p = 0.00135
lower.tail = FALSE
f1 = function(p, lower.tail)
{qgamma(p, shape = question.mark$estimate[1], rate = question.mark$estimate[2], lower.tail = lower.tail)
}

mr.nt.gamma = natural.tolerance(f1)
mr.nt.gamma

# These are correct
round(mr.nt.gamma$lower.limit, 4)
round(mr.nt.gamma$upper.limit, 4)

# question.mark$estimate[1]



















