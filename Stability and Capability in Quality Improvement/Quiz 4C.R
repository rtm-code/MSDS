# Quiz 4C
# Gamma problems
# Separating to make it easier to get help at office hours

require(lolcat)
require(fitdistrplus)
require(SuppDists)
require(formattable)
require(devtools)

ro<-round.object
nqtr<-function(x,d){noquote(t(round.object(x, d)))}
options(scipen=999)

data = Furnace2$RZT
data

# Notes for future me: Use the gamma README code to get started
# This sets up the correct natural tolerance and prevents the domino of all wrong
# answers
# Use l.out/u.out to calculate the parts per million that are out of spec
# The chart does not always provide correct guidance 

# Get parameters for gamma fit for the individuals 
#data<-Furnace2$RZT  

# Get starting parameters for gamma distribution using moment estimation 
start.gamma<-mmedist(data = data, distr = "gamma") 
start.gamma$estimate  

# Create a named list for starting parameters 
start<-as.list(start.gamma$estimate)  
fit.gamma<-fitdist(data, distr = "gamma", start = start)
fit.gamma
# View(data)

# Question 15
# State of control? Yes CORRECT

# Question 16
# Natural Tolerance value?
(fit.gamma.4c<-fitdist(data, "gamma"))
(shape.g.4c<-fit.gamma$estimate[1])
(rate.g.4c<-fit.gamma$estimate[2])

p<-0.00135
lower.tail = F
f.gamma<-function(p,lower.tail) 
{
  qgamma(p = p, shape = fit.gamma$estimate[1], rate = fit.gamma$estimate[2], lower.tail = lower.tail)
}
ro(natural.tolerance(f.gamma), 4) # 0.1828 (correct)
# on quiz: 0.1829

nat.tol.gamma = natural.tolerance(f.gamma)$natural.tolerance
nat.tol.gamma

LSL.gamma       <- 1.230
Target.gamma    <- 1.285
USL.gamma       <- 1.340
l.out.gamma     <- pgamma(q = LSL.gamma, shape = shape.g.4c, rate = rate.g.4c, lower.tail = T)
u.out.gamma     <- pgamma(q = USL.gamma, shape = shape.g.4c, rate = rate.g.4c, lower.tail = F)
total.out.gamma <- l.out.gamma + u.out.gamma
median.gamma    <- median(data)
mean.gamma      <- mean(data)
nt_est.gamma    <- nat.tol.gamma
s.gamma         <- sd(data)
obs.above.spec.gamma <- sum(data > USL.gamma)
obs.below.spec.gamma <- sum(data < LSL.gamma)
totaln.gamma         <- length(data)


# Capability and Performance Indices --------------------------------------
cap.gamma<-spc.capability.summary.ungrouped.nonnormal.simple.R(stat.lsl = LSL.gamma
                                                               ,stat.target = Target.gamma
                                                               ,stat.usl = USL.gamma
                                                               ,process.center.capability = median.gamma
                                                               ,process.center.performance = mean.gamma
                                                               ,process.variability = s.gamma^2
                                                               ,process.n.upper = obs.above.spec.gamma
                                                               ,process.n.lower = obs.below.spec.gamma
                                                               ,process.n       = totaln.gamma
                                                               ,natural.tolerance = nt_est.gamma
                                                               ,p.lower           = l.out.gamma
                                                               ,p.upper           = u.out.gamma)
ro(formattable(cap.gamma),4)
# Questions 17-19: see table
# cp = 0.6019
# cpk = 0.6183
# cpm = 0.5967
 
# Question 20: Capable? No

# Question 21: % out of spec

# cap.gamma$value

i = 17391 + 60870


i
i.per.mill = i / 1000000
i.per.mill
(i.ppm = i.per.mill * 100)

total.out <- l.out.gamma + u.out.gamma
total.pct <- total.out * 100 
round(total.pct, 4) # 7.1069


(cp.g = (USL.gamma - LSL.gamma) / (nat.tol.gamma))
