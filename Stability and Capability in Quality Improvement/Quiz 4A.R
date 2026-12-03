# Quiz 4A
require(lolcat)
require(formattable)

USL.4a = 7
LSL.4a = NA
tgt.4a = 0

# nominal = target

#ShearedSheet = read.delim("ShearedSheet.dat")
ShearedSheet
nat.tol.4b = natural.tolerance.exp(x = ShearedSheet$Width_Deviation)
nat.tol.4b


#nat.tol.4a = natural.tolerance.exp.low(x = ShearedSheet$Width_Deviation, low = min(ShearedSheet$Width_Deviation))
#nat.tol.4a
cp = 2 * abs(median(ShearedSheet$Width_Deviation) - USL.4a) / nat.tol.4b$natural.tolerance
cp

round(cp, 4)
# Need office hours for this
# Following equation OR coding sample does not yield correct results, rounding agnostic
# Seems like a set up going wrong?


# Questions 10-14: Use the nat.tol.exp "normal" rather than .low()

l.out.4b = pexp.low(q = LSL.4a, low = min(ShearedSheet$Width_Deviation), mean = mean(ShearedSheet$Width_Deviation), lower.tail = T)
u.out.4b = pexp.low(q = USL.4a, low = min(ShearedSheet$Width_Deviation), mean = mean(ShearedSheet$Width_Deviation), lower.tail = F)
l.out.4b
u.out.4b

tot.4b = l.out.4b + u.out.4b
tot.4b

median.4b = median(ShearedSheet$Width_Deviation)
mean.4b = mean(ShearedSheet$Width_Deviation)
nat.tol.4b$natural.tolerance
stddev = sd(ShearedSheet$Width_Deviation)
obs.above.spec = sum(ShearedSheet$Width_Deviation > USL.4a)
obs.below.spec = sum(ShearedSheet$Width_Deviation < LSL.4a)
totaln = length(ShearedSheet$Width_Deviation)
totaln
#obs.above.spec

cap.exp = spc.capability.summary.ungrouped.nonnormal.simple.R(stat.lsl = LSL.4a,
                                                              stat.target = tgt.4a,
                                                              stat.usl = USL.4a,
                                                              process.center.capability = median.4b,
                                                              process.center.performance = mean.4b,
                                                              process.variability = stddev^2,
                                                              process.n.upper = obs.above.spec,
                                                              process.n.lower = obs.below.spec,
                                                              process.n = totaln,
                                                              natural.tolerance = nat.tol.4b$natural.tolerance,
                                                              p.lower = l.out.4b,
                                                              p.upper = u.out.4b
)

ro(formattable(cap.exp), 4)




# u.out.4b

zu = qnorm(u.out.4b, lower.tail = F)
zu
cpk = zu / 3
cpk

#u.out.4b = pexp.low(q = USL.4a, low = min(ShearedSheet$Width_Deviation), mean = mean(ShearedSheet$Width_Deviation), lower.tail = F)

#pexp.low()
# u.out.4b

u.out.4b = pexp(q = USL.4a, rate = 1/mean(ShearedSheet$Width_Deviation), lower.tail = F)
u.out.4b

zu = qnorm(u.out.4b, lower.tail = F)

cpk = zu / 3
cpk
round(cpk, 4)# 0.894 (correct)


zu = qnorm(u.out.4b, lower.tail = F)

cpk = zu / 3
cpk
round(cpk, 4) # 1.199 with pexp not low

# PPM calcs
# 0.0035 * 100
# 0, 0.0035 (%), 3.527%, 

u.out.4b = pexp(q = USL.4a, rate = 1/mean(ShearedSheet2$Width_Deviation), lower.tail = F)
total.pct = u.out.4b * 100
round(total.pct, 4) # 0.3661 CORRECT
