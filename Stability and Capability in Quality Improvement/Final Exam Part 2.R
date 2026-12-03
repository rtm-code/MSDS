require(lolcat)
require(formattable)
ro<-round.object
nqtr<-function(x,d){noquote(t(round.object(x, d)))}
options(scipen=999)

light = Light
LSL = 30
USL = 50
target = 40

poisson.dist.test(light$T_Index)
# p-value < 0.05 --> NOT poisson

shapiro.wilk.normality.test(light$T_Index)
nqtr(summary.continuous(light$T_Index), 5)
# Normal dist

# Figure out chart
q1 = spc.chart.variables.individual.and.movingrange.normal.simple(individuals = light$T_Index,
                                                                  stat.lsl = LSL,
                                                                  stat.target = target,
                                                                  stat.usl = USL)

ro(q1$capability)
 
(573773 / 1000000) * 100
q1

xb = 50.5896
zu = (USL - xb) / sd(light$T_Index)
zu
pnorm(zu, lower.tail = F)

zl = (LSL - xb) / sd(light$T_Index)
zl
pnorm(zl, lower.tail = T)
