# Final Exam Part 1
require(lolcat)
require(formattable)
ro<-round.object
nqtr<-function(x,d){noquote(t(round.object(x, d)))}
options(scipen=999)


load.USL = 8

# No USL for Wait time
load = Load
wait = Wait

#poisson.dist.test(errors$defects[errors$period == 1])
poisson.dist.test(load$LT1)
poisson.dist.test(load$LT2)
poisson.dist.test(load$LT3)
poisson.dist.test(load$LT4)
poisson.dist.test(load$LT5)
poisson.dist.test(load$LT6)
poisson.dist.test(load$LT7)
poisson.dist.test(load$LT8)
poisson.dist.test(load$LT9)
poisson.dist.test(load$LT10)

spc.load = spc.chart.attributes.counts.c.poissondistribution.simple(counts = load$LT10,
                                                                      chart1.point.cex = 1.3,
                                                                      chart1.line.lwd = 2,
                                                                      chart1.main = "HONHONHON")




poisson.dist.test(wait$WT1)
poisson.dist.test(wait$WT2)
poisson.dist.test(wait$WT3)
poisson.dist.test(wait$WT4)
poisson.dist.test(wait$WT5)
poisson.dist.test(wait$WT6)
poisson.dist.test(wait$WT7)
poisson.dist.test(wait$WT8)
poisson.dist.test(wait$WT9)
poisson.dist.test(wait$WT10)

# probably poisson distributed