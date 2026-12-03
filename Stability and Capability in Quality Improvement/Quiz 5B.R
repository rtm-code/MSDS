# Quiz 5B
require(lolcat)
require(formattable)
ro<-round.object
nqtr<-function(x,d){noquote(t(round.object(x, d)))}
options(scipen=999)

# Question 11
# Poisson test p-value for errors in period 1
# 0.1596 CORRECT
poisson.dist.test(errors$defects[errors$period == 1])

# Question 12
# Defect rate --> calculate center line?

spc.errors = spc.chart.attributes.counts.c.poissondistribution.simple(counts = errors$defects[errors$period == 1],
                                                                      chart1.point.cex = 1.3,
                                                                      chart1.line.lwd = 2,
                                                                      chart1.main = "HONHONHON")

spc.errors

unique(spc.errors$chart1.center.line)


# Question 13
# Yes

# Question 14
# Poisson test p-value for errors in period 2
# 0.9557 CORRECT
poisson.dist.test(errors$defects[errors$period == 2])

# Question 15
spc.errors.2 = spc.chart.attributes.counts.c.poissondistribution.simple(counts = errors$defects[errors$period == 2],
                                                                        chart1.point.cex = 1.3,
                                                                        chart1.line.lwd = 2,
                                                                        chart1.main = "HONHONHON 2")

spc.errors.2

unique(spc.errors.2$chart1.center.line)

# Question 18
round(ppois(q = 11, lambda = 7.92, lower.tail = F), 4)

ro(table.dist.poisson(lambda = 7.92), 6)
# 0.1763 * 100 = 17.63
