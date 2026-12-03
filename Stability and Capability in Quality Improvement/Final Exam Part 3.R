require(lolcat)
require(formattable)
ro<-round.object
nqtr<-function(x,d){noquote(t(round.object(x, d)))}
options(scipen=999)

# defective rate should be <= 3.5%

summary.continuous(Voltage$Number_Defective)
# appears normal

shapiro.wilk.normality.test(Voltage$Number_Defective)

shapiro.wilk.exponentiality.test(Voltage$Number_Defective)
# NOT Exponential

# Should be binomial
# Things are either defective or passed

Voltage$prop = Voltage$Number_Defective / Voltage$Sample_Size

chart = spc.chart.attributes.proportion.p.binomialdistribution.simple(proportions = Voltage$prop,
                                                                      sample.size = Voltage$Sample_Size)
round(chart$chart1.center.line, 4)

chart

qwer = unique(chart$chart1.center.line)

# Convert to Z Score
(Z<-qnorm(p = qwer, lower.tail = F))

# Convert Z to Cpk_eq
(Cpk.eq<-Z/3)
round(Cpk.eq, 4)
