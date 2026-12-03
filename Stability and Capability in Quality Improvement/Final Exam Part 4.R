require(lolcat)
require(formattable)
ro<-round.object
nqtr<-function(x,d){noquote(t(round.object(x, d)))}
options(scipen=999)

# gauge change = before or after 12th sample
# Defects sums surface + connector
# shift is what shift it comes from

summary.continuous(disc$Defects)
shapiro.wilk.normality.test(disc$Defects)

spc.chart.variables.individual.and.movingrange.normal.simple()

mean(disc$Defects)

round(mean(disc$Defects[disc$Shift == 1]), 4)

round(mean(disc$Defects[disc$Shift == 2]), 4)

round(mean(disc$Surface_Defect), 4)

round(mean(disc$Surface_Defect[disc$Shift == 1]), 4)

round(mean(disc$Surface_Defect[disc$Shift == 2]), 4)

round(mean(disc$Connector_Defect), 4)

round(mean(disc$Connector_Defect[disc$Shift == 1]), 4)

round(mean(disc$Connector_Defect[disc$Shift == 2]), 4)

# after gauge change
overall.defects.avg = mean(disc$Defects[disc$Shift == 2])
overall.defects.avg


z = qnorm(p = overall.defects.avg, lower.tail = F)
