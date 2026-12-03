# Final Exam Part 1

require(lolcat)
require(dplyr)
require(flextable)

ro<-round.object
nqtr<-function(x,d){noquote(t(round.object(x, d)))}
options(scipen=999, digits = 10)
# The Superflex Company produces a diversified line of stamped metal products for the automotive industry. 
# One of the most significant attributes of the current operation is the extensive tool room facilities associated 
# with the firm. Currently, 80% of the company’s mold and die build work is conducted in this shop; 
# as well as 100% of the company’s tooling maintenance. 

# Recently, Superflex invested in a new Depth Gauge for the tool room. 
# Two of the tool room hourly team members participated in a short-term gauge study to assess the gauge. 
# 25 components of a type generally fabricated on a day-to-day basis were randomly selected for the study. 
# Following the standard methodology for a Short Term MSA for gauging, the two team members have generated the data, 
# which have been stored for you in a file labeled ContinuousMSA.dat.

# The team has asked for your assistance in the correct and appropriate analysis of these data. 
# The operators fabricate parts with an upper specification limit of 15 and a lower specification limit of 13.5.

USL = 15
LSL = 13.5

# Short Term MSA
str(Superflex)

superflex = Superflex
superflex$Part = factor(superflex$Part)
superflex$Operator = factor(superflex$Operator, labels = c("Operator 1", "Operator 2"))
superflex$Repetition = factor(superflex$Repetition)

str(superflex)

flex.norm = ro(summary.continuous(fx = Value ~ Part * Operator, data = superflex))
flex.norm
flex.norm = flex.norm[-c(4, 5, 6)]
flex.norm

flex.norm %>%
  flextable %>%
  add_header_lines(values = "Norm Test by Part/Op") %>%
  color(~adtest.p < 0.05, ~adtest.p, color = "red") %>%
  theme_box()


# Control for each operator
# 2 operators

operator1 = superflex[which(superflex$Operator == "Operator 1"),]
operator1
operator1 = operator1[order(operator1$Part), ]

operator2 = superflex[which(superflex$Operator == "Operator 2"),]
operator2
operator2 = operator2[order(operator2$Part), ]

op1.flex = spc.chart.variables.mean.and.meanrange(data = operator1$Value,
                                                  sample = as.numeric(operator1$Part),
                                                  combine.charts = "separate",
                                                  chart1.display = F,
                                                  chart2.display = F)
op1.flex

op1.flex$chart1.is.control.violation # in control

op2.flex = spc.chart.variables.mean.and.meanrange(data = operator2$Value,
                                                  sample = as.numeric(operator2$Part),
                                                  combine.charts = "separate",
                                                  chart1.display = F,
                                                  chart2.display = F
                                                  )
op2.flex$chart1.is.control.violation # in control

op1.flex$chart2.is.control.violation
op2.flex$chart2.is.control.violation

operator1.mean = aggregate(
  x = operator1$Value,
  by = list(operator1$Part),
  FUN = mean
); operator1.mean

operator1.sd = aggregate(
  x = operator1$Value,
  by = list(operator1$Part),
  FUN = sd
); operator1.sd

operator1.data = cbind(operator1.mean$x, operator1.sd$x)
operator1.data = as.data.frame(operator1.data)
names(operator1.data) = c("Mean", "Standard Deviation")
operator1.data

pearson.operator1 = round(cor(x = operator1.data$Mean, y = operator1.data$`Standard Deviation`), 4)
pearson.operator1

# P value
ro(cor.pearson.r.onesample(x = operator1.data$Mean, y = operator1.data$`Standard Deviation`), 4)

# Correlation + P Value, Operator 2

operator2.mean = aggregate(
  x = operator2$Value,
  by = list(operator2$Part),
  FUN = mean
); operator2.mean

operator2.sd = aggregate(
  x = operator2$Value,
  by = list(operator2$Part),
  FUN = sd
); operator2.sd

operator2.data = cbind(operator2.mean$x, operator2.sd$x)
operator2.data = as.data.frame(operator2.data)
names(operator2.data) = c("Mean", "Standard Deviation")
operator2.data

pearson.operator2 = round(cor(x = operator2.data$Mean, y = operator2.data$`Standard Deviation`), 4)
pearson.operator2

# P value
ro(cor.pearson.r.onesample(x = operator2.data$Mean, y = operator2.data$`Standard Deviation`), 4)

# Do an ANOVA
flex.out = ro(
  msa.continuous.repeatability.reproducibility(
    measurement = superflex$Value,
    part = superflex$Part,
    appraiser = superflex$Operator,
    stat.lsl = LSL,
    stat.usl = USL
  ), 5
)
# flex.out

# PICK UP FROM LINE 239 on reference
flex.out$summary.aov.full
(anova.flex.out = data.frame(flex.out$summary.aov.full[[1]]))

anova.flex.out$Source = rownames(anova.flex.out)
anova.flex.out = anova.flex.out[c(6, 1, 2, 3, 4, 5)]
anova.flex.out

# ANOVA Source Table
anova.flex.out %>%
  flextable() %>%
  add_header_lines(values = "ANOVA Source Table") %>%
  colformat_double(j = c('Sum.Sq', 'Mean.Sq', 'F.value', 'Pr..F.'), digits = 4, na_str = '') %>%
  theme_box()

# Want < 0.05 --> None of these are significant

# components of variance
comp.flex.out = data.frame(flex.out$ev.full)
comp.flex.out = comp.flex.out[1:2]

comp.flex.out$Source = rownames(comp.flex.out)
comp.flex.out = comp.flex.out[c(3, 1, 2)]

comp.flex.out %>%
  flextable() %>%
  add_header_lines(values = "Components of Variance") %>%
  colformat_double(j = c('Component'), digits = 4) %>%
  theme_box()


# Study Variation

study.flex.out = data.frame(flex.out$ev.full)
study.var.flex.out = study.flex.out[3:6]

study.var.flex.out$Source = rownames(study.var.flex.out)
study.var.flex.out = study.var.flex.out[c(5, 1, 2, 3, 4)]

study.var.flex.out %>%
  flextable() %>%
  add_header_lines(values = "Study Variability") %>%
  colformat_double(j = c('StdDev', 'StudyVar'), digits = 4) %>%
  theme_box()

# (6 * 12.14) / (USL - LSL)
(8 * 156.45) / (USL - LSL)


flex.out$ev.reduced.number.distinct.categories
flex.out$ev.full.number.distinct.categories

# Plots per operator
boxplot(Value ~ Operator,
        data = superflex,
        col = "red",
        main = "Value by Op")

# Part Operator Interaction

plot(op1.flex$parameter.means,
     type = "o",
     pch = 19,
     col = "red",
     xlab = "Part",
     ylab = "Value",
     main = "Part - Operator Interaction",
     ylim = c(min(op1.flex$parameter.means, op2.flex$parameter.means),
              max(op1.flex$parameter.means, op2.flex$parameter.means))
     )
lines(
  op2.flex$parameter.means,
  type = "o",
  pch = 19,
  col = "blue",
  lty = 2
)

