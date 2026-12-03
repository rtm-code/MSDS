# Quiz 3: Measurement Systems Analysis
require(lolcat)
require(EMSaov)

# Question 1: Potential CORRECT
# Question 2: Bias CORRECT
# Question 3: Reproducibility CORRECT
# Question 4: Resolution CORRECT
# Question 5: Repeatability CORRECT

# Potential Study Analysis

# A gauge repeatability and reproducibility study for a new height gauge was performed
# at the vendor location prior to shipment. Data was generated for 2 appraisers, each measuring 10 parts, 2 times. 
# The results are located in the file height.dat The part specification tolerance range is 480 to 495.

# Question 6: Degrees of Freedom for the FACTOR PART
#  CORRECT
# 10 parts, 2 times --> b - 1 = 9

# Question 7: Degrees of Freedom for Appraiser CORRECT
# 2 appraisers, a - 1 = 1

# Question 8: Degrees of Freedom for Part : Appraiser CORRECT
# (a - 1) * (b - 1) = 9 * 1 = 9

# Question 9: statistically significant in ANOVA CORRECT
# Part, Appraiser were significant

str(height)
# Make columns factor, make value int?
height$Part = factor(height$Part)
height$Repetition = factor(height$Part)
height$Operator = factor(height$Operator,
                         labels = c("Operator 1", "Operator 2"))


(height.out = msa.continuous.repeatability.reproducibility(measurement = height$Value,
                                                            part = height$Part,
                                                            appraiser = height$Operator,
                                                            stat.lsl = 480,
                                                            stat.usl = 495))
# Question 10: Guessing: MSW CORRECT
# Second guess: MSB
(anova.out<-data.frame(height.out$summary.aov.full[[1]]))
anova.out
comp.var = data.frame(height.out$ev.full)

(comp.var.out = comp.var[1:2])


# Question 11: Part to Part CORRECT
# Question 12: Repeatability  CORRECT
# WRONG None of the above (Part:Appraiser)
min(comp.var.out$Component)

# Question 13: Reproducibility CORRECT
# Question 14: 6.87 --> Total Gage R&R Pct_Cont CORRECT
# Question 15: Acceptable (middle of the road option) CORRECT
# Question 16: Percent Tol of Total Gage? CORRECT (29.92)
anova.result = EMSanova(formula = Value ~ Operator * Part, data = height, type = c("R", "R"))
anova.result

ooba = data.frame(height.out$ev.full)
ooba.ooba = comp.var[1:2]

ooba.ooba

study.var<-data.frame(height.out$ev.full)
(study.var.out<-study.var[3:6])
 comp.var

# Question 17: May be acceptable CORRECT
# P/T ratio is Pct_Tolerance Total Gage R&R --> 29.92
# Acceptable ranges: under 10 --> potential acceptability; 10 - 30% --> may be acceptable 
# > 30% --> needs improvement
# May be acceptable  CORRECT
# Question 18:  CORRECT
# Number of distinct categories? 5.2 --> 5 (second guess is 6) CORRECT
# sqrt(2) * (PV / GRR)
sqrt(2) * (96.51 / 26.20)
height.out$ev.reduced.number.distinct.categories
height.out$ev.reduced.discrimination.ratio
# Question 19: 5 --> may be acceptable CORRECT
# Question 20: Operator 2 CORRECT
# Question 21: Part 7  CORRECT
# NOT Part 5
# Question 22: mostly parallel
# WRONG Mostly parallel, little crossover
# Question 23: Reproducibility CORRECT
# WRONG Repeatability (50/50 guessing)


Op1<-height[which(height$Operator=="Operator 1"),]
Op1<-Op1[order(Op1$Part),]

Op2<-height[which(height$Operator=="Operator 2"),]
Op2<-Op2[order(Op2$Part),]

# Extract data
op1.chart <- spc.chart.variables.mean.and.meanrange(
  data = Op1$Value,
  sample = as.numeric(Op1$Part),
  combine.charts = "separate",
  chart1.display = F,
  chart2.display = F)

op2.chart <- spc.chart.variables.mean.and.meanrange(
  data = Op2$Value,
  sample = as.numeric(Op2$Part),
  combine.charts = "separate",
  chart1.display = F,
  chart2.display = F)

op1.chart
op2.chart

op2.chart$chart1.center.line
op1.chart$chart1.center.line


means<-c(op1.chart$parameter.means
         ,op2.chart$parameter.means)

ranges<-c(op1.chart$parameter.ranges
          ,op2.chart$parameter.ranges)

means

boxplot(Value ~ Part,
        data = height,
        col = "goldenrod",
        main = "Value by Part")

plot(op1.chart$parameter.means,
     type = "o",
     pch = 19,
     col = "red",
     xlab = "Part",
     ylab = "Value"  ,
     main = "Part - Operator Interaction",
     ylim = c(min(op1.chart$parameter.means, op2.chart$parameter.means),
              max(op1.chart$parameter.means, op2.chart$parameter.means)
     )
)
lines(
  op2.chart$parameter.means,
  type = "o",
  pch = 19,
  col = "blue",
  lty = 2
)
legend("bottomright",inset = c(0, 1),
       xpd = TRUE,
       legend = c("Op 1", "Op 2"),
       col = c("red", "blue"),
       horiz = T,
       lty = 1:2,
       cex = 0.8,
       bty = "n"
)
