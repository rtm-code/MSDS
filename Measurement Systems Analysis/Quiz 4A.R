# Quiz 4 Short Term Measurement Systems Analysis

require(lolcat)
require(dplyr)
require(flextable)
require(vctrs)


ro<-round.object


# Question 1
# How many part/operator combos failed the Anderson-Darling test for normality?
# 2 CORRECT

cst = Continuous.ST.R

str(cst)

# Factorize
cst$Part = factor(st$Part)
cst$Operator = factor(st$Operator)

cst = cst[cst$Part != 7, ]
#str(cst)

# cst<-cst[which(cst$Part!=7),]
View(cst)

cst

norm = summary.continuous(fx = Value ~ Part * Operator, data = cst)
norm = norm[-c(4, 5, 6)]

norm %>% 
  flextable %>%
  add_header_lines(values = "Normality Test by Part / Operator") %>%
  color(~adtest.p < 0.05, ~adtest.p, color = "red") %>%
  color(~swtest.p < 0.05, ~swtest.p, color = "red") %>%
  theme_box()

# p-value < 0.05, reject --> Not Normal
# norm[norm$adtest.p < 0.05,]

# Question 2
# Is Range Chart in control? --> NO CORRECT

op1 = cst[which(cst$Operator == "Op 1"),]
op1 = op1[order(op1$Part), ]

op1

op2 = cst[which(cst$Operator == "Op 2"),]
op2 = op2[order(op2$Part), ]

op1.chart = spc.chart.variables.mean.and.meanrange(data = op1$Value,
                                                   sample = as.numeric(op1$Part),
                                                   combine.charts = "separate",
                                                   chart1.display = F,
                                                   chart2.display = F)

op2.chart = spc.chart.variables.mean.and.meanrange(data = op2$Value,
                                                   sample = as.numeric(op2$Part),
                                                   combine.charts = "separate",
                                                   chart1.display = F,
                                                   chart2.display = F)

means = c(op1.chart$parameter.means, op2.chart$parameter.means)
ranges = c(op1.chart$parameter.ranges, op2.chart$parameter.ranges)

# op1.chart

# op2.chart
spc.abc<-spc.chart.variables.mean.and.meanrange.simple(
  means = means,
  ranges = ranges,
  sample.size = 5,
  combine.charts = "separate",
  x = c(1:24, 1:24),
  chart1.main = "Mean Chart by Operator",
  chart1.xlab = "Part",
  chart2.main = "R Chart by Operator",
  chart2.xlab = "Part",
  chart1.line.col = "white",
  chart2.line.col = "white",
  chart1.after.plot = function() {
    abline(v = c(25.5, 50.5)
           , lty = "longdash")
    
    mtext("Operator 1", side = 3
          , at = 3)
    mtext("Operator 2", side = 3
          , at = 30)
  }
  ,
  chart2.after.plot = function() {
    abline(v = c(25.5, 50.5)
           , lty = "longdash")
    mtext("Operator 1", side = 3
          , at = 3)
    mtext("Operator 2", side = 3
          , at = 30)
  }
)





# Question 3
# Is there any part that should be investigated?
# 7 is correct

# Question 4: Yes (CORRECT)

op1

list(op1$Part)

op1.mean <- aggregate(
  x = op1$Value,
  by = list(op1$Part),
  FUN = mean);op1.mean

op1.sd <- aggregate(
  x = op1$Value,
  by = list(op1$Part),
  FUN = sd);op1.sd

op1.data<-cbind(op1.mean$x, op1.sd$x)
op1.data<-as.data.frame(op1.data)
names(op1.data)<-c("Mean", "Std_Dev")
op1.data

# Pearson Product Moment Correlation Coefficient
(r.op1 <- round(cor(x = op1.data$Mean
                    , y = op1.data$Std_Dev), 3))
# Question 5
# cor coeff = -0.157 CORRECT

# Scatterplot of Mean vs Standard deviation
plot(
  x = op1.data$Mean,
  y = op1.data$Std_Dev,
  pch = 19,
  xlab = "Mean",
  ylab = "Standard Deviation",
  main = "Correlation of Mean and Std. Dev.")
abline(lm(Std_Dev ~ Mean, data = op1.data), col = "blue")
mtext(bquote(paste("r =", .(r.op1), side = 3)))

# Test to see if r is different from zero
cor.pearson.r.onesample(x = op1.data$Mean
                        ,y = op1.data$Std_Dev)

# Question 6: P-value: 0.4647 CORRECT

# p-value R value not different from 0 --> R value == 0
# No relation between part size and magnitude and measurement error


op2.mean <- aggregate(
  x = op2$Value,
  by = list(op2$Part),
  FUN = mean);op2.mean

op2.sd <- aggregate(
  x = op2$Value,
  by = list(op2$Part),
  FUN = sd);op2.sd

op2.data<-cbind(op2.mean$x, op2.sd$x)
op2.data<-as.data.frame(op2.data)
names(op2.data)<-c("Mean", "Std_Dev")
op2.data

# Pearson Product Moment Correlation Coefficient
(r.op2<-round(cor(x = op2.data$Mean
                  ,y = op2.data$Std_Dev),3))

# Question 7
# 0.225 CORRECT


# Scatterplot of Mean vs Standard deviation
plot(
  x = op2.data$Mean,
  y = op2.data$Std_Dev,
  pch = 19,
  xlab = "Mean",
  ylab = "Standard Deviation",
  main = "Correlation of Mean and Std. Dev.")
abline(lm(Std_Dev ~ Mean, data = op2.data), col = "blue")
mtext(bquote(paste("r =", .(r.op2), side = 3)))

# See if r is significantly different than zero
cor.pearson.r.onesample(x = op2.data$Mean
                        ,y = op2.data$Std_Dev)
# pvalue sameish as above --> R value == 0 effectively
# Question 8
# p-value = 0.2907 CORRECT

# So far, seems like Question 3 is NA, none of the parts are egregiously wrong

cst.out = ro(
  msa.continuous.repeatability.reproducibility(
    measurement = cst$Value,
    part = cst$Part,
    appraiser = cst$Operator,
    stat.lsl = 25 - 3.5,
    stat.usl = 25 + 3.5
  ), 5
)

# cst.out

(anova.cst.out = data.frame(cst.out$summary.aov.full[[1]]))

anova.cst.out$Source = rownames(anova.cst.out)
anova.cst.out = anova.cst.out[c(5, 1, 2, 3, 4)]

anova.cst.out

# Question 9: CORRECT
# Part, Appraiser Significant CORRECT
# Part:Appraiser NOT significant; cannot be "None of above"

anova.cst.out %>%
  flextable() %>%
  add_header_lines(values = "ANOVA Source Table") %>%
  colformat_double(j=c('Sum.Sq','Mean.Sq', 'F.value', 'Pr..F.'), digits=4, na_str = '') %>%
  theme_box()

comp.cst.var = data.frame(cst.out$ev.full)
comp.var.cst.out = comp.cst.var[1:2]

comp.var.cst.out$Source<-rownames(comp.var.cst.out)
comp.var.cst.out<-comp.var.cst.out[c(3,1,2)]

comp.var.cst.out %>%
  flextable() %>%
  add_header_lines(values = "Components of Variance") %>%
  colformat_double(j=c('Component'), digits=4) %>%
  theme_box

# Question 10: Largest Variance Component
# Try: part to part
# Use eyeballs next time
# It is blindingly large 
#  Reproducibility, None of Above WRONG

# Question 11: Smallest Variance Component: CORRECT
# Repeatability (if not: try None of Above [would be Part:Appraiser]) CORRECT

# Question 12
# Reproducibility CORRECT

# Question 13: Total Pct_Cont for Total Gage R&R: 0.35 CORRECT

# Question 14: 
# Guess: Demonstrates acceptability CORRECT

study.cst.var<-data.frame(cst.out$ev.full)
study.cst.var

study.var.cst.out<-study.cst.var[3:6]

study.var.cst.out$Source<-rownames(study.var.cst.out)
study.var.cst.out<-study.var.cst.out[c(5,1,2,3,4)]

study.var.cst.out %>%
  flextable() %>%
  add_header_lines(values = "Study Variability") %>%
  colformat_double(j=c('StdDev','StudyVar'), digits=4) %>%
  theme_box

cst.out$ev.reduced.number.distinct.categories
# 23

cst.out$ev.reduced.discrimination.ratio
# 23.99069


# Question 15
# Pct Tolerance: 16.83
# used wrong chart

# Question 16
# Guess: Acceptability WRONG
# Try: May be acceptable...

# Question 17
# Distinct categories: 23 CORRECT

# Question 18
# Guess: acceptability CORRECT

# Question 19
# Operator 1 had higher means CORRECT

op1.chart # 25.13417 mean
op2.chart$chart1.center.line # 24.91794

# Question 20
# lowest mean value part: 24 CORRECT

bp.compvar<-comp.var.cst.out[c(1:3,6),]

barplot(height = bp.compvar$Pct_Cont
        , names.arg = c("GR&R", "Repeat", "Reprod","Part")
        , main = "Components of Variation"
        , ylab = "Percent Contribution"
        , col = "light blue")

abline(h=0)
abline(h=9, lty=2)

boxplot(Value ~ Operator,
        data = cst,
        col = "red",
        main = "Value by Operator")

boxplot(Value ~ Part,
        data = cst,
        col = "goldenrod",
        main = "Value by Part")


# Question 21: operator-part crossover lines
# mostly parallel but crossover WRONG
# Try: parallel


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



