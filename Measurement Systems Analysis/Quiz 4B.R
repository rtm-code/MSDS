# Quiz 4B
# Measurement Systems Analysis

require(lolcat)
require(dplyr)
require(flextable)
ro<-round.object
nqtr<-function(x,d){noquote(t(round.object(x, d)))}
options(scipen=999, digits = 10)
options(show.signif.stars=FALSE)   # Turn off * to indicate significance

# Renaming the data
clt = Continuous.LT.R

# make factor columns
str(clt)
# No operator influence, only need to factorize Part

clt$Part = factor(clt$Part)

# Normality check
norm = ro(summary.continuous(fx = Measure ~ Part, data = clt), 4)
norm

norm = norm[-c(3, 4, 5)]

norm %>%
  flextable %>%
  add_header_lines(values = "Normality Test by Part") %>%
  color(~g3test.p < 0.05, ~g3test.p, color = "red") %>%
  color(~g4test.p < 0.05, ~g4test.p, color = "red") %>%
  theme_box()

# Question 1: # of parts failing Normality: 0 CORRECT

# Question 2
# Do the individuals demonstrate control? No CORRECT
# 8 parts

rules = spc.rulesets.nelson.1984.test.1.2.3.4()
rules$alternating = NULL

spc.chart.variables.individual.and.movingrange.generic.simple(
  individuals = clt$Measure[clt$Part == 8],
  combine.charts = "leave.par.alone",
  chart1.control.rules = rules,
  chart1.ylab = "Voltage",
  chart1.main = "Part 1",
  chart2.display = F)

# Question 3: Which parts out of control? CORRECT
# 1, 6, 8 in control
# TRY: 2, 3, 4, 5, 7 CORRECT
# 2, 3 out of control by a hair
# 4, 5, 7 out of control

# Question 4 CORRECT
# Do the individuals control chart for STANDARD DEVIATION show control?
# Yes

# Calculate Mean/SD by Trial/Repetitions
clt.mean = aggregate(clt$Measure, by = list(clt$Trial), FUN = mean)
clt.mean

clt.sd = aggregate(clt$Measure, by = list(clt$Trial), FUN = sd)
clt.sd

# Make dataframe of aggregates
clt.data = cbind(clt.mean$x, clt.sd$x)
clt.data = as.data.frame(clt.data)
names(clt.data) = c("Mean", "StdDev")

clt.data

spc.chart.variables.individual.and.movingrange.normal.simple(
  individuals = clt.data$StdDev,
  chart2.display = F,
  chart1.main = "Individual Chart for Std. Dev."
)

# Question 5
# Does it show control for means? CORRECT
# NO

spc.chart.variables.individual.and.movingrange.normal.simple(
  individuals = clt.data$Mean,
  chart2.display = F,
  chart1.main = "Individual Chart for Means"
)

# Question 6: Pearson Product etc CORRECT
# Coefficient value

# Part Size Mean vs Variation
clt.part.mean = aggregate(
  x = clt$Measure,
  by = list(clt$Part),
  FUN = mean
)

clt.part.sd = aggregate(
  x = clt$Measure,
  by = list(clt$Part),
  FUN = sd
)

clt.data.part = cbind(clt.part.mean$x, clt.part.sd$x)
clt.data.part = as.data.frame(clt.data.part)
names(clt.data.part) = c("Mean", "SD")
View(clt.data.part)

r.clt = ro(cor(x = clt.data.part$Mean,
               y = clt.data.part$SD), 4)
r.clt

# Question 7 CORRECT
# P-value of significance of relationship between Mean + SD
# 0.8247
 
aa = cor.pearson.r.onesample(x = clt.data.part$Mean,
                        y = clt.data.part$SD)

ro(aa$p.value, 4)
# correlation != 0

# Question 8: Factors that are statistically significant via MSA CORRECT
# Seems to be only Part
LSL = 25 - 3.5
USL = 25 + 3.5

clt.out = ro(msa.continuous.repeatability.reproducibility(
  measurement = clt$Measure,
  part = clt$Part,
  stat.lsl = LSL,
  stat.usl = USL
), 5)

clt.out$summary.aov.full

# Question 9: largest component of variance CORRECT
# Part to Part
clt.out$ev.reduced

# Question 10: smallest component of variance in the study CORRECT
# Repeatability --> Reproducibility DNE

# Question 11: % Contribution Total Gage CORRECT
# 4.96

clt.out$ev.full

# Question 12: classify how good/bad it is CORRECT
# may be acceptable (this is a guess)

# Question 13: % Tolerance for Total Gage R&R CORRECT
# 12.14

# Question 14: respect to P/T ratio for Total Gage R&R, classify how good/bad
(6 * 12.14) / (USL - LSL) # This is slightly more than 10% if we did it right
# Therefore: May be acceptable
#  CORRECT

# Question 15: Number of distinct categories CORRECT
clt.out$ev.full.number.distinct.categories # 6

# Question 16: With respect to categories, classify good/bad
# TRY: May be acceptable CORRECT
# > 5 --> therefore GOOD (pick best option) WRONG

# Question 17: Part with highest mean when measured repeatedly CORRECT
# Part 2 CORRECT
boxplot(Measure ~ Part,
        data = clt)

# Question 18: what observation makes most sense based on data CORRECT
# Gauge does not exhibit control, but has potential for capability













