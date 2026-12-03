# Quiz 5
# Measurement Systems Analysis

# Libraries
require(lolcat)
require(car)
require(dplyr)
require(flextable)
ro<-round.object
nqtr<-function(x,d){noquote(t(round.object(x, d)))}
options(scipen=999)

# Question 1 CORRECT
# Try: internal consistency

# Question 2 CORRECT
# Chance agreement

# Question 3 CORRECT
# Concordance
  
# Question 4 CORRECT
# Concordance with Standard

# Question 5
# Sample of 200 paper reams
# KevinOscar data
# This was wrong

# Is the set up for Kevin/Oscar data correct?
# Deduced the Pass/Fails correctly?


ko = KevinOscar
str(ko)
ko$Kevin = factor(ko$Kevin)
ko$Oscar = factor(ko$Oscar)
ko$Lab = factor(ko$Lab)

# Agree were good --> adjust to == 1
# 256 Correct
(ko.agree = sum(ko$Oscar == 1 & ko$Kevin == 1))

# 25
(ko.disagree = sum(ko$Oscar != 1 & ko$Kevin != 1))

# 256 vs 25 agree/disagree

(kev.pass.osc.fail = sum(ko$Kevin == 1 & ko$Oscar != 1)) # 14
(osc.pass.kev.fail = sum(ko$Kevin != 1 & ko$Oscar == 1)) # 5



sum(ko$Lab == 1) # 204
sum(ko$Lab == 2) # 96

# Question 6
# Agreement between Kevin/Oscar significantly different from 0 with respect
# to their assessment? Yes --> Correct
# No WRONG

# Contingency Table setup
#              Oscar
# Kevin     
#         Pass    Fail
# Pass      A       B
# Fail      C       D
#
# A = Both pass
# B = Kevin pass Oscar fail (Kevin Pass - Oscar Pass)
# C = Kevin Fail Oscar Pass (Oscar Pass - Kevin Pass)
# D = Both fail

# Unsure of setup overall

#both_good <- ko.table["1", "1"] 
#both_bad <- ko.table["2", "2"] #
#kevin_good_oscar_bad <- ko.table["1", "2"]
#kevin_bad_oscar_good <- ko.table["2", "1"]
# kev.pass.osc.fail
# osc.pass.kev.fail
# ko.agree, ko.disagree


# acbd A pass (a), B Pass (c) A fail (b) B fail (d)
# Full agree, Full agree (on fail), A yes; B no, B yes A no
ko.ct = c(ko.agree, osc.pass.kev.fail, kev.pass.osc.fail, ko.disagree)
          #o.no, k.yes, k.no)


ko.ct

# Question 7
# point estimate for Kappa?

ct.obs = matrix(
  ko.ct,
  nrow = 2,
  dimnames = list(
    "Kevin" = c("Pass", "Fail"),
    "Oscar" = c("Pass", "Fail")
  )
)

ct.obs

chisq.ko = chisq.test(ct.obs)
chisq.ko

ct.exp = chisq.ko$expected
ct.exp
ko.kappa.out = cor.cohen.kappa.onesample.1969.fleiss(observed.frequencies = ct.obs)#,
                                                  #expected.frequencies = ct.exp)

#

#(kappa.out<-cor.cohen.kappa.onesample.1969.fleiss(observed.frequencies = ct.obs
#                                                  ,expected.frequencies = ct.exp))

ko.kappa.out

df.ko.kappa = data.frame(ko.kappa.out$estimate)
df.ko.kappa



# Question 7 CORRECT
round(df.ko.kappa$ko.kappa.out.estimate[1], 4)
(kap = df.ko.kappa$ko.kappa.out.estimate[1])


# Questions 8, 9: CORRECT
# Problem was: using wrong variable name
# 0.5592, 0.8199
round(ko.kappa.out$conf.int, 4)

# CI = Kappa +/- ZScore (of alpha / 2) * Standard Error



# Question 10: CORRECT
# Yes 

# Question 11 CORRECT
# kappa point estimate: Kevin vs Lab
# 0.2135

(kev.lab.pass = sum(ko$Kevin == 1 & ko$Lab == 1)) # 195
(kev.lab.fail = sum(ko$Kevin != 1 & ko$Lab != 1)) # 21
(kev.pass.lab.fail = sum(ko$Kevin == 1 & ko$Lab != 1)) # 75
(kev.fail.lab.pass = sum(ko$Kevin != 1 & ko$Lab == 1)) # 9

kev.lab.list = c(kev.lab.pass, kev.fail.lab.pass, kev.pass.lab.fail, kev.lab.fail)

kev.lab.ct.obs = matrix(
  kev.lab.list,
  nrow = 2,
  dimnames = list(
    "Kevin" = c("Pass", "Fail"),
    "Lab" = c("Pass", "Fail")
  )
)

kev.lab.ct.obs

kev.kap = cor.cohen.kappa.onesample.1969.fleiss(observed.frequencies = kev.lab.ct.obs)
kev.kap

(round(kev.kap$estimate, 4)) # 0.2135

# Question 12 CORRECT
# Yes/no
# Yes

# Question 13 CORRECT
# 0.2094 
# Oscar vs Lab

(osc.lab.pass = sum(ko$Oscar == 1 & ko$Lab == 1)) # 189
(osc.lab.fail = sum(ko$Oscar != 1 & ko$Lab != 1)) # 24
(osc.pass.lab.fail = sum(ko$Oscar == 1 & ko$Lab != 1)) # 72
(osc.fail.lab.pass = sum(ko$Oscar != 1 & ko$Lab == 1)) # 15

osc.lab.list = c(osc.lab.pass, osc.fail.lab.pass, osc.pass.lab.fail, osc.lab.fail)

osc.lab.ct.obs = matrix(
  osc.lab.list,
  nrow = 2,
  dimnames = list(
    "Oscar" = c("Pass", "Fail"),
    "Lab" = c("Pass", "Fail")
  )
)

osc.lab.ct.obs

osc.kap = cor.cohen.kappa.onesample.1969.fleiss(observed.frequencies = osc.lab.ct.obs)
osc.kap
(round(osc.kap$estimate, 4)) # 0.2094

# Question 14
# Light's G = 6.2841, CORRECT
# Rewatch lecture

Subject<-c(1:300,1:300,1:300)
Rater<-rep(1:3, each=300)
# renamed dataset from Kevin.Oscar --> ko in accordance with what we have
Rating<-cbind(ko$Kevin, ko$Oscar, ko$Lab)
Rater

LG = cor.light.g.onesample(subject = Subject,
                      rater = Rater,
                      rating = Rating,
                      rater.standard = 3)
round(LG$estimate[1], 4)

# Question 15 CORRECT
# Low level



