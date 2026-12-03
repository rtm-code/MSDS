# Quiz 2A
# Random Effects ANOVA

require(lolcat)

# Question 1 --> Aluminum CORRECT
# WRONG Earing
# Question 2 --> Earing CORRECT
# WRONG Aluminum
# Question 3 --> Coil CORRECT
# Question 4 --> 9 CORRECT

# Question 5 --> 2.0373 CORRECT
# 682316
summary.continuous(Earing[Earing$lot == 682316, ])

# Question 6 --> 2.3126
mean(Earing$earing)

# Question 7 --> Normality CORRECT
# Question 8 --> Fail Rejection CORRECT 

# Question 9 --> The J' levels ...are normally distributed CORRECT
shapiro.test(Earing$earing)

# Question 10 --> Sigma hypotheses CORRECT

# Question 11 --> 5.119  CORRECT
# WRONG 0?, 12.266
earing.aov = aov(formula = earing ~ lot, data = Earing)
earing.aov

# Question 12 --> Reject CORRECT

# Question 13 --> 
# Vast majority of...due to the variability within coil...
# There is no reliable difference ... earing coil
# WRONG Reliable difference between earing and coil

# Question 14 --> True CORRECT

# Question 15 --> False CORRECT
# WRONG True
