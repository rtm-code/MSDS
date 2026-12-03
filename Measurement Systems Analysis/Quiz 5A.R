# Quiz 5A
require(lolcat)
require(car)
require(dplyr)
require(flextable)
ro<-round.object
nqtr<-function(x,d){noquote(t(round.object(x, d)))}
options(scipen=999)

beer = Beer
# beer

# Question 16: 122 CORRECT
# How many agreed were acceptable
# 1 = acceptable
# 2 = NOT, grainy
# 3 = NOT, metallic
# 4 = NOT, musty

# 250 beers long

jeff.steve.agree = sum(beer$Jeff == 1 & beer$Steve == 1) # 122
jeff.steve.agree

# Question 17 CORRECT
# Yes 

# Question 18 CORRECT
# 0.9520

(ct.beers = table(beer$Jeff, beer$Steve))

beer.new = beer
View(beer.new)
beer.new[beer.new == 1] = 0 # convert any 1 into a 0
beer.new[beer.new > 1] = 1 # convert any >1 into a 1

(ct.beer.new = table(beer.new$Jeff, beer.new$Steve))

msa.beer.new = msa.nominal.concordance(beer.new$Jeff, beer.new$Steve)
msa.beer.new

# Kappa = 0.952000000

# Question 19, 20 CORRECT CORRECT
# Confidence interval lower 0.9141
# Confidence interval upper 0.9899

round(msa.beer.new$comp.operators$`beer.new$Jeff v beer.new$Steve`$agreement$conf.int, 4)

# Question 21
# Do symmetry issues exist? No
# Yes --> WRONG
# Bowker's test

# Question 22
# Kappa for comparison of unacceptable categories
# 0.7848

beer.oops = beer
beer.oops[beer.oops == 1] = NA # acceptable becomes NA
View(beer.oops)

(ct.beer.oops = table(beer.oops$Jeff, beer.oops$Steve))

msa.oops = msa.nominal.concordance(beer.oops$Jeff, beer.oops$Steve)
msa.oops

round(msa.oops$comp.operators$`beer.oops$Jeff v beer.oops$Steve`$agreement$estimate[1], 4)


# Question 23
# p-value for symmetry test
# Pulling from msa.oops: 0.1784


# Question 24
# Comparing GRAINY to other unacceptables
# point estimate for Kappa

beer.grainy = beer.oops
# View(beer.oops)
beer.grainy[beer.grainy == 2] = 0
beer.grainy[beer.grainy > 2] = 1

(ct.grainy = table(beer.grainy$Jeff, beer.grainy$Steve))

msa.grainy = msa.nominal.concordance(beer.grainy$Jeff, beer.grainy$Steve)
msa.grainy

round(msa.grainy$comp.operators$`beer.grainy$Jeff v beer.grainy$Steve`$agreement$estimate, 4)


# Question 25
# METALLIC to other unacceptables
# point estimate for Kappa

beer.metal = beer.oops
beer.metal[beer.metal == 3] = 0
beer.metal[beer.metal > 3] = 1

(ct.metal = table(beer.metal$Jeff, beer.grainy$Steve))

msa.metal = msa.nominal.concordance(beer.metal$Jeff, beer.metal$Steve)
msa.metal

(round(msa.metal$comp.operators$`beer.metal$Jeff v beer.metal$Steve`$agreement$estimate, 4))


# Question 26
# MUSTY to others
# Kappa value?

beer.musty = beer.oops
beer.musty[beer.musty == 4] = 0
beer.musty[beer.musty != 0] = 1

(ct.musty =  table(beer.musty$Jeff, beer.musty$Steve))
msa.musty = msa.nominal.concordance(beer.musty$Jeff, beer.musty$Steve)

round(msa.musty$comp.operators$`beer.musty$Jeff v beer.musty$Steve`$agreement$estimate, 4)


# Question 27
# Unacceptable categories that exhibit more agreement?
# Guessing
# No WRONG
# 








