# Test?
install.packages("devtools")
require(devtools)
install_github("burrm/lolcat")
require(lolcat)

abc = c(6.649, 6.639, 6.629, 6.642, 6.624, 6.616, 6.649, 6.654, 
        6.649, 6.642, 6.649, 6.637, 6.649, 6.647, 6.644, 6.657, 6.654, 6.634, 6.644, 6.649)
df = data.frame(abc)

df$a

require(lolcat)

spc.run.chart(df$a, main = "Run Chart", ylab = "a")
abline(h = 7)

min(df$a)
mode(df$a)
summary(df)
table(df$a)

require(lolcat)
frequency.polygon.ungrouped(df$a, main = "Freq Poly", xlab = "a")

print(min(df$a))
print(max(df$a))

viscosity$centistokes

hist.grouped(viscosity$centistokes, main = "Histogram", xlab = "centistokes")
frequency.polygon.grouped(viscosity$centistokes, main = "Freq", xlab = "viscosity$centistokes")
summary(viscosity)

frequency.polygon.grouped(viscosity$centistokes, main = "Grouped Frequency Polygon", xlab = "Centistokes")

bb = table(viscosity$centistokes) / length(viscosity$centistokes)
bb

# Question 5: either 0.08 (checking) or 77 (or 83)

boxplot(viscosity$centistokes, main = "Boxwhisker", ylab = "centistoke value")

median(viscosity$centistokes)

hist.grouped(yield$strength, main = "Histogram", xlab = "strength", freq = F)
lines(density(yield$strength))

mode(yield$strength)
summary(yield)

frequency.dist.grouped(viscosity$centistokes)

