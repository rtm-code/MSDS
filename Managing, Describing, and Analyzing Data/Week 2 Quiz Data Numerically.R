# Week 2 Quiz: Describing Data Numerically

a = c(6.649, 6.639, 6.629, 6.642, 6.624, 6.616, 6.649, 
      6.654, 6.649, 6.642, 6.649, 6.637, 6.649, 6.647, 6.644, 6.657, 6.654, 6.634, 6.644, 6.649)

mean(a)
median(a)
#mode(a)

df = data.frame(a)
df$a
frequency.polygon.ungrouped(df$a, main = "Freq Poly", xlab = "a")

sample.mode(df$a)

sd(df$a)
var(df$a)


summary.continuous(viscosity$centistokes)

summary(viscosity$centistokes)

range(viscosity$centistokes)

frequency.dist.ungrouped(viscosity$centistokes)

IQR(viscosity$centistokes)

viscosity$centistokes

s = sort(viscosity$centistokes)
s

length(s)

1 + 0.45 * (length(s) - 1)

s[23]
s[24]

quarter_percentile = 1 + 0.25 * (length(s) - 1)
quarter_percentile # 13.25 --> s[13] = 71
s[13]

quantile(viscosity$centistokes, probs = 0.25)

summary(viscosity$centistokes)
# quartile(viscosity$centistokes) --> wrong
# percentile(viscosity$centistokes, probs = 0.25) --> wrong




summary.continuous(yield$strength)

cor(x = wee$height, y = wee$weight, method = "pearson")

plot(x = wee$height, y = wee$weight)



