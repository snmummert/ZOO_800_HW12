#########################################################
##################### HW Week 12 ########################
### Sophia Mummert, Samantha Summerfield, Maddie Thall ###
##########################################################

## libraries ##
library(readxl)
library(dplyr)
library(ggplot2)


fish_data = read_excel("BSB_tagging_data.xlsx")
fish_data = na.omit(fish_data)

obj1_data = fish_data[format(fish_data$Date_at_recapture, "%m") > "07", ]
OG_females = obj1_data[obj1_data$Sex_at_capture == "F", ]
changed = sum(OG_females$Sex_at_recapture != "F")
total = nrow(OG_females)

prop_changed = changed / total
alpha = changed + 1
beta = (total - changed) + 1
CI = qbeta(c(0.025, 0.975), alpha, beta)
print(CI)

x = seq(0, 1, length.out = 200)
y = dbeta(x, alpha, beta)

plot(x, y, type = "l", lwd = 2, col = "blue",
     xlab = "Proportion of females that changed sex",
     ylab = "Probability density",
     main = "Beta PDF for sex change proportion")
abline(v = prop_changed, col = "red", lwd = 2, lty = 2)
abline(v = CI[1], col = "darkgreen", lwd = 2, lty = 3)
abline(v = CI[2], col = "darkgreen", lwd = 2, lty = 3)