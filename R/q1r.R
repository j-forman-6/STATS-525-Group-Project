# Question 1: How does the effect of temperature treatment on forage yield vary
# between years with different environmental conditions?

library(emmeans)

forage_y1 <- read.csv("data/Isaacson_Year 1 Forage Yield.csv")
forage_y2 <- read.csv("data/Isaacson_Year 2 Forage Yield.csv")

y1 <- data.frame(
  plot      = forage_y1$Plot,
  date      = forage_y1$Date,
  year      = "Year 1",
  treatment = c("Control", "Constant", "Fluctuating")[forage_y1$Trtno],
  weedy     = forage_y1$Weedy,
  yield     = forage_y1$alfalfa.g + forage_y1$ograss.g
)

y2 <- data.frame(
  plot      = forage_y2$Plot,
  date      = forage_y2$Date,
  year      = "Year 2",
  treatment = sub("[+-]weeds", "", forage_y2$Trt),
  weedy     = forage_y2$Weedy,
  yield     = forage_y2$alfalfa.g + forage_y2$ograss.g
)

q1_data <- rbind(y1, y2)
q1_data$treatment <- factor(q1_data$treatment, levels = c("Control", "Constant", "Fluctuating"))
q1_data$year      <- factor(q1_data$year)

# Drop missing yields
q1_plot <- q1_data[!is.na(q1_data$yield), ]

# ---- Balance / confounding check ----
table(q1_plot$treatment, q1_plot$year)
table(q1_plot$weedy, q1_plot$treatment, q1_plot$year)
# Year 2 has no weed-free Fluctuating plots, so weeds are confounded with
# treatment there. Main analysis uses weedy plots only (all 3 trts, both years).
q1_weedy <- subset(q1_plot, weedy == 1)
table(q1_weedy$treatment, q1_weedy$year)

# ---- Main model (weedy plots) ----
fit <- lm(yield ~ treatment * year, data = q1_weedy)
anova(fit)        # treatment:year row answers Q1

emm <- emmeans(fit, ~ year | treatment)
summary(pairs(emm), by = NULL, adjust = "holm", infer = TRUE)

# Assumption checks
par(mfrow = c(2, 2)); plot(fit); par(mfrow = c(1, 1))

# ---- Sensitivity: all plots, adjusting for weeds ----
fit_all <- lm(yield ~ treatment * year + weedy, data = q1_plot)
anova(fit_all)

# ---- Plots (weedy plots) ----
par(mfrow = c(2, 2))
hist(q1_weedy$yield, breaks = 20, col = "grey85",
     main = "Distribution of forage yield", xlab = "Forage yield (g per 0.5 m²)")
boxplot(q1_weedy$yield, horizontal = TRUE, col = "grey85",
        main = "Boxplot of forage yield", xlab = "Forage yield (g per 0.5 m²)")
barplot(table(q1_weedy$treatment), col = "steelblue",
        main = "Plots per treatment", ylab = "Count")
barplot(table(q1_weedy$year), col = "steelblue",
        main = "Plots per year", ylab = "Count")
par(mfrow = c(1, 1))

par(mfrow = c(1, 3))
boxplot(yield ~ treatment, data = q1_weedy, col = "grey85",
        main = "Yield by treatment", xlab = "", ylab = "Forage yield (g per 0.5 m²)")
stripchart(yield ~ treatment, data = q1_weedy, vertical = TRUE, method = "jitter",
           pch = 16, cex = 0.6, col = adjustcolor("steelblue", 0.6), add = TRUE)
boxplot(yield ~ year, data = q1_weedy, col = "grey85",
        main = "Yield by year", xlab = "", ylab = "Forage yield (g per 0.5 m²)")
stripchart(yield ~ year, data = q1_weedy, vertical = TRUE, method = "jitter",
           pch = 16, cex = 0.6, col = adjustcolor("steelblue", 0.6), add = TRUE)
boxplot(yield ~ treatment + year, data = q1_weedy,
        col = rep(c("grey85", "steelblue"), each = 3),
        names = rep(levels(q1_weedy$treatment), 2), las = 2,
        main = "Yield by treatment and year", xlab = "",
        ylab = "Forage yield (g per 0.5 m²)")
legend("topright", fill = c("grey85", "steelblue"),
       legend = levels(q1_weedy$year), bty = "n")
par(mfrow = c(1, 1))

interaction.plot(q1_weedy$treatment, q1_weedy$year, q1_weedy$yield,
                 xlab = "Temperature treatment", ylab = "Mean forage yield (g per 0.5 m²)",
                 trace.label = "Year")

