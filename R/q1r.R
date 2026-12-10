# Question 1: How does the effect of temperature treatment on forage yield vary
# between years with different environmental conditions?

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

# Year 2: weed status taken from the treatment label (Weedy column has 2 conflicting entries)
y2 <- data.frame(
  plot      = forage_y2$Plot,
  date      = forage_y2$Date,
  year      = "Year 2",
  treatment = sub("[+-]weeds", "", forage_y2$Trt),
  weedy     = as.integer(grepl("\\+weeds", forage_y2$Trt)),
  yield     = forage_y2$alfalfa.g + forage_y2$ograss.g
)

q1_data <- rbind(y1, y2)
q1_data$treatment <- factor(q1_data$treatment, levels = c("Control", "Constant", "Fluctuating"))
q1_data$year      <- factor(q1_data$year)

# Drop missing yields
q1_plot <- q1_data[!is.na(q1_data$yield), ]

# ---- Balance check ----
table(q1_plot$treatment, q1_plot$year)
table(q1_plot$weedy, q1_plot$treatment, q1_plot$year)
# Note: Year 2 has no weed-free Fluctuating plots. Weeds are examined in a later question.

# ---- Model: treatment, year, and their interaction ----
fit <- lm(yield ~ treatment * year, data = q1_plot)
anova(fit)        # treatment:year row answers Q1
confint(fit)

# Sensitivity check: weedy plots only (all 3 treatments present in both years)
q1_weedy <- subset(q1_plot, weedy == 1)
fit_weedy <- lm(yield ~ treatment * year, data = q1_weedy)
anova(fit_weedy)

# Assumption checks
par(mfrow = c(2, 2)); plot(fit); par(mfrow = c(1, 1))

# ---- Plots ----
par(mfrow = c(2, 2))
hist(q1_plot$yield, breaks = 20, col = "grey85",
     main = "Distribution of forage yield", xlab = "Forage yield (g per 0.5 m²)")
boxplot(q1_plot$yield, horizontal = TRUE, col = "grey85",
        main = "Boxplot of forage yield", xlab = "Forage yield (g per 0.5 m²)")
barplot(table(q1_plot$treatment), col = "steelblue",
        main = "Plots per treatment", ylab = "Count")
barplot(table(q1_plot$year), col = "steelblue",
        main = "Plots per year", ylab = "Count")
par(mfrow = c(1, 1))

par(mfrow = c(1, 3))
boxplot(yield ~ treatment, data = q1_plot, col = "grey85",
        main = "Yield by treatment", xlab = "", ylab = "Forage yield (g per 0.5 m²)")
stripchart(yield ~ treatment, data = q1_plot, vertical = TRUE, method = "jitter",
           pch = 16, cex = 0.6, col = adjustcolor("steelblue", 0.6), add = TRUE)
boxplot(yield ~ year, data = q1_plot, col = "grey85",
        main = "Yield by year", xlab = "", ylab = "Forage yield (g per 0.5 m²)")
stripchart(yield ~ year, data = q1_plot, vertical = TRUE, method = "jitter",
           pch = 16, cex = 0.6, col = adjustcolor("steelblue", 0.6), add = TRUE)
boxplot(yield ~ treatment + year, data = q1_plot,
        col = rep(c("grey85", "steelblue"), each = 3),
        names = rep(levels(q1_plot$treatment), 2), las = 2,
        main = "Yield by treatment and year", xlab = "",
        ylab = "Forage yield (g per 0.5 m²)")
legend("topright", fill = c("grey85", "steelblue"),
       legend = levels(q1_plot$year), bty = "n")
par(mfrow = c(1, 1))

interaction.plot(q1_plot$treatment, q1_plot$year, q1_plot$yield,
                 xlab = "Temperature treatment", ylab = "Mean forage yield (g per 0.5 m²)",
                 trace.label = "Year")



# ---- Temperature-treatment model (yield) ----

# One value per plot per year. Your data has several harvest dates per plot,
# which aren't independent, so average them to the plot level first.
q1_plot_means <- aggregate(yield ~ plot + year + treatment,
                           data = q1_plot, FUN = mean)

# Model 1: temperature treatment only
fit_temp <- lm(yield ~ treatment, data = q1_plot_means)
anova(fit_temp)
s1 <- summary(fit_temp)

results_temp <- data.frame(
  Statistic = c("F-statistic", "Numerator df", "Denominator df",
                "P-value", "R-squared", "Adjusted R-squared"),
  Value = c(
    s1$fstatistic["value"],
    s1$fstatistic["numdf"],
    s1$fstatistic["dendf"],
    pf(s1$fstatistic["value"], s1$fstatistic["numdf"],
       s1$fstatistic["dendf"], lower.tail = FALSE),
    s1$r.squared,
    s1$adj.r.squared
  )
)
print(results_temp, digits = 4)

# Treatment means
aggregate(yield ~ treatment, data = q1_plot_means, FUN = mean)

# Model 2: temperature treatment + year (still no interaction)
fit_temp_year <- lm(yield ~ year + treatment, data = q1_plot_means)
anova(fit_temp_year)
summary(fit_temp_year)$r.squared

# Pairwise differences between treatments (base R, no extra packages)
TukeyHSD(aov(yield ~ treatment, data = q1_plot_means))








# ---- Temperature-treatment model (yield) ----
library(knitr)

# Blank out NAs (e.g. the F and p columns on the Residuals row)
options(knitr.kable.NA = "")

# One value per plot per year. Several harvest dates per plot aren't
# independent, so average them to the plot level first.
q1_plot_means <- aggregate(yield ~ plot + year + treatment,
                           data = q1_plot, FUN = mean)

# --- Helpers ---------------------------------------------------------------

fmt_p <- function(p) ifelse(is.na(p), NA, format.pval(p, digits = 3, eps = 0.001))

# Turn an anova() table into a clean data frame
anova_tbl <- function(fit) {
  a <- as.data.frame(anova(fit))
  a <- data.frame(Term = rownames(a), a, row.names = NULL, check.names = FALSE)
  names(a) <- c("Term", "df", "Sum Sq", "Mean Sq", "F", "p-value")
  a$`p-value` <- fmt_p(a$`p-value`)
  a
}

# --- Model 1: temperature treatment only -----------------------------------

fit_temp <- lm(yield ~ treatment, data = q1_plot_means)
s1 <- summary(fit_temp)
fs <- s1$fstatistic

kable(anova_tbl(fit_temp), digits = 2,
      caption = "Model 1: ANOVA, yield ~ treatment")

results_temp <- data.frame(
  Statistic = c("F-statistic", "df (numerator, denominator)",
                "p-value", "R²", "Adjusted R²"),
  Value = c(
    sprintf("%.2f", fs["value"]),
    sprintf("%d, %d", fs["numdf"], fs["dendf"]),
    fmt_p(pf(fs["value"], fs["numdf"], fs["dendf"], lower.tail = FALSE)),
    sprintf("%.3f", s1$r.squared),
    sprintf("%.3f", s1$adj.r.squared)
  )
)
kable(results_temp, align = c("l", "r"),
      caption = "Model 1: overall fit")

# --- Treatment means -------------------------------------------------------

y  <- q1_plot_means$yield
tr <- q1_plot_means$treatment
treat_means <- data.frame(
  Treatment = names(tapply(y, tr, mean)),
  n         = as.vector(tapply(y, tr, length)),
  Mean      = as.vector(tapply(y, tr, mean)),
  SD        = as.vector(tapply(y, tr, sd))
)
kable(treat_means, digits = 2,
      caption = "Plot-level yield by temperature treatment")

# --- Model 2: treatment + year (no interaction) ----------------------------

fit_temp_year <- lm(yield ~ year + treatment, data = q1_plot_means)
kable(anova_tbl(fit_temp_year), digits = 2,
      caption = sprintf("Model 2: ANOVA, yield ~ year + treatment (R² = %.3f)",
                        summary(fit_temp_year)$r.squared))

# --- Tukey pairwise comparisons --------------------------------------------

tk <- TukeyHSD(aov(yield ~ treatment, data = q1_plot_means))$treatment
tukey_tbl <- data.frame(Comparison = rownames(tk), tk,
                        row.names = NULL, check.names = FALSE)
names(tukey_tbl) <- c("Comparison", "Difference", "Lower 95% CI",
                      "Upper 95% CI", "Adjusted p")
tukey_tbl$`Adjusted p` <- fmt_p(tukey_tbl$`Adjusted p`)
kable(tukey_tbl, digits = 2,
      caption = "Tukey HSD: pairwise differences between treatments")
