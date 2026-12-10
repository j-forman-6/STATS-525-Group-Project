# Final model: forage yield ~ temperature treatment * harvest
# Standalone script. Uses knitr for table formatting (install.packages("knitr") if needed).
# Expects the two CSV files in a folder called "data" inside the working directory.

library(knitr)

# ---- Load and combine data ----
forage_y1 <- read.csv("data/Isaacson_Year 1 Forage Yield.csv")
forage_y2 <- read.csv("data/Isaacson_Year 2 Forage Yield.csv")

# Forage yield = alfalfa + orchardgrass
# Year 1 treatment codes: 1 = Control, 2 = Constant, 3 = Fluctuating
y1 <- data.frame(
  year      = "Year 1",
  date      = forage_y1$Date,
  treatment = c("Control", "Constant", "Fluctuating")[forage_y1$Trtno],
  yield     = forage_y1$alfalfa.g + forage_y1$ograss.g
)

# Year 2: use the text labels in Trt
y2 <- data.frame(
  year      = "Year 2",
  date      = forage_y2$Date,
  treatment = sub("[+-]weeds", "", forage_y2$Trt),
  yield     = forage_y2$alfalfa.g + forage_y2$ograss.g
)

dat <- rbind(y1, y2)

# Convert dates (handles both 5/25/21 and 2022-05-25 formats)
d <- as.Date(dat$date, format = "%m/%d/%y")
d[is.na(d)] <- as.Date(dat$date[is.na(d)], format = "%Y-%m-%d")
dat$date <- d

# Number the harvests in date order within each year
dat$harvest <- NA
for (yr in unique(dat$year)) {
  rows <- dat$year == yr
  dat$harvest[rows] <- match(dat$date[rows], sort(unique(dat$date[rows])))
}

# Factors with baselines Control and Harvest 1
dat$harvest   <- factor(paste("Harvest", dat$harvest))
dat$treatment <- factor(dat$treatment, levels = c("Control", "Constant", "Fluctuating"))
dat$year      <- factor(dat$year)

dat <- dat[!is.na(dat$yield), ]

# ---- 1. Justify dropping year (partial F-test) ----
with_year <- lm(yield ~ treatment * harvest + year, data = dat)
final     <- lm(yield ~ treatment * harvest, data = dat)
kable(as.data.frame(anova(final, with_year)), digits = 3,
      caption = "Partial F-test: does adding year improve the model?")

# ---- 2. Final model ----
kable(as.data.frame(anova(final)), digits = 3,
      caption = "ANOVA of forage yield by treatment and harvest (final model)")

kable(cbind(summary(final)$coefficients, confint(final)), digits = 3,
      caption = "Final model coefficients with 95% confidence intervals")

kable(data.frame(Statistic = c("R²", "Adjusted R²", "Residual SE"),
                 Value = c(summary(final)$r.squared,
                           summary(final)$adj.r.squared,
                           summary(final)$sigma)),
      digits = 3, caption = "Final model: overall fit")

# ---- 3. Does the warming effect depend on harvest? ----
additive <- lm(yield ~ treatment + harvest, data = dat)
kable(as.data.frame(anova(additive, final)), digits = 3,
      caption = "Partial F-test for the treatment:harvest interaction")

# ---- 4. Warming vs. control at each harvest ----
# Same model, rewritten so each coefficient is a warming effect at one harvest
by_harvest <- lm(yield ~ harvest + harvest:treatment, data = dat)
eff <- summary(by_harvest)$coefficients
eff <- eff[grep(":treatment", rownames(eff)), ]
ci  <- confint(by_harvest)[rownames(eff), ]
warming_effects <- data.frame(
  Harvest    = sub("harvest(.*):treatment.*", "\\1", rownames(eff)),
  Comparison = paste(sub(".*:treatment", "", rownames(eff)), "vs Control"),
  Estimate   = eff[, "Estimate"],
  Lower_95   = ci[, 1],
  Upper_95   = ci[, 2],
  p_value    = eff[, "Pr(>|t|)"],
  p_adjusted = p.adjust(eff[, "Pr(>|t|)"], method = "holm")
)
warming_effects <- warming_effects[order(warming_effects$Harvest), ]
kable(warming_effects, digits = 3, row.names = FALSE,
      caption = "Warming effect vs control at each harvest (g per 0.5 m², Holm-adjusted p)")

# Cell means
kable(tapply(dat$yield, list(dat$treatment, dat$harvest), mean), digits = 1,
      caption = "Mean forage yield (g per 0.5 m²) by treatment and harvest")

# Interaction plot
interaction.plot(dat$harvest, dat$treatment, dat$yield, type = "b", pch = 19,
                 xlab = "Harvest", ylab = "Mean forage yield (g per 0.5 m²)",
                 trace.label = "Treatment")

# ---- 5. Diagnostics ----
# Points colored by harvest; points with |standardized residual| > 2 are labeled
mf        <- model.frame(final)
res       <- residuals(final)
std_res   <- rstandard(final)
fit_vals  <- fitted(final)
harv_cols <- c("#1b9e77", "#d95f02", "#7570b3", "#e7298a")
pt_cols   <- harv_cols[mf$harvest]
flag      <- abs(std_res) > 2

par(mfrow = c(1, 2), mar = c(5, 5, 4, 1))

# Residuals vs fitted
plot(fit_vals, res, pch = 19, col = adjustcolor(pt_cols, 0.7),
     main = "Residuals vs Fitted",
     xlab = "Fitted forage yield (g per 0.5 m²)",
     ylab = "Residual (g per 0.5 m²)")
abline(h = 0, lty = 2, col = "grey40")
lines(lowess(fit_vals, res), col = "red", lwd = 2)
text(fit_vals[flag], res[flag], labels = names(res)[flag], pos = 4, cex = 0.7)
legend("topleft", legend = c(levels(mf$harvest), "Trend (lowess)"),
       col = c(harv_cols, "red"), pch = c(rep(19, 4), NA),
       lty = c(rep(NA, 4), 1), lwd = c(rep(NA, 4), 2), bty = "n", cex = 0.8)
mtext("Want: points scattered evenly around 0, flat red line", side = 3,
      line = 0.3, cex = 0.75, col = "grey30")

# Normal Q-Q
qq <- qqnorm(std_res, plot.it = FALSE)
plot(qq$x, qq$y, pch = 19, col = adjustcolor(pt_cols, 0.7),
     main = "Normal Q-Q Plot",
     xlab = "Theoretical quantiles (normal)",
     ylab = "Standardized residuals")
qqline(std_res, lwd = 2, col = "black")
abline(h = c(-2, 2), lty = 3, col = "grey50")
text(qq$x[flag], qq$y[flag], labels = names(std_res)[flag], pos = 2, cex = 0.7)
legend("topleft", legend = c(levels(mf$harvest), "Normal reference", "±2 SD"),
       col = c(harv_cols, "black", "grey50"), pch = c(rep(19, 4), NA, NA),
       lty = c(rep(NA, 4), 1, 3), lwd = c(rep(NA, 4), 2, 1), bty = "n", cex = 0.8)
mtext("Want: points following the black line", side = 3,
      line = 0.3, cex = 0.75, col = "grey30")

par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)