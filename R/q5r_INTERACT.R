# Question 8: Does precipitation explain forage yield beyond the
# warming treatment, and does its effect depend on the treatment?

season_start <- "04-01"   # rain window for the first harvest starts here

forage_y1 <- read.csv("data/Isaacson_Year 1 Forage Yield.csv")
forage_y2 <- read.csv("data/Isaacson_Year 2 Forage Yield.csv")

read_precip <- function(f) {
  d <- read.csv(f)
  date_col   <- grep("^date$", names(d), ignore.case = TRUE)[1]
  precip_col <- grep("^precip", names(d), ignore.case = TRUE)[1]
  data.frame(Date = d[[date_col]], Precip.in = d[[precip_col]])
}
precip <- rbind(
  read_precip("data/2036_18_YEAR=2020.csv"),
  read_precip("data/2036_18_YEAR=2021.csv"),
  read_precip("data/2036_18_YEAR=2022.csv")
)

to_date <- function(x) {
  d <- as.Date(x, format = "%m/%d/%Y")
  d[!is.na(d) & as.numeric(format(d, "%Y")) < 1900] <- NA
  miss <- is.na(d); d[miss] <- as.Date(x[miss], format = "%m/%d/%y")
  miss <- is.na(d); d[miss] <- as.Date(x[miss], format = "%Y-%m-%d")
  d
}

# ---- Daily rain ----
precip$date <- to_date(precip$Date)
precip$rain <- precip$Precip.in
precip$rain[precip$rain %in% c("T", "t")] <- 0        # trace amounts
precip$rain <- suppressWarnings(as.numeric(precip$rain))
precip <- precip[!is.na(precip$date), ]

# ---- Yield: one row per plot per harvest, with treatment ----
y1 <- data.frame(
  plot      = forage_y1$Plot,
  year      = 2021,
  date      = to_date(forage_y1$Date),
  treatment = c("Control", "Constant", "Fluctuating")[forage_y1$Trtno],
  yield     = forage_y1$alfalfa.g + forage_y1$ograss.g
)
y2 <- data.frame(
  plot      = forage_y2$Plot,
  year      = 2022,
  date      = to_date(forage_y2$Date),
  treatment = sub("[+-]weeds", "", forage_y2$Trt),
  yield     = forage_y2$alfalfa.g + forage_y2$ograss.g
)
yield_all <- rbind(y1, y2)
yield_all <- yield_all[!is.na(yield_all$yield), ]

# ---- Rain before each harvest (same windows as Q5) ----
harvests <- unique(yield_all[, c("year", "date")])
harvests <- harvests[order(harvests$date), ]
harvests$precip <- NA
for (i in seq_len(nrow(harvests))) {
  yr <- harvests$year[i]
  same_year <- harvests$date[harvests$year == yr]
  earlier   <- same_year[same_year < harvests$date[i]]
  start <- if (length(earlier) == 0) as.Date(paste0(yr, "-", season_start)) else max(earlier) + 1
  in_window <- precip$date >= start & precip$date <= harvests$date[i]
  harvests$precip[i] <- sum(precip$rain[in_window], na.rm = TRUE)
}
harvests   # check: should match your Q5 rain totals

# ---- Merge rain onto each plot-harvest ----
q8_data <- merge(yield_all, harvests, by = c("year", "date"))
q8_data$treatment <- factor(q8_data$treatment,
                            levels = c("Control", "Constant", "Fluctuating"))
q8_data$year <- factor(paste("Year", q8_data$year - 2020))

# Checks
table(q8_data$treatment, q8_data$date)
nrow(q8_data)

# ---- Exploratory plots ----
par(mfrow = c(1, 2))
boxplot(yield ~ treatment, data = q8_data, col = "grey85",
        main = "Yield by treatment", xlab = "",
        ylab = "Forage yield (g per 0.5 m²)")
hist(harvests$precip, breaks = 8, col = "skyblue",
     main = "Rain before each harvest", xlab = "Precipitation (in)")
par(mfrow = c(1, 1))

# Yield vs. rain, one line per treatment
cols <- c(Control = "grey40", Constant = "tomato", Fluctuating = "steelblue")
plot(jitter(q8_data$precip, 0.5), q8_data$yield, pch = 16,
     col = adjustcolor(cols[q8_data$treatment], 0.6),
     xlab = "Precipitation since previous harvest (in)",
     ylab = "Forage yield (g per 0.5 m²)",
     main = "Yield vs. precipitation by treatment")
for (tr in levels(q8_data$treatment)) {
  sub_d <- q8_data[q8_data$treatment == tr, ]
  abline(lm(yield ~ precip, data = sub_d), col = cols[tr], lwd = 2)
}
legend("topright", col = cols, lwd = 2, legend = names(cols), bty = "n")

# ---- Models (treatment entered first) ----
fit8_trt <- lm(yield ~ treatment, data = q8_data)            # treatment only
fit8_add <- lm(yield ~ treatment + precip, data = q8_data)   # + precipitation
fit8     <- lm(yield ~ treatment * precip, data = q8_data)   # + interaction

# Sequential ANOVA: treatment, then precip after treatment, then interaction
anova(fit8)

# Same tests as model comparisons
anova(fit8_trt, fit8_add)   # does rain add anything beyond treatment?
anova(fit8_add, fit8)       # does the rain slope differ by treatment?

summary(fit8)
summary(fit8_add)
confint(fit8_add)

# ---- Diagnostics ----
par(mfrow = c(1, 2))
plot(fit8_add, which = 1)
plot(fit8_add, which = 2)
par(mfrow = c(1, 1))

# ---- Remove the high-leverage harvest (Oct 1, 2021; 15.84 in), as in Q5 ----
# Confirm it is high leverage at this level too
h8 <- hatvalues(fit8_add)
tapply(h8, q8_data$date, mean)          # mean leverage per harvest
2 * length(coef(fit8_add)) / nrow(q8_data)   # cutoff 2(p+1)/n

q8_del <- q8_data[q8_data$date != as.Date("2021-10-01"), ]
nrow(q8_del)                            # should be 150

fit8_trt_d <- lm(yield ~ treatment, data = q8_del)
fit8_add_d <- lm(yield ~ treatment + precip, data = q8_del)
fit8_d     <- lm(yield ~ treatment * precip, data = q8_del)

anova(fit8_d)                    # sequential: treatment, precip, interaction
anova(fit8_trt_d, fit8_add_d)    # rain beyond treatment
anova(fit8_add_d, fit8_d)        # interaction
summary(fit8_add_d)

confint(fit8_d)

summary(fit8_d)
# Plot with and without the point
plot(jitter(q8_data$precip, 0.5), q8_data$yield, pch = 16,
     col = adjustcolor(cols[q8_data$treatment], 0.5),
     xlab = "Precipitation since previous harvest (in)",
     ylab = "Forage yield (g per 0.5 m²)",
     main = "Yield vs. precipitation (with and without Oct 1, 2021)")
abline(lm(yield ~ precip, data = q8_data), lwd = 2)
abline(lm(yield ~ precip, data = q8_del), lwd = 2, lty = 2)
legend("topright", lty = c(1, 2), lwd = 2, bty = "n",
       legend = c("All harvests", "Oct 1, 2021 removed"))

