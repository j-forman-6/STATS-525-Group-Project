# Question 7: Does average temperature explain forage yield beyond the
# warming treatment, and does its effect depend on the treatment?

forage_y1 <- read.csv("data/Isaacson_Year 1 Forage Yield.csv")
forage_y2 <- read.csv("data/Isaacson_Year 2 Forage Yield.csv")
temp_y1   <- read.csv("data/daily temp.2021.csv")
temp_y2   <- read.csv("data/daily temp.2022.csv")

# Date conversion that handles both 5/25/21 and 2022-05-25 formats
to_date <- function(x) {
  d <- as.Date(x, format = "%m/%d/%y")
  d[is.na(d)] <- as.Date(x[is.na(d)], format = "%Y-%m-%d")
  d
}

# ---- Yield and treatment per plot ----
y1 <- data.frame(
  plot      = forage_y1$Plot,
  year      = "Year 1",
  date      = to_date(forage_y1$Date),
  treatment = c("Control", "Constant", "Fluctuating")[forage_y1$Trtno],
  yield     = forage_y1$alfalfa.g + forage_y1$ograss.g
)
y2 <- data.frame(
  plot      = forage_y2$Plot,
  year      = "Year 2",
  date      = to_date(forage_y2$Date),
  treatment = sub("[+-]weeds", "", forage_y2$Trt),
  yield     = forage_y2$alfalfa.g + forage_y2$ograss.g
)
yield_all <- rbind(y1, y2)
yield_all <- yield_all[!is.na(yield_all$yield), ]

plot_yield <- aggregate(yield ~ plot + year + treatment, data = yield_all, FUN = mean)

# Growing-season window: April 1 through the last harvest of each year
season_start <- as.Date(c("Year 1" = "2021-04-01", "Year 2" = "2022-04-01"))
last_harvest <- tapply(yield_all$date, yield_all$year, max)

# ---- Temperature per plot ----
t1 <- data.frame(plot = temp_y1$plot, year = "Year 1",
                 date = to_date(temp_y1$Date), temp = temp_y1$dly.avg)
t2 <- data.frame(plot = temp_y2$plot, year = "Year 2",
                 date = to_date(temp_y2$Date), temp = temp_y2$dly.avg)
temp_all <- rbind(t1, t2)
temp_all <- temp_all[!is.na(temp_all$date) &
                       temp_all$date >= season_start[temp_all$year] &
                       temp_all$date <= as.Date(last_harvest[temp_all$year],
                                                origin = "1970-01-01"), ]
tapply(temp_all$date, temp_all$year, range)   # check the window

plot_temp <- aggregate(temp ~ plot + year, data = temp_all, FUN = mean)

# ---- Merge ----
q7_data <- merge(plot_yield, plot_temp, by = c("plot", "year"))
q7_data$treatment <- factor(q7_data$treatment,
                            levels = c("Control", "Constant", "Fluctuating"))

# Checks
table(q7_data$treatment, q7_data$year)            # plots per treatment and year
tapply(q7_data$temp, q7_data$treatment, range)    # temp range in each treatment

# ---- Exploratory plots ----
par(mfrow = c(1, 2))
boxplot(yield ~ treatment, data = q7_data, col = "grey85",
        main = "Yield by treatment", xlab = "",
        ylab = "Mean yield per harvest (g per 0.5 m²)")
boxplot(temp ~ treatment, data = q7_data, col = "tomato",
        main = "Average temperature by treatment", xlab = "",
        ylab = "Average daily temperature (°C)")
par(mfrow = c(1, 1))

# Yield vs. temperature, one line per treatment
cols <- c(Control = "grey40", Constant = "tomato", Fluctuating = "steelblue")
plot(q7_data$temp, q7_data$yield, pch = 16, col = cols[q7_data$treatment],
     xlab = "Average daily temperature (°C)",
     ylab = "Mean yield per harvest (g per 0.5 m²)",
     main = "Yield vs. temperature by treatment")
for (tr in levels(q7_data$treatment)) {
  sub_d <- q7_data[q7_data$treatment == tr, ]
  abline(lm(yield ~ temp, data = sub_d), col = cols[tr], lwd = 2)
}
legend("topright", col = cols, lwd = 2, legend = names(cols), bty = "n")

# ---- Models (treatment entered first) ----
fit7_trt <- lm(yield ~ treatment, data = q7_data)          # treatment only
fit7_add <- lm(yield ~ treatment + temp, data = q7_data)   # + temperature
fit7     <- lm(yield ~ treatment * temp, data = q7_data)   # + interaction

# Sequential ANOVA: treatment, then temp after treatment, then interaction
anova(fit7)

# Same tests as model comparisons
anova(fit7_trt, fit7_add)   # does temperature add anything beyond treatment?
anova(fit7_trt, fit7)
anova(fit7_add, fit7)       # does the temperature slope differ by treatment?

# Final model output
summary(fit7_add)
confint(fit7_add)

# ---- Diagnostics ----
par(mfrow = c(1, 2))
plot(fit7_add, which = 1)   # residuals vs. fitted
plot(fit7_add, which = 2)   # Q-Q plot
par(mfrow = c(1, 1))

