# Question 5: How is forage yield associated with precipitation
# during the growing season?
# Yield is dry biomass in grams per 0.5 m^2 (alfalfa + orchardgrass)

# Start of the growing season, used for the window before the first harvest
season_start <- "04-01"   # month-day; change if needed

forage_y1 <- read.csv("data/Isaacson_Year 1 Forage Yield.csv")
forage_y2 <- read.csv("data/Isaacson_Year 2 Forage Yield.csv")

# The weather files may capitalize column names differently,
# so find the date and precipitation columns by name pattern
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

# Date conversion that handles 5/25/2021, 5/25/21, and 2021-05-25
to_date <- function(x) {
  d <- as.Date(x, format = "%m/%d/%Y")
  d[!is.na(d) & as.numeric(format(d, "%Y")) < 1900] <- NA
  miss <- is.na(d); d[miss] <- as.Date(x[miss], format = "%m/%d/%y")
  miss <- is.na(d); d[miss] <- as.Date(x[miss], format = "%Y-%m-%d")
  d
}

# ---- Precipitation: daily values ----
precip$date <- to_date(precip$Date)
precip$rain <- precip$Precip.in
precip$rain[precip$rain %in% c("T", "t")] <- 0        # trace amounts
precip$rain <- suppressWarnings(as.numeric(precip$rain))
precip <- precip[!is.na(precip$date), ]

# Check: days with missing precipitation, and the date range covered
sum(is.na(precip$rain))
range(precip$date)

# ---- Yield: one row per plot per harvest ----
y1 <- data.frame(year = 2021, date = to_date(forage_y1$Date),
                 yield = forage_y1$alfalfa.g + forage_y1$ograss.g)
y2 <- data.frame(year = 2022, date = to_date(forage_y2$Date),
                 yield = forage_y2$alfalfa.g + forage_y2$ograss.g)
yield_all <- rbind(y1, y2)
yield_all <- yield_all[!is.na(yield_all$yield), ]

# Mean yield at each harvest
harvests <- aggregate(yield ~ year + date, data = yield_all, FUN = mean)
harvests <- harvests[order(harvests$date), ]

# ---- Precipitation before each harvest ----
harvests$precip <- NA
for (i in seq_len(nrow(harvests))) {
  yr <- harvests$year[i]
  same_year <- harvests$date[harvests$year == yr]
  earlier   <- same_year[same_year < harvests$date[i]]
  
  start <- if (length(earlier) == 0) {
    as.Date(paste0(yr, "-", season_start))
  } else {
    max(earlier) + 1
  }
  
  in_window <- precip$date >= start & precip$date <= harvests$date[i]
  harvests$precip[i] <- sum(precip$rain[in_window], na.rm = TRUE)
}

harvests$year <- factor(paste("Year", harvests$year - 2020))
q5_data <- harvests

# Check: each harvest, its mean yield, and the rain before it
q5_data

# ---- Exploratory plots ----
par(mfrow = c(1, 3))

hist(yield_all$yield, breaks = 20, col = "grey85",
     main = "Distribution of forage yield",
     xlab = "Forage yield per plot (g per 0.5 m²)")
hist(q5_data$precip, breaks = 8, col = "skyblue",
     main = "Precipitation before each harvest",
     xlab = "Precipitation (in)")

plot(q5_data$precip, q5_data$yield, pch = 16, cex = 1.3,
     col = ifelse(q5_data$year == "Year 1", "grey40", "steelblue"),
     xlab = "Precipitation since previous harvest (in)",
     ylab = "Mean yield at harvest (g per 0.5 m²)",
     main = "Yield vs. precipitation")
legend("topright", pch = 16, col = c("grey40", "steelblue"),
       legend = c("Year 1", "Year 2"), bty = "n")

par(mfrow = c(1, 1))

# ---- Simple linear regression ----
fit5 <- lm(yield ~ precip, data = q5_data)
summary(fit5)

plot(q5_data$precip, q5_data$yield, pch = 16,
     xlab = "Precipitation since previous harvest (in)",
     ylab = "Mean yield at harvest (g per 0.5 m²)",
     main = "Yield vs. precipitation")
abline(fit5, col = "steelblue", lwd = 2)

# ---- Manual calculations (should match summary(fit5)) ----
x <- q5_data$precip
y <- q5_data$yield
n <- length(x)
xbar <- mean(x)
ybar <- mean(y)

Sxx <- sum((x - xbar)^2)
beta1_hat <- sum((x - xbar) * (y - ybar)) / Sxx
beta0_hat <- ybar - beta1_hat * xbar

yhat <- beta0_hat + beta1_hat * x
SSE  <- sum((y - yhat)^2)
MSE  <- SSE / (n - 2)
SEbeta1hat <- sqrt(MSE / Sxx)

t_stat  <- beta1_hat / SEbeta1hat
p_value <- 2 * pt(-abs(t_stat), df = n - 2)

c(beta0 = beta0_hat, beta1 = beta1_hat, SE_beta1 = SEbeta1hat,
  t = t_stat, p = p_value)

<<<<<<< HEAD







q5_trim <- q5_data[-nrow(q5_data), ]    # drop the last row

q5_data[nrow(q5_data), ]                # check which point was removed

fit_trim <- lm(yield ~ precip, data = q5_trim)

plot(q5_trim$precip, q5_trim$yield, pch = 16, cex = 1.3,
     col = ifelse(q5_trim$year == "Year 1", "grey40", "steelblue"),
     xlab = "Precipitation since previous harvest (in)",
     ylab = "Mean yield at harvest (g per 0.5 m²)",
     main = "Yield vs. precipitation (last point removed)")
abline(fit_trim, col = "steelblue", lwd = 2)
legend("topright", pch = 16, col = c("grey40", "steelblue"),
       legend = c("Year 1", "Year 2"), bty = "n")

summary(fit_trim)



fit_mlr <- lm(yield ~ precip + year, data = q5_data)

X <- model.matrix(fit_mlr)
y <- q5_data$yield
H <- X %*% solve(t(X) %*% X) %*% t(X)
h <- diag(H)

n <- nrow(X)                  # 8
p <- ncol(X) - 1              # 2 predictors, no intercept

i <- which.min(abs(q5_data$precip - 16))
q5_data[i, ]                  # confirm this is the point

# Residuals from the H matrix
e   <- as.vector((diag(n) - H) %*% y)
SSE <- sum(e^2)

# Studentized deleted residual
t_del <- e[i] * sqrt((n - p - 2) / (SSE * (1 - h[i]) - e[i]^2))

# Bonferroni cutoff, alpha = 0.05
t_cut <- qt(1 - 0.05 / (2 * n), df = n - p - 2)

cat("Deleted residual t:", t_del, "\n")
cat("Cutoff:", t_cut, "\n")
cat("Outlier in y?", abs(t_del) > t_cut, "\n")

# Check: should match t_del
rstudent(fit_mlr)[i]




X <- model.matrix(fit_mlr)
H <- X %*% solve(t(X) %*% X) %*% t(X)
cat("Manual h_ii:", H[i, i], "\n")   # should match hatvalues()

# Leverage check
h <- hatvalues(fit_mlr)       # all leverage values h_ii
h_i <- h[i]                   # leverage of the flagged point
h_cut <- 2 * (p+1) / n            # common cutoff: 2p/n

cat("Leverage h_ii:", h_i, "\n")
cat("Cutoff 2p+1/n:", h_cut, "\n")
cat("High leverage?", h_i > h_cut, "\n")




plot(q5_data$precip, q5_data$yield, pch = 16, cex = 1.3,
     col = ifelse(q5_data$year == "Year 1", "grey40", "steelblue"),
     xlab = "Precipitation since previous harvest (in)",
     ylab = "Mean yield at harvest (g per 0.5 m²)",
     main = "Yield vs. precipitation")

# circle the outlier
points(q5_data$precip[i], q5_data$yield[i], cex = 2.5, col = "red")

# fitted line using all points (both years combined)
fit_all <- lm(yield ~ precip, data = q5_data)
abline(fit_all, col = "black", lwd = 2)

# fitted line without the outlier (dashed)
fit_all_del <- lm(yield ~ precip, data = q5_data[-i, ])
abline(fit_all_del, col = "black", lwd = 2, lty = 2)

legend("topright", pch = c(16, 16, NA, NA), lty = c(NA, NA, 1, 2),
       col = c("grey40", "steelblue", "black", "black"),
       legend = c("Year 1", "Year 2", "Fit with all data", "Fit without outlier"),
       bty = "n")






# ---- ANOVA table: simple regression without the high-leverage point ----
q5_del  <- q5_data[-i, ]
fit_del <- lm(yield ~ precip, data = q5_del)

anova(fit_del)   # built-in version: precip and Residuals rows

# Manual version with a Total row (new variable names, because
# x, y and n were overwritten earlier in the script)
xd <- q5_del$precip
yd <- q5_del$yield
nd <- length(xd)

Sxx_d  <- sum((xd - mean(xd))^2)
b1_d   <- sum((xd - mean(xd)) * (yd - mean(yd))) / Sxx_d
b0_d   <- mean(yd) - b1_d * mean(xd)
yhat_d <- b0_d + b1_d * xd

SSR  <- sum((yhat_d - mean(yd))^2)
SSE  <- sum((yd - yhat_d)^2)
SSTO <- sum((yd - mean(yd))^2)

df_reg <- 1
df_err <- nd - 2
MSR <- SSR / df_reg
MSE <- SSE / df_err
Fstat <- MSR / MSE
p_F   <- pf(Fstat, df_reg, df_err, lower.tail = FALSE)

anova_tab <- data.frame(
  Source = c("Regression (precip)", "Error", "Total"),
  df     = c(df_reg, df_err, nd - 1),
  SS     = c(SSR, SSE, SSTO),
  MS     = c(MSR, MSE, NA),
  F      = c(Fstat, NA, NA),
  p      = c(p_F, NA, NA)
)

knitr::kable(anova_tab, digits = 3, row.names = FALSE,
             caption = "ANOVA of mean forage yield by precipitation before harvest (high-leverage point removed, n = 7)")

# Checks: F should equal the squared slope t value from summary(fit_del),
# and the p-value should match the slope's p-value
summary(fit_del)$coefficients["precip", "t value"]^2
Fstat


confint(fit5)

