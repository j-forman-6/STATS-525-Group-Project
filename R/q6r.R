# Question 6: Does the effect of precipitation on forage yield
# depend on the timing of harvest?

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
precip$rain[precip$rain %in% c("T", "t")] <- 0
precip$rain <- suppressWarnings(as.numeric(precip$rain))
precip$rain[is.na(precip$rain)] <- 0

# ---- Mean yield at each harvest ----
yield_all <- rbind(
  data.frame(year = "Year 1", date = to_date(forage_y1$Date),
             yield = forage_y1$alfalfa.g + forage_y1$ograss.g),
  data.frame(year = "Year 2", date = to_date(forage_y2$Date),
             yield = forage_y2$alfalfa.g + forage_y2$ograss.g)
)
yield_all <- yield_all[!is.na(yield_all$yield), ]
q6_data <- aggregate(yield ~ year + date, data = yield_all, FUN = mean)
q6_data <- q6_data[order(q6_data$year, q6_data$date), ]

# ---- Rain since previous harvest (from April 1 for the first) ----
q6_data$rain <- NA
for (yr in unique(q6_data$year)) {
  idx <- which(q6_data$year == yr)
  for (k in seq_along(idx)) {
    end   <- q6_data$date[idx[k]]
    start <- if (k == 1) as.Date(paste0(format(end, "%Y"), "-", season_start)) - 1
    else q6_data$date[idx[k - 1]]
    q6_data$rain[idx[k]] <- sum(precip$rain[precip$date > start &
                                              precip$date <= end])
  }
}

# ---- Timing measures ----
q6_data$harvest_num <- ave(as.numeric(q6_data$date), q6_data$year, FUN = seq_along)
q6_data$doy <- as.numeric(format(q6_data$date, "%j"))

# 1. Which harvests are the high-rain points?
q6_data[order(-q6_data$rain), ]

# 2. Plot labeled by harvest date, colored by year
plot(q6_data$rain, q6_data$yield, pch = 19,
     col = ifelse(q6_data$year == "Year 1", "steelblue", "darkorange"),
     xlab = "Rain since previous harvest (in)",
     ylab = "Mean yield (g per 0.5 m^2)",
     main = "Q6: Yield vs. rain by harvest date")
text(q6_data$rain, q6_data$yield,
     labels = format(q6_data$date, "%b %d"), pos = 3, cex = 0.8)
legend("topleft", c("Year 1", "Year 2"), pch = 19,
       col = c("steelblue", "darkorange"))

# 3. Is rain confounded with timing?
cor(q6_data$rain, q6_data$doy)
cor(q6_data$rain, q6_data$harvest_num)

# 4. Interaction model
fit6_add <- lm(yield ~ rain + doy, data = q6_data)
fit6     <- lm(yield ~ rain * doy, data = q6_data)
summary(fit6)          # rain:doy row = interaction test
anova(fit6_add, fit6)  # does the interaction add anything?