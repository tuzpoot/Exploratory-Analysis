library(dplyr)
library(lubridate)

Household <- household_power_consumption %>%
  mutate(Date = dmy(Date))   # dmy = día-mes-año
House_filtered <- Household %>%
  filter(Date %in% as.Date(c("2007-02-01", "2007-02-02")))
df <- House_filtered %>%
  mutate(Global_active_power = as.numeric(Global_active_power))

## PLOT 2
# Convertir la columna 'days' al formato fecha-hora adecuado
df$datetime <- as.POSIXct(
  paste(df$Date, df$Time),
  format = "%Y-%m-%d %H:%M:%S"
)

Sys.setlocale("LC_TIME", "English")

plot(df$datetime,
     df$Global_active_power,
     type = "l",
     xlab = "",
     ylab = "Global Active Power (kilowatts)",
     xaxt = "n")

axis.POSIXct(1,
             at = seq(min(df$datetime), max(df$datetime), by = "day"),
             format = "%a")   # Thu, Fri, Sat

dev.copy(png, file="plot2.png", width=480, height=480)
dev.off()
