

library(dplyr)
library(lubridate)

Household <- household_power_consumption %>%
  mutate(Date = dmy(Date))   # dmy = día-mes-año
House_filtered <- Household %>%
  filter(Date %in% as.Date(c("2007-02-01", "2007-02-02")))
df <- House_filtered %>%
  mutate(Global_active_power = as.numeric(Global_active_power))

## PLOT 1
hist(df$Global_active_power, col = "red", main = paste("Global Active Power"),
     xlab = "Global Active Power (kilowatts)")
dev.copy(png, file="plot1.png", width=480, height=480)
dev.off()

