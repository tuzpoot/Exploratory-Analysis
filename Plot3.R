library(dplyr)
library(lubridate)

Household <- household_power_consumption %>%
  mutate(Date = dmy(Date))   # dmy = día-mes-año
House_filtered <- Household %>%
  filter(Date %in% as.Date(c("2007-02-01", "2007-02-02")))
df <- House_filtered %>%
  mutate(Global_active_power = as.numeric(Global_active_power))

## PLOT 3
# Convertir las columnas 'Date' y 'Time' al formato fecha-hora adecuado
df$datetime <- as.POSIXct(
  paste(df$Date, df$Time),
  format = "%Y-%m-%d %H:%M:%S"
)


Sys.setlocale("LC_TIME", "C") # Usamos "C" o "English" para asegurar etiquetas de día cortas (Thu, Fri, Sat)

# Determinamos el límite del eje Y
df$Sub_metering_1 <- as.numeric(df$Sub_metering_1)
df$Sub_metering_2 <- as.numeric(df$Sub_metering_2)
df$Sub_metering_3 <- as.numeric(df$Sub_metering_3)

max_y <- max(df$Sub_metering_1, df$Sub_metering_2, df$Sub_metering_3, na.rm = TRUE)

# Iniciamos el gráfico con Sub_metering_1 (negro)
plot(df$datetime,
     df$Sub_metering_1,
     type = "l", # Traza líneas
     col = "black", # Color de la primera línea
     xlab = "", # Sin etiqueta en el eje X
     ylab = "Energy sub metering", # Etiqueta en el eje Y
     ylim = c(0, max_y), # Establece el rango del eje Y
     xaxt = "n") # Oculta el eje X predeterminado

# Añadimos las otras dos series de submedición
lines(df$datetime,
      df$Sub_metering_2,
      col = "red") # Sub_metering_2 en rojo

lines(df$datetime,
      df$Sub_metering_3,
      col = "blue") # Sub_metering_3 en azul

# Configuramos el eje X para mostrar los días de la semana
axis.POSIXct(1, # El eje 1 es el eje X
             at = seq(min(df$datetime), max(df$datetime), by = "day"),
             format = "%a") # Muestra la abreviatura del día de la semana (e.g., Thu, Fri, Sat)

# Añadimos leyenda
legend("topright",
       legend = c("Sub_metering_1", "Sub_metering_2", "Sub_metering_3"),
       col = c("black", "red", "blue"),
       lty = 1, # Tipo de línea (sólida)
       lwd = 1) # Ancho de la línea

# Guardamos el gráfico
dev.copy(png, file="plot3.png", width=480, height=480)
dev.off()