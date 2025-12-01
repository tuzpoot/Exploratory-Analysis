library(dplyr)
library(lubridate)

Household <- household_power_consumption %>%
  mutate(Date = dmy(Date)) # dmy = día-mes-año
House_filtered <- Household %>%
  filter(Date %in% as.Date(c("2007-02-01", "2007-02-02")))

df <- House_filtered %>%
  mutate(Global_active_power = as.numeric(Global_active_power),
         Global_reactive_power = as.numeric(Global_reactive_power),
         Voltage = as.numeric(Voltage),
         Sub_metering_1 = as.numeric(Sub_metering_1),
         Sub_metering_2 = as.numeric(Sub_metering_2),
         Sub_metering_3 = as.numeric(Sub_metering_3)) %>% 
  
  mutate(datetime = as.POSIXct(paste(Date, Time), format = "%Y-%m-%d %H:%M:%S"))

## PLOT 4
# Preparación de la Columna de Tiempo y Configuración
# Configuración del idioma para el eje X (días de la semana)
Sys.setlocale("LC_TIME", "C") 

# Iniciamos la captura del gráfico en PNG
# Define el tamaño total de la imagen (480x480)
png(file="plot4.png", width=480, height=480)

par(mfrow = c(2, 2), mar = c(4, 4, 2, 1), oma = c(0, 0, 1, 0))

# Gráfico 1: Global Active Power (Esquina superior Izquierda)

plot(df$datetime,
     df$Global_active_power,
     type = "l",
     xlab = "",
     ylab = "Global Active Power (kilowatts)",
     xaxt = "n")

# Configuración del eje X
axis.POSIXct(1,
             at = seq(min(df$datetime), max(df$datetime), by = "day"),
             format = "%a")

# Gráfico 2: Voltage (Esquina superior Derecha)

plot(df$datetime,
     df$Voltage,
     type = "l",
     xlab = "datetime", # Se pide 'datetime' en la parte inferior
     ylab = "Voltage",
     xaxt = "n")

# Configuración del eje X
axis.POSIXct(1,
             at = seq(min(df$datetime), max(df$datetime), by = "day"),
             format = "%a")


# Gráfico 3: Energy sub metering (Esquina inferior Izquierda)
max_sub_metering <- max(c(df$Sub_metering_1, df$Sub_metering_2, df$Sub_metering_3), na.rm = TRUE)
if (max_sub_metering < 1) { max_sub_metering <- 40 }

# Iniciamos el gráfico con Sub_metering_1 (negro)
plot(df$datetime,
     df$Sub_metering_1,
     type = "l",
     col = "black",
     xlab = "",
     ylab = "Energy sub metering",
     ylim = c(0, max_sub_metering),
     xaxt = "n")

# Añadimos las otras dos series
lines(df$datetime, df$Sub_metering_2, col = "red")
lines(df$datetime, df$Sub_metering_3, col = "blue")

# Configuración del eje X
axis.POSIXct(1,
             at = seq(min(df$datetime), max(df$datetime), by = "day"),
             format = "%a")

# Añadimos leyenda
legend("topright",
       legend = c("Sub_metering_1", "Sub_metering_2", "Sub_metering_3"),
       col = c("black", "red", "blue"),
       lty = 1, # Tipo de línea
       lwd = 1, # Ancho de línea
       bty = "n") # Oculta la caja de la leyenda (box type = none)


# Gráfico 4: Global Reactive Power (Esquina inferior Derecha)

plot(df$datetime,
     df$Global_reactive_power,
     type = "l",
     xlab = "datetime", # Se pide 'datetime' en la parte inferior
     ylab = "Global_reactive_power",
     xaxt = "n")

# Configuración del eje X
axis.POSIXct(1,
             at = seq(min(df$datetime), max(df$datetime), by = "day"),
             format = "%a")

# Finalizamos y Guardamos

# Cierra el dispositivo gráfico (guarda el archivo PNG)
dev.off()