#Auslesen
data.frame=read.csv("bike_sharing_data_(with_NAs).csv")
#Ausfiltern Gruppe 18
data.group=data.frame[data.frame$group==18,]
colnames(data.group)

#Check ob es wirklich geklappt hat frame vs.group
nrow(data.frame)
nrow(data.group)

summary(data.group)
#Welche Daten sind nicht Ausgefüllt?
colSums(is.na(data.group))

#NA. mit Mittelwert füllen 
data.group$windspeed[is.na(data.group$windspeed)] = mean(data.group$windspeed, na.rm=TRUE)
data.group$precipitation[is.na(data.group$precipitation)] = mean(data.group$precipitation, na.rm=TRUE)
data.group$min_temperature[is.na(data.group$min_temperature)] = mean(data.group$min_temperature, na.rm=TRUE)
data.group$average_temperature[is.na(data.group$average_temperature)] = mean(data.group$average_temperature, na.rm=TRUE)
data.group$max_temperature[is.na(data.group$max_temperature)] = mean(data.group$max_temperature, na.rm=TRUE)
#Median für Count
data.group$count[is.na(data.group$count)] = median(data.group$count, na.rm=TRUE)


#Anomalie 

install.packages("ggplot2")
install.packages("plotly")
library(ggplot2)
library(plotly)

data.group$min_temperature     = (data.group$min_temperature - 32) * 5/9
data.group$average_temperature = (data.group$average_temperature - 32) * 5/9
data.group$max_temperature     = (data.group$max_temperature - 32) * 5/9


plot_ly(data = data.group, x = ~count, y = ~average_temperature, type = "scatter", mode = "markers")

ggplot(data.group, aes(x = average_temperature, y = count)) +
  xlab("Mittlere Temperatur (in Celsius)") +
  ylab("Anzahl ausgeliehener Fahrräder") +
  ggtitle("Zusammenhang zwischen mittlerer Temperatur und Fahrradausleihen")+
geom_point(alpha=0.6)


ggplot(data.group, aes(x = precipitation, y = count)) +
  xlab("Niederschlag (mm)") +
  ylab("Anzahl ausgeliehener Fahrräder") +
  ggtitle("Zusammenhang zwischen Niederschlag und Fahrradausleihen")+
  geom_point(alpha=0.6)

data.group$windspeed <- data.group$windspeed * 1.60934#####nicht mehr als einmal ausführen

ggplot(data.group, aes(x = windspeed, y = count)) +
  xlab("Windgeschwindigkeit (Kilometer pro Stunde)") +
  ylab("Anzahl ausgeliehener Fahrräder") +
  ggtitle("Zusammenhang zwischen Windgeschwindigkeit und Fahrradausleihen")+
  geom_point(alpha=0.6)


ggplot(data.group, aes(x = day_of_year, y = count)) +
  xlab("Tag des Jahres") +
  ylab("Anzahl ausgeliehener Fahrräder") +
  ggtitle("Zusammenhang zwischen Tag des Jahres und Fahrradausleihen")+
  geom_point(alpha=0.6)



#---------------------------------
  #zusammenhang Regen und kein Regen
#-------------------------------------


##Wetterzustand definieren 
regen= subset(data.group, precipitation > 0)
kregen=  subset(data.group, precipitation == 0)


library(ggplot2)
#regen: mittlere Temperatur und Ausleihen 
ggplot(regen, aes(x = average_temperature, y = count)) +
      xlab("Mittlere Temperatur (in Celsius)") +
      ylab("Anzahl ausgeliehener Fahrräder") +
      ggtitle("Fahrradausleihen mit Regen")+
      geom_point(alpha=0.6)+
      theme_bw()
    
  
#kein Regen: mittlere Temperatur und Ausleihen (mit lm)
ggplot(kregen, aes(x = average_temperature, y = count)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Fahrradausleihen ohne Regen",
    x = "Mittlere Temperatur (°C)",
    y = "Anzahl ausgeliehener Fahrräder"
  )
#kein Regen Endergebnis 
ggplot(kregen, aes(x = average_temperature, y = count)) +
  xlab("Mittlere Temperatur (in Celsius)") +
  ylab("Anzahl ausgeliehener Fahrräder") +
  ggtitle("Fahrradausleihen ohne Regen")+
  geom_point(alpha=0.6)+
  theme_bw()


#für einen besseren Zusammenhang(nicht gefordert)
mean(kregen$count)
mean(regen$count)


#----------------------
#Verteilung Visualisieren
#-----------------------------
ggplot(data.group, aes(x = count)) +
  geom_histogram(bins = 25, fill = "#b2df8a", color = "black") +
    ggtitle("Verteilung der Ausleihen")+
    xlab ("Anzahl der ausgeliehenden Fahrräder")+
    ylab ("Häufigkeit")+
  theme_bw()


ggplot(data.group, aes(x = average_temperature)) +
  geom_histogram(bins = 25, fill = "#b2df8a", color = "black") +
  ggtitle("Verteilung der mittleren Temperatur")+
  xlab ("Temperatur (in Celsius)")+
  ylab ("Häufigkeit")+
  theme_bw()



ggplot(data.group, aes(x = count)) +
  geom_histogram(bins = 25, fill = "#b2df8a", color = "black") +
  ggtitle("Verteilung der Ausleihen")+
  xlab ("Anzahl der ausgeliehenden Fahrräder")+
  ylab ("Häufigkeit")+
  theme_bw()


ggplot(data.group, aes(x =precipitation)) +
  geom_histogram(bins = 25, fill = "#b2df8a", color = "black") +
  ggtitle("Verteilung der Niederschlagsmenge")+
  xlab ("Niederschlag")+
  ylab ("Häufigkeit")+
  theme_bw()


ggplot(data.group, aes(x =windspeed)) +
  geom_histogram(bins = 25, fill = "#b2df8a", color = "black") +
  ggtitle("Verteilung der Windgeschwindigkeit")+
  xlab ("Windgeschwindigkeit (Kilometer pro Stunde)")+
  ylab ("Häufigkeit")+
  theme_bw()




library(ggplot2)

# ----------------------------
# Jahreszeit 
# -------------------------

data.group$season <- NA

data.group$season[data.group$month_of_year %in% c(12,1,2)] <- "Winter"
data.group$season[data.group$month_of_year %in% c(3,4,5)]  <- "Frühling"
data.group$season[data.group$month_of_year %in% c(6,7,8)]  <- "Sommer"
data.group$season[data.group$month_of_year %in% c(9,10,11)]<- "Herbst"

#speichern (schönere Reihenfolge)
data.group$season <- factor(data.group$season,
                            levels = c("Winter","Frühling","Sommer","Herbst"))


# -----------------------------
# Plot der Verteilungen
# -------------------------

ggplot(data.group, aes(x = count, fill = season)) +
  geom_density(alpha = 0.4) +
  scale_fill_manual(values = c("#b2df8a", "#33a02c", "#a6cee3", "#1f78b4")) +
  labs(title = "Verteilung der Ausleihzahlen nach Jahreszeit",
       x = "Anzahl ausgeliehener Fahrräder",
       y = "Dichte",
       fill = "Jahreszeiten") +
  theme_bw()



#----------------------------------
#3D Scatterplot
#----------------------------------


library(plotly)

plot_ly(
  data = data.group,
  x = ~average_temperature,
  y = ~windspeed,
  z = ~count,
  type = "scatter3d",
  mode = "markers",
  color = ~count,
  colors = c("#e41a1c","#377eb8","#4daf4a","#984ea3"),
  marker = list(size = 3)   #kleinere Punkte
) %>%
  layout(
    title = "Fahrradausleihen",
    scene = list(
      xaxis = list(title = "Temperatur (°C)"),
      yaxis = list(title = "Windgeschwindigkeit (km/h)"),
      zaxis = list(title = "Ausleihzahlen")
    )
  )
##Ende Abgabe
