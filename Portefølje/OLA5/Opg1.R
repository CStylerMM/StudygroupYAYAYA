# OLA 5 - Opgave 1

library(readr)
library(dplyr)
library(lubridate)
library(ggplot2)


#### Opgave 1.1 – Opstil en model for måling af aktivitet ####
#I skal designe en model for hvordan man kan indsamle data for kundernes adfærd i en retail-butik. Med
#inspiration fra https://sensourceinc.com/ skal I simulere «Threshold Customer Counting» (se deres video
#www.youtube.com/watch?v=i4ygI-oB7RQ). Censoren er en afstandssensor - HC SR04 - og den data gemmes i
#MySQL på jeres AWS-server. I skal lave en test i målestok 1:1 som viser en opstilling, hvor sensoren kan
#bruges til at registrere personaktivitet. I skal desuden finde en algoritme som kan oversætte registreret måling
#til registreret personaktivitet.

#KONKLUSION: Testen i indgangen på EK Lyngby d. 2. december kl. 15:30-16:15 gav 262 målinger med afstand og 59 passager.
#Algoritmen kalder 26 af passagerne en person (11 ind, 9 ud og 6 hvor retningen er ukendt).
#Algoritmen registrerede 26 personer, mens vi selv talte 37, altså ca. 70 %
#Koden til ESP8266 ligger i mappen Arduino. Data ligger i MySQL på AWS og er hentet ud som csv,
#så scriptet kan køres uden adgang til serveren

#hent_nyt = FALSE bruger de gemte csv-filer, så scriptet kan køres uden adgang til serveren
#sæt den til TRUE for at hente de nyeste data direkte fra MySQL på AWS
#det kræver en SSH-tunnel i Mac Terminal: ssh -i <nøgle.pem> -N -L 3307:127.0.0.1:3306 ubuntu@13.62.102.246
hent_nyt <- FALSE

if (hent_nyt) {
  library(DBI)
  library(RMariaDB)
  con <- dbConnect(MariaDB(),
                   dbname = "ola5",
                   host = "127.0.0.1",
                   port = 3307,
                   user = Sys.getenv("DB_USER"),
                   password = Sys.getenv("DB_PASS"))
  write_csv(dbGetQuery(con, "SELECT * FROM passages"), "Portefølje/OLA5/passages.csv")
  write_csv(dbGetQuery(con, "SELECT * FROM measurements"), "Portefølje/OLA5/measurements.csv")
  dbDisconnect(con)
}

#measured_at er millisekunder siden 1970. /1000 giver sekunder, som as_datetime forstår
#direction er 1 for ind og -1 for ud
df_passager <- read_csv("Portefølje/OLA5/passages.csv") %>%
  mutate(tid = as_datetime(measured_at / 1000, tz = "Europe/Copenhagen"),
         retning = case_when(direction ==  1 ~ "ind",
                             direction == -1 ~ "ud",
                             TRUE            ~ "ukendt"))

df_maalinger <- read_csv("Portefølje/OLA5/measurements.csv") %>%
  mutate(tid = as_datetime(measured_at / 1000, tz = "Europe/Copenhagen"))

#kun testen kl. 15:30-16:15
start <- ymd_hm("2026-12-02 15:30", tz = "Europe/Copenhagen")
slut  <- ymd_hm("2026-12-02 16:15", tz = "Europe/Copenhagen")

#kun målinger med ekko, ellers er distance_cm NA
df_maal <- df_maalinger %>%
  filter(tid >= start,
         tid <= slut,
         !is.na(distance_cm))

df_test <- df_passager %>%
  filter(tid >= start,
         tid <= slut,
         location != "test")

df_pers <- df_test %>%
  filter(person == 1)

#59 passager
nrow(df_test)
#26 personer
nrow(df_pers)
#11 ind, 9 ud og 6 ukendt
count(df_pers, retning)
#262 målinger med afstand
nrow(df_maal)

#KONKLUSION: Hver gang en person går forbi, falder afstanden fra døråbningen til personen. Stregerne viser, hvor algoritmen har fundet en person
ggplot() +
  geom_point(data = df_maal, aes(x = tid, y = distance_cm),
             color = "black", size = 2) +
  geom_vline(data = df_pers, aes(xintercept = tid, color = retning)) +
  scale_color_manual(values = c(ind = "green", ud = "red", ukendt = "pink")) +
  labs(title = "Sensoren fangede 26 af 37 personer i indgangen på EK Lyngby",
       subtitle = "Sorte punkter er målinger. Stregerne er personer, farvet efter retning",
       x = "Tid d. 2. december",
       y = "Afstand (cm)",
       color = "Retning",
       caption = "Kilde: egne målinger med HC-SR04, gemt i MySQL på AWS") +
  theme_classic()


#### Opgave 1.2 – Find en butik i Lyngby Storcenter som ville egne sig som testbutik ####

#KONKLUSION: Vi har løst 1.2 som vores egen test i indgangen på EK Lyngby i stedet for en butik i Lyngby Storcenter (se 1.1).
#Indgangen fungerer som en butiksdør: én åbning, hvor folk går ind og ud. En butik skal have en smal indgang, hvor folk går én ad gangen,
#fordi én HC-SR04 har svært ved at skille personer ad i grupper. Ingen kode i denne opgave
