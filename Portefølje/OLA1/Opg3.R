# OLA 1 - Opgave 3
# Kør hele scriptet fra toppen i en frisk R-session (Ctrl+Shift+F10)
# Opgave 3 bruger ikke data, kun terningesimulering og en matrix

#3.1
#Lav et script (en funktion) i R-studio, der kan slå med 25.000 terninger. Hvor mange 5’ere har jeres terning
#slået? Hvad er sandsynligheden, givet jeres resultatet med de 25.000 terninger, for, at jeres script slår en
#5’er?

#definere vores terning
die <- 1:6

#laver en funktion der kan kaste terningen 25000 gange
#sample vælger tilfældige værdier af die x25000 gange, replace =T fordi tallene nulstilles (krukken) du ved

kast <- function() {
  die <- 1:6
  dice <- sample(die, size = 25000, replace = TRUE)
  return(dice)
}
kast <- kast()
length(kast) #Har vi kastet 25.000 gange? ja.
antal_femmere <- sum(kast==5) #summen af alle vores 5'ere
antal_femmere/length(kast)
sandsynlighed_5 <- antal_femmere/length(kast) #vores estimat af sandsynligheden for at få 0.16404 (Dette er svaret)
sandsynlig_die <- 1/6 #sandsynligheden for at slå alt på terningen.


#Opgave 3.2
#Lav et script (en funktion) i R-studio, der kan slå med 6 terninger og vise summen. Slå nu 10.000 gange med
#de 6 terninger og lav et barplot af jeres resultat. (hint: barplot kræver fx pakken ”ggplot2”). Forklar om jeres
#resultat giver mening i forhold til jeres funktion (hint: I bruger sample funktionen).

#definer 6 terninger

kast6 <- function() {
  die <- 1:6
  dice <- sample(die, size = 6, replace = TRUE)
  sum(dice)
}  

kast6()
#nu skal der slås 10.000 gange
mange_kast <- replicate(10000,kast6())
#barplot m resultat
library(ggplot2)
#tjekker lige at det fungerede
length(mange_kast)
head(mange_kast)
qplot(mange_kast, binwidth = 1, fill = I("lightgreen")) +
  labs(
    title = "Fordeling af summen ved kast med 6 terninger",
    subtitle = "10.000 gentagelser",
    x = "Sum af 6 terninger",
    y = "Antal kast med denne sum",
  ) +
  theme_minimal()


#Opgave 3.3
#Brug jeres script fra 3.2 og slå nu 1.000.000 gange med de 6 terninger. Lav igen et barplot og sammenlign
#med jeres plot fra 3.2.

roll6()
storkast <- replicate(1000000,roll6())
length(storkast)

#nu der slået 1 mil gange
#Nu kommer et barplot
qplot(storkast, binwidth = 1, fill = I("darkorange")) +
  labs(
    title = "Fordeling af summen ved kast med 6 terninger",
    subtitle = "1.000.000 gentagelser",
    x = "Sum af 6 terninger",
    y = "Antal kast med denne sum",
  ) +
  theme_minimal()

#opgave 3.4
#Lav et script i R-studio, der viser en tilfældigt opstillet række af tallene 1, 2, 3, 5, 6. Lav en matrix med to
#kolonner og fem rækker, hvor den første kolonne skal være tallene 2 til 6 og den anden kolonne skal være
#jeres tilfældige række af tallene 1, 2, 3, 5, 6. (hint: Google funktionen cbind(), der sætter lige lange kolonner
#                                                 sammen i en matrix).

#Vi definere kolonne
kolonne <- 2:6
#Vi definere en tilfældig række
tilraek <- sample(c(1,2,3,5,6),replace=FALSE)
tilraek

#vi laver en matrix
cbind(kolonne,tilraek)
matrix1 <- cbind(kolonne,tilraek)
saveRDS()
