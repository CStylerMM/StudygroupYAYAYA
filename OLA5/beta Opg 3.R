<<<<<<< HEAD
library(readr)
library(ordinal) 
library(dplyr)
library(ggplot2)
library(scales)
data <- read_csv2("/Users/idachristensen/Desktop/Skole/Dataanalyse/1. semester/StudygroupYAYAYA/Ida Rstudio Projekter/OLA 5/regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv")


# ============================================================
# OLA 5 - Opgave 3: Spørgeskema og Cumulative Link Models
# ============================================================

library(ordinal)   # clm() - Cumulative Link Models
library(dplyr)     # filter(), mutate(), select() m.m.
library(ggplot2)   # grafer

# ------------------------------------------------------------
# 0. Indlæs data
# ------------------------------------------------------------
# read.csv2 passer til danske filer (semikolon og decimalkomma)
data <- read.csv2("OLA5/regnskaber ola5.csv",
                  fileEncoding = "latin1",
                  check.names = FALSE)
# Hvor mange rækker og kolonner?
dim(data)

# Første kolonne er spørgsmålet - giv den et kort navn
names(data)[1] <- "svar"

# ============================================================
# 0. VÆLG DE KOLONNER, VI SKAL BRUGE
# ============================================================

# Vi bruger 2020-tal, fordi næsten alle 2021-tal mangler.
# select() vælger kolonner og giver dem samtidig korte navne.
df <- data %>%
  select(svar,
         balance   = `Balance 2020 (1.000 kr)`,
         afkast    = `Afkastningsgrad 2020 (%)`,
         soliditet = `Soliditetsgrad 2020 (%)`,
         ansatte   = `Antal ansatte Cvr-nr.`,
         likviditet  = `Likviditetsgrad 2020 (%)`,
         ek_forrent  = `Egenkapital forrentning 2020 (%)`,
         etab_dato   = Etableringsdato,
         branchekode = `Branchekode primær`)


#### --- Opgave 3.1 --- ####
# Bruge dplyr til at lave plot-df
spg_gruppering <- data |>
  mutate(svar = ifelse(svar %in% c("Dårlig", "Dårlige"), "Dårlige", svar)) |>
  group_by(svar) |>
  summarise(data = n())




"Meget gode", "Gode", "Neutrale"






# Fjerne ved ikke svar mulighed
spg_gruppering <- spg_gruppering[-6, ]

# Lave det om til procent
spg_gruppering$procent <- round((spg_gruppering$data / sum(spg_gruppering$data)) * 100)

# Sætte det op i et plot
ggplot(spg_gruppering, aes(x = reorder(svar, -procent), y = procent)) +
  geom_col(fill = "hotpink3") +
  geom_text(aes(label = paste0(procent, "%")), vjust = -0.5, size = 3) +
  theme_minimal() +
  scale_x_discrete(limits = c("Meget gode", "Gode", "Neutrale", "Dårlige", "Meget dårlige")) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Danske virksomheder ser overvejende positivt på lånemulighederne",
       x = "Anser lånemulighederne for",
       y = "Fordeling",
       caption = "Kilde: Fiktiv data & Egne beregninger")

#### --- Opgave 3.2 --- ####
# Hvilke variable? Alder(beregning, vi gør ikke mere ved den), Størrelse(klasser), 
# Soliditetsgraden(seneste), likviditetsgraden(seneste), log(balance)

colnames(data)
data_sub <- data[ ,c("svar", "Antal ansatte Cvr-nr.", "Etableringsdato", "Soliditetsgrad 2020 (%)",
                     "Likviditetsgrad 2020 (%)", "Balance 2020 (1.000 kr)", "Afkastningsgrad 2020 (%)")]

data_sub <- na.omit(data_sub) # Fjerner kun 10 rækker :))

# Lave alder
alderBr <- function(opført) {
  retval = 0
  if (opført > 0) {
    retval = 2026 - opført
  } else {
    retval = "NA"
  }
  return(retval)
}

# Lave kolonner med etableringsår, samt alder
data_sub$år <- as.numeric(gsub("^.{6}", "", data_sub$Etableringsdato))

data_sub$alder <- sapply(data_sub$år, alderBr)

# Lave klasser
find_klasse <- function(ansatte) {
  retval = 0
  if(ansatte >= 2 & ansatte <=10) {
    retval = "mikro"
  } else if (ansatte >= 11 & ansatte <= 50) {
    retval = "små"
  } else if (ansatte >= 51 & ansatte <= 250) {
    retval = "mellemstore"
  } else if (ansatte > 250) {
    retval = "store"
  } else {
    retval = "NA"
  }
  return(retval)
}

data_sub$virksomhedsklasse <- sapply(data_sub$`Antal ansatte Cvr-nr.`, find_klasse)

# CLM :))

data_sub$svar <- factor(data_sub$svar,
                        levels = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode"),
                        ordered = TRUE)

colnames(data_sub) <- c("svar", "Antal_ansatte_Cvr.nr", "Etableringsdato",
                        "Soliditetsgrad_2020", "Likviditetsgrad_2020", "Balance_2020",
                        "Afkastningsgrad_2020", "år", "alder", "virksomhedsklasse")


?clm

fml <- clm(svar ~ log(Balance_2020) + Antal_ansatte_Cvr.nr + Soliditetsgrad_2020 + Afkastningsgrad_2020, data = data_sub)
summary(fml)

colnames(data_sub)

?formula

table(data_sub$svar)
=======
spørgeskema <- read.csv2(
  "regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv",
  fileEncoding = "latin1"
)
install.packages("plumber")
?plumber
??plumber
>>>>>>> c43dfb1 (herdo)
