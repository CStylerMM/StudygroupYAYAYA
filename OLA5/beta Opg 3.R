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
# data <- read.csv2("OLA5/regnskaber ola5.csv",
                  # fileEncoding = "latin1",
                  # check.names = FALSE)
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
spg_gruppering <- df |>
  group_by(svar) |>
  summarise(df = n())

names(spg_gruppering)[2] <- "data"

# Samle Dårlig og dårlige i en kategori
spg_gruppering[2, 2] <- spg_gruppering[1, 2] + spg_gruppering[2, 2]

# Fjerne ikke brugbare rækker, overskydende dårlig og ved ikke kategori
spg_gruppering <- spg_gruppering[- 1, ]

# Lave det om til procent
spg_gruppering$procent <- round((spg_gruppering$data / sum(spg_gruppering$data)) * 100)

# Sætte det op i et plot
ggplot(spg_gruppering, aes(x = svar, y = procent, fill = svar)) +
  geom_col() +
  geom_text(aes(label = paste0(procent, "%")), vjust = -0.5, size = 5) +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        plot.subtitle = element_text(size = 15),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(angle = 0, vjust = 1, size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode", "Gode", "Neutrale", "Dårlige", "Meget dårlige", "Ved ikke")) +
  scale_fill_manual(values = c("Meget gode" = "pink",
                               "Gode" = "palevioletred3",
                               "Neutrale" = "pink",
                               "Dårlige" = "pink",
                               "Meget dårlige" = "pink",
                               "Ved ikke" = "lightgrey")) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Danske virksomheder ser overvejende positivt på lånemulighederne",
       subtitle = "Fordeling af svarende i procent",
       x = "Anser lånemulighederne for",
       y = "Pct.",
       caption = "Kilde: Fiktiv data & Egne beregninger")


#### --- Opgave 3.2 --- ####
# Hvilke variable? Alder(beregning, vi gør ikke mere ved den), Størrelse(klasser), 
# Soliditetsgraden(seneste), likviditetsgraden(seneste), log(balance)

colnames(df)
data_sub <- df[ ,c("svar", "ansatte", "etab_dato", "soliditet",
                     "likviditet", "balance", "afkast")]

data_sub <- na.omit(data_sub) # Fjerner kun 10 rækker :))

# Overskrive Dårlig med dårlige, og fjerne "Ved ikke"
data_sub[data_sub$svar == "Dårlig", 1] <- "Dårlige"
data_sub <- data_sub[!(data_sub$svar == "Ved ikke"), ]


unique(data_sub$svar)
table(data_sub$svar)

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
data_sub$år <- as.numeric(gsub("^.{6}", "", data_sub$etab_dato))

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

data_sub$virksomhedsklasse <- sapply(data_sub$ansatte, find_klasse)

# CLM :))

data_sub$svar <- factor(data_sub$svar,
                        levels = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode"),
                        ordered = TRUE)

cor(data_sub$balance, data_sub$ansatte) 
# Høj korrelation, måske en rygdækning til fravalg g. multikul

fml <- clm(svar ~ log(balance) + soliditet + afkast, data = data_sub)
summary(fml)

#### --- Opgave 3.3 --- ####
# Lave en log kolonne
data_sub$logBalance <- log(data_sub$balance)

#Subsette et plot datasæt med 3 kategorier
plot_data_logBalance <- data_sub
plot_data_logBalance$svar <- as.character(plot_data_logBalance$svar) # Ellers kan den ikke overwrite det

# Samle negativt
plot_data_logBalance[plot_data_logBalance$svar == "Meget dårlige", 1] <- "Meget dårlige/dårlige"
plot_data_logBalance[plot_data_logBalance$svar == "Dårlige", 1] <- "Meget dårlige/dårlige"

# Samle positivt
plot_data_logBalance[plot_data_logBalance$svar == "Meget gode", 1] <- "Meget gode/gode"
plot_data_logBalance[plot_data_logBalance$svar == "Gode", 1] <- "Meget gode/gode"

# Plotte det
ggplot(plot_data_logBalance, aes(x = svar, y = logBalance, fill = svar)) +
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(title = "Virksomheder med højere balance, kigger mere positivt på lånemulighederne",
       caption = "Kilde: Fiktiv data & Egne beregninger",
       y = "log(Balance)",
       x = "Anser lånemulighederne for")
