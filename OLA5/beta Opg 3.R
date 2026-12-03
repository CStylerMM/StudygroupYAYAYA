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
         afkast20    = `Afkastningsgrad 2020 (%)`,
         afkast19    = `Afkastningsgrad 2019 (%)`, # Bruges i egne variable
         afkast16    = `Afkastningsgrad 2016 (%)`, # Bruges i egne variable
         soliditet = `Soliditetsgrad 2020 (%)`,
         ansatte   = `Antal ansatte Cvr-nr.`,
         likviditet  = `Likviditetsgrad 2020 (%)`,
         egenkapital = `Egenkapital 2020 (1.000 kr)`,
         ek_forrent  = `Egenkapital forrentning 2020 (%)`,
         etab_dato   = Etableringsdato,
         branchekode = `Branchekode primær`,
         kortfristet_gæld = `Kortfristet gæld 2020 (1.000 kr)`, # Bruges til egne variabler
         langfristet_gæld = `Langfristet gæld 2020 (1.000 kr)`) # Bruges til egne variabler

# Overskrive dårlig, med dårlige
df[df$svar == "Dårlig", "svar"] <- "Dårlige"
unique(df$svar)

#### --- Opgave 3.1 --- ####
# Bruge dplyr til at lave plot-df
spg_gruppering <- df |>
  group_by(svar) |>
  summarise(df = n())

names(spg_gruppering)[2] <- "antal"

# Lave det om til procent
spg_gruppering$procent <- round((spg_gruppering$antal / sum(spg_gruppering$antal)) * 100)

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
data_sub_clm <- df

data_sub_clm <- na.omit(data_sub_clm) # Fjerner kun 62 rækker :))

# Fjerne "Ved ikke" svar
data_sub_clm <- data_sub_clm[!(data_sub_clm$svar == "Ved ikke"), ]

unique(data_sub_clm$svar)
table(data_sub_clm$svar)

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
data_sub_clm$år <- as.numeric(gsub("^.{6}", "", data_sub_clm$etab_dato))
data_sub_clm$alder <- sapply(data_sub_clm$år, alderBr)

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

data_sub_clm$virksomhedsklasse <- sapply(data_sub_clm$ansatte, find_klasse)

# Cummulative Link Modeller

# "Svar" som facotr
data_sub_clm$svar <- factor(data_sub_clm$svar,
                        levels = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode"),
                        ordered = TRUE)

# Høj korrelation, måske en rygdækning til fravalg g. multikul
cor(data_sub_clm$balance, data_sub_clm$ansatte) 

# CLM - flere modeller
fml <- clm(svar ~ log(balance) + soliditet + afkast20 + log(likviditet), data = data_sub_clm)
summary(fml)





# Beskrivende statistik - artikkel variable
# Balance
ggplot(data_sub_clm, aes(x = svar, balance, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  scale_fill_manual(values = c("Meget gode" = "palevioletred3",
                               "Gode" = "pink",
                               "Neutrale" = "pink",
                               "Dårlige" = "pink",
                               "Meget dårlige" = "pink")) +
  theme(legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode", "Gode", "Neutrale", "Dårlige", "Meget dårlige")) +
  labs(y = "Gns. balancesum (1.000 kr.)",
       x = "Anser lånemuligheder for",
       title = "Virksomheder med høj balancesum ser positivt på lånemuligheder",
       caption = "Kilde: Fiktiv data & Egne beregninger")

# Skal lige lave scale selv på y aksen :))


# Teste korrelation på de enkelte svarmuligheder med balance og soliditet - Baum
cor(data_sub_clm[data_sub_clm$svar == "Meget dårlige", "balance"], data_sub_clm[data_sub_clm$svar == "Meget dårlige", "soliditet"])


# Soliditetsgrad
ggplot(data_sub_clm, aes(x = svar, soliditet, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode", "Gode", "Neutrale", "Dårlige", "Meget dårlige")) +
  scale_fill_manual(values = c("Meget gode" = "palevioletred3",
                               "Gode" = "palevioletred2",
                               "Neutrale" = "palevioletred1",
                               "Dårlige" = "pink1",
                               "Meget dårlige" = "pink")) +
  labs(x = "Anser lånemuligheder for",
       y = "Soliditetsgrad",
       title = "Virksomheder med højere soliditetsgrad ser positivt på lånemulighederne",
       caption = "Kilde: Fiktiv data & Egne beregninger")

# Afkastning
ggplot(data_sub_clm, aes(x = svar, afkast20, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode", "Gode", "Neutrale", "Dårlige", "Meget dårlige")) +
  scale_fill_manual(values = c("Meget gode" = "palevioletred3",
                               "Gode" = "palevioletred2",
                               "Neutrale" = "palevioletred1",
                               "Dårlige" = "pink1",
                               "Meget dårlige" = "pink")) +
  labs(y = "Afkastningsgrad",
       x = "Anser lånemulighederne for",
       title = "Der er intet overordnet mønster mellem afkastningsgraden og synet på lånemulighederne")

# Likviditet 
ggplot(data_sub_clm, aes(x = svar, likviditet, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode", "Gode", "Neutrale", "Dårlige", "Meget dårlige")) +
  scale_fill_manual(values = c("Meget gode" = "palevioletred3",
                               "Gode" = "palevioletred2",
                               "Neutrale" = "palevioletred1",
                               "Dårlige" = "pink1",
                               "Meget dårlige" = "pink"))

# Alder
ggplot(data_sub_clm, aes(x = svar, alder, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode", "Gode", "Neutrale", "Dårlige", "Meget dårlige")) +
  scale_fill_manual(values = c("Meget gode" = "palevioletred3",
                               "Gode" = "palevioletred2",
                               "Neutrale" = "palevioletred1",
                               "Dårlige" = "pink1",
                               "Meget dårlige" = "pink"))

# Gearing
data_sub_clm$gældsforpligtigelser <- data_sub_clm$kortfristet_gæld +
  data_sub_clm$langfristet_gæld

data_sub_clm$gearing <- round(data_sub_clm$gældsforpligtigelser / 
                                data_sub_clm$egenkapital, 4) * 100

ggplot(data_sub_clm, aes(x = svar, gearing, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode", "Gode", "Neutrale", "Dårlige", "Meget dårlige")) +
  scale_fill_manual(values = c("Meget gode" = "palevioletred3",
                               "Gode" = "palevioletred2",
                               "Neutrale" = "palevioletred1",
                               "Dårlige" = "pink1",
                               "Meget dårlige" = "pink"))




#### --- Opgave 3.3 --- ####
# Lave en log kolonne
plot_data_balance <- data_sub_clm
plot_data_balance$logBalance <- log(plot_data_balance$balance)

plot_data_balance$svar <- as.character(plot_data_balance$svar) # Ellers kan den ikke overwrite det

# Samle negativt
plot_data_balance[plot_data_balance$svar == "Meget dårlige", 1] <- "Meget dårlige/dårlige"
plot_data_balance[plot_data_balance$svar == "Dårlige", 1] <- "Meget dårlige/dårlige"

# Samle positivt
plot_data_balance[plot_data_balance$svar == "Meget gode", 1] <- "Meget gode/gode"
plot_data_balance[plot_data_balance$svar == "Gode", 1] <- "Meget gode/gode"

# Plotte det
ggplot(plot_data_balance, aes(x = svar, y = logBalance, fill = svar)) +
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
