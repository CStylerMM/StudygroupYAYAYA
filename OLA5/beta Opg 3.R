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
data <- read.csv2("regnskaber_industri_transport_byg_5_25000_ansatte_anonym (1).csv",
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









