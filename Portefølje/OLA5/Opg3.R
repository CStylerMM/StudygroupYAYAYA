# OLA 5 - Opgave 3

library(readr)
library(dplyr)
library(ggplot2)
library(scales)
library(ordinal)


#### Opgave 3.1 – Illustration af spørgsmålet ####
#Hent data fra filen ”regnskaber_industri_transport_byg_5_25000_ansatte_anonym” ind i R og lav en grafisk
#illustration af fordelingen af svarene på spørgsmålet: ”Hvordan ser du mulighederne for at låne penge til din
#virksomhed?”

#read_csv2 passer til danske filer med semikolon og decimalkomma
#første linje i filen er bare filnavnet, så den springer vi over med skip = 1
df_regnskab <- read_csv2("Portefølje/OLA5/regnskaber ola5.csv", skip = 1)

#hvor mange rækker og kolonner?
dim(df_regnskab)

#første kolonne er spørgsmålet, den får et kort navn
names(df_regnskab)[1] <- "svar"

#vi bruger 2020-tal, fordi næsten alle 2021-tal mangler
#afkast 2019 og 2016, egenkapitalforrentning og branchekode bruges ikke i modellen, men er med i na.omit nedenfor
#select vælger kolonnerne og giver dem samtidig korte navne
df_laan <- df_regnskab %>%
  select(svar,
         balance          = `Balance 2020 (1.000 kr)`,
         afkast20         = `Afkastningsgrad 2020 (%)`,
         afkast19         = `Afkastningsgrad 2019 (%)`,
         afkast16         = `Afkastningsgrad 2016 (%)`,
         ek_forrent       = `Egenkapital forrentning 2020 (%)`,
         branchekode      = `Branchekode primær`,
         soliditet        = `Soliditetsgrad 2020 (%)`,
         ansatte          = `Antal ansatte Cvr-nr.`,
         likviditet       = `Likviditetsgrad 2020 (%)`,
         egenkapital      = `Egenkapital 2020 (1.000 kr)`,
         etab_dato        = Etableringsdato,
         kortfristet_gæld = `Kortfristet gæld 2020 (1.000 kr)`,
         langfristet_gæld = `Langfristet gæld 2020 (1.000 kr)`)

#"Dårlig" og "Dårlige" er det samme svar
df_laan$svar[df_laan$svar == "Dårlig"] <- "Dårlige"
unique(df_laan$svar)

#antal og procent pr. svar
df_svarfordeling <- df_laan %>%
  count(svar, name = "antal") %>%
  mutate(procent = round(antal / sum(antal) * 100))

df_svarfordeling

#KONKLUSION: Virksomhederne ser overvejende positivt på lånemulighederne. "Gode" er det klart største svar.
#71 % svarer gode eller meget gode (44 % gode og 27 % meget gode), og kun 10 % svarer dårlige eller meget dårlige
ggplot(df_svarfordeling, aes(x = svar, y = procent, fill = svar)) +
  geom_col() +
  geom_text(aes(label = paste0(procent, " %")), vjust = -0.5, size = 5) +
  theme_minimal() +
  theme(legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode", "Gode", "Neutrale", "Dårlige", "Meget dårlige", "Ved ikke")) +
  scale_fill_manual(values = c("Meget gode" = "pink",
                               "Gode" = "palevioletred3",
                               "Neutrale" = "pink",
                               "Dårlige" = "pink",
                               "Meget dårlige" = "pink",
                               "Ved ikke" = "lightgrey")) +
  scale_y_continuous(labels = label_number(suffix = " %"),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Danske virksomheder ser overvejende positivt på lånemulighederne",
       x = "Anser lånemulighederne for",
       y = "",
       caption = "Kilde: Fiktiv data & Egne beregninger")


#### Opgave 3.2 – Cumulative Link Models ####
#Lav en Cumulative Link Model for spørgsmålet ”Hvordan ser du mulighederne for at låne penge til din
#virksomhed?”. I må selv vurdere, hvilke forklarende variable I ønsker i jeres model. Vær opmærksom på, at I
#kan finde inspiration til forklarende variable i artiklerne ”Historisk nemt at låne penge” og ”Gode muligheder
#for at låne penge i hele landet”.

# ---------- Gør data klar til modellen ----------
df_clm <- df_laan

#vi antager, at NA i langfristet gæld betyder ingen langfristet gæld
df_clm$langfristet_gæld[is.na(df_clm$langfristet_gæld)] <- 0

#fjerner rækker med NA og "Ved ikke", for "Ved ikke" har ingen plads på skalaen. Der er 4.358 virksomheder tilbage
df_clm <- na.omit(df_clm)
df_clm <- df_clm[df_clm$svar != "Ved ikke", ]
table(df_clm$svar)

#etableringsdatoen er dd-mm-åååå, så vi fjerner de første 6 tegn og har året tilbage
df_clm$år <- as.numeric(gsub("^.{6}", "", df_clm$etab_dato))
df_clm$alder <- ifelse(df_clm$år > 0, 2026 - df_clm$år, NA)

#gearing = gæld i forhold til egenkapitalen i procent
df_clm$gearing <- round((df_clm$kortfristet_gæld + df_clm$langfristet_gæld) / df_clm$egenkapital * 100, 2)

#svar skal være en ordnet faktor fra dårligst til bedst
df_clm$svar <- factor(df_clm$svar,
                      levels = c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode"),
                      ordered = TRUE)

# ---------- Beskrivende statistik til valg af variable ----------
#samler i negativ, neutral og positiv, så mønsteret er nemmere at se
df_plot <- df_clm %>%
  mutate(svar_3 = case_when(svar %in% c("Meget dårlige", "Dårlige") ~ "Meget dårlige/dårlige",
                            svar %in% c("Meget gode", "Gode") ~ "Meget gode/gode",
                            TRUE ~ "Neutrale"))

#samme søjleplot for hver variabel: gennemsnittet pr. svargruppe
#[[ ]] henter kolonnen ud fra dens navn, så den kan lægges i en fast kolonne, værdi
plot_variabel <- function(variabel, y_tekst, titel, enhed = "") {
  df_plot$værdi <- df_plot[[variabel]]
  ggplot(df_plot, aes(x = svar_3, y = værdi, fill = svar_3)) +
    stat_summary(fun = mean, geom = "col") +
    theme_minimal() +
    theme(legend.position = "none") +
    scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
    scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                                 "Neutrale" = "palevioletred2",
                                 "Meget dårlige/dårlige" = "pink")) +
    scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ",", suffix = enhed),
                       expand = expansion(mult = c(0, 0.1))) +
    labs(x = "Anser lånemulighederne for",
         y = y_tekst,
         title = titel,
         caption = "Kilde: Fiktiv data & Egne beregninger")
}

#KONKLUSION: Virksomheder med høj balancesum ser mere positivt på lånemulighederne
plot_variabel("balance", "Gns. balancesum (1.000 kr.)",
              "Virksomheder med høj balancesum ser mere positivt på lånemulighederne")

#KONKLUSION: Virksomheder med højere soliditetsgrad ser mere positivt på lånemulighederne
plot_variabel("soliditet", "Soliditetsgrad",
              "Virksomheder med højere soliditetsgrad ser mere positivt på lånemulighederne", " %")

#KONKLUSION: Intet tydeligt mønster mellem afkastningsgrad og synet på lånemulighederne
plot_variabel("afkast20", "Afkastningsgrad",
              "Intet tydeligt mønster mellem afkastningsgrad og lånemuligheder", " %")

#KONKLUSION: Intet tydeligt mønster mellem likviditetsgrad og synet på lånemulighederne
plot_variabel("likviditet", "Likviditetsgrad",
              "Intet tydeligt mønster mellem likviditetsgrad og lånemuligheder", " %")

#KONKLUSION: Ældre virksomheder ser mere positivt på lånemulighederne
plot_variabel("alder", "Gns. alder",
              "Ældre virksomheder ser mere positivt på lånemulighederne", " år")

#KONKLUSION: Virksomheder med lavere gearing ser generelt mere positivt på lånemulighederne
plot_variabel("gearing", "Gearing",
              "Virksomheder med lavere gearing ser mere positivt på lånemulighederne", " %")

#KONKLUSION: Virksomheder med flere ansatte ser generelt mere positivt på lånemulighederne
plot_variabel("ansatte", "Gns. antal ansatte",
              "Virksomheder med flere ansatte ser mere positivt på lånemulighederne")

# ---------- Cumulative Link Models ----------
#balance og ansatte måler begge størrelse. høj korrelation giver multikollinearitet
cor(df_clm$balance, df_clm$ansatte)

#KONKLUSION: Med alle variable er kun log(balance) (z = 24,3) og log(ansatte) signifikante, og ansatte får et negativt fortegn.
#Pilles balance ud, bliver ansatte, likviditet, afkast og alder signifikante i stedet. De fanger det samme som balancen: størrelse.
#Modellen med alle variable har AIC 9.557, og modellen med kun log(balance) har 9.562. Næsten det samme, så den simple model vinder
#alle variable fra den beskrivende statistik
clm_alle <- clm(svar ~ log(balance) + log(likviditet) +  + afkast20 +
                  soliditet + log(ansatte) + alder, data = df_clm)
summary(clm_alle)

#vi piller én variabel ud ad gangen for at se, hvad der sker med resten
clm_u_balance <- clm(svar ~ log(likviditet)  + afkast20 +
                       soliditet + log(ansatte) + alder, data = df_clm)
summary(clm_u_balance)

clm_u_balance_ansatte <- clm(svar ~ log(likviditet)   + afkast20 +
                               soliditet + alder, data = df_clm)
summary(clm_u_balance_ansatte)

clm_u_balance_ansatte_alder <- clm(svar ~ log(likviditet)   + afkast20 +
                                     soliditet, data = df_clm)
summary(clm_u_balance_ansatte_alder)

#KONKLUSION: Vi ender med log(balance) som eneste forklarende variabel. Jo større balance, jo mere positivt ser virksomheden på at låne.
#Koefficienten er 0,976. Fordobles balancen, bliver oddsene for et mere positivt svar 1,97 gange større. Tidobles den, bliver de 9,46 gange større
#En virksomhed med en balance på 5 mio. kr. ligger lige på grænsen mellem "Neutrale" og "Gode"

#endelig model
clm_endelig <- clm(svar ~ log(balance), data = df_clm)
summary(clm_endelig)

# ---------- Fortolkning ----------
#koefficienten for log(balance)
beta <- coef(clm_endelig)["log(balance)"]

#hvor mange gange bliver oddsene for et bedre svar større, når balancen fordobles?
2^beta

#og når balancen tidobles?
10^beta

#tærsklerne mellem de fem svar
taerskler <- coef(clm_endelig)[1:4]
taerskler

#en virksomhed med en balance på 5 mio. kr. Data er i 1.000 kr., så det er 5000
placering <- beta * log(5000)
placering

#kumulative sandsynligheder: chancen for at ligge under hver tærskel
kum <- plogis(taerskler - placering)
kum

#ved tærsklen Neutrale|Gode er afstanden 8,19 - 8,31 = -0,12. Det er tæt på 0,
#så chancen er tæt på 50 % (47 %). Virksomheden står næsten lige oven på stregen

#sandsynligheden for hvert svar er forskellen mellem to kumulative sandsynligheder
sandsynlighed <- c(kum[1],
                   kum[2] - kum[1],
                   kum[3] - kum[2],
                   kum[4] - kum[3],
                   1 - kum[4])
names(sandsynlighed) <- c("Meget dårlige", "Dårlige", "Neutrale", "Gode", "Meget gode")

#de fem sandsynligheder skal give 1 tilsammen
sum(sandsynlighed)
round(sandsynlighed * 100, 1)

#predict gør det samme for os. Række 2 (5 mio. kr.) skal give de samme tal som ovenfor
df_nye_virksomheder <- data.frame(balance = c(1000, 5000, 10000, 25000, 100000))
sands <- predict(clm_endelig, newdata = df_nye_virksomheder, type = "prob")$fit
sands <- round(sands * 100, 1)
sands

#lægger positive og negative svar sammen, så det er nemmere at formidle
positivt <- sands[, "Gode"] + sands[, "Meget gode"]
negativt <- sands[, "Dårlige"] + sands[, "Meget dårlige"]

data.frame(balance_mio_kr = df_nye_virksomheder$balance / 1000, positivt, negativt)


#### Opgave 3.3 – Illustration af forklarende variable ####
#Lav en grafisk illustration af den ene af jeres forklarende variable og spørgsmålet ”Hvordan ser du
#mulighederne for at låne penge til din virksomhed?”. (hint: se figur på side 6 i artiklen: ”Gode muligheder
#for at låne penge i hele landet”)

df_plot$log_balance <- log(df_plot$balance)

#KONKLUSION: Virksomheder med højere log(balance) ser mere positivt på lånemulighederne, ligesom modellen i 3.2 viser
plot_variabel("log_balance", "Gns. log(balance)",
              "Virksomheder med højere balance ser mere positivt på lånemulighederne")

