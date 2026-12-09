# OLA 2 - Opgave 4

library(dkstat)
library(ggplot2)

#DI-FTI pr. kvartal fra opgave 2
df_fti_kvartal <- readRDS("Portefølje/OLA2/df_fti_kvartal.rds")

#### Opgave 4.1 – Illustration af forbrugertillid ####
#Hent data for forbrugertillidsundersøgelsen fra januar 1996 til i dag og omregn jeres data til
#kvartaler. Lav en grafisk illustration af jeres omregnede data for DST’s forbrugertillidsindikator og
#kommentér på, hvornår de danske forbrugere er mest og mindst optimistiske.

#KONKLUSION: Danskerne var mest optimistiske i 2006K1 (12,6) og mindst optimistiske i 2022K4 (-32,1), midt i inflation og energikrise

#for at lave illustrationen henter vi DST's forbrugertillidsindikator fra FORV1
forv1_meta <- dst_meta(table = "FORV1", lang = "da")
filter_FORV1 <- list(INDIKATOR = "Forbrugertillidsindikatoren",
                     Tid = "*")

fTillid_raw <- dst_get_data(table = "FORV1",
                            query = filter_FORV1,
                            meta_data = forv1_meta,
                            lang = "da")

#derefter afgrænser vi til januar 1996 og frem og laver månedstallene om til kvartalsgennemsnit
fTillid <- fTillid_raw[fTillid_raw$TID >= as.Date("1996-01-01"), ]
ftillid_ts <- ts(fTillid$value, start = c(1996, 1), frequency = 12)
ftillid_kvt_ts <- aggregate(ftillid_ts, nfrequency = 4) / 3

ftillid_kvt_df <- data.frame(
  Tidsinterval = paste0(floor(time(ftillid_kvt_ts)), "K", cycle(ftillid_kvt_ts)),
  Forbrugertillid = round(as.numeric(ftillid_kvt_ts), 1)
)

#for at finde, hvornår danskerne er mest og mindst optimistiske, trækker vi rækkerne med største og mindste værdi ud
stoerste_raekke <- ftillid_kvt_df[which.max(ftillid_kvt_df$Forbrugertillid), ]
mindste_raekke <- ftillid_kvt_df[which.min(ftillid_kvt_df$Forbrugertillid), ]
stoerste_raekke  #2006K1: 12,6
mindste_raekke  #2022K4: -32,1

#nu kan vi sætte de to punkter på plottet
punkter_ftillid_kvt_df <- rbind(stoerste_raekke, mindste_raekke)
punkter_ftillid_kvt_df$Tekst <- c(
  paste0("Maks: ", stoerste_raekke$Forbrugertillid, " (", stoerste_raekke$Tidsinterval, ")"),
  paste0("Min: ", mindste_raekke$Forbrugertillid, " (", mindste_raekke$Tidsinterval, ")")
)

ggplot(ftillid_kvt_df, aes(x = Tidsinterval, y = Forbrugertillid, group = 1)) +
  geom_line(colour = "hotpink4", linewidth = 1) +
  geom_point(data = punkter_ftillid_kvt_df, aes(x = Tidsinterval, y = Forbrugertillid), color = "hotpink3", size = 4) +
  geom_text(
    data = punkter_ftillid_kvt_df,
    aes(x = Tidsinterval, y = Forbrugertillid, label = Tekst),
    vjust = c(-1.2, 1.8),
    fontface = "bold",
    size = 5.5
  ) +
  scale_x_discrete(breaks = ftillid_kvt_df$Tidsinterval[seq(1, nrow(ftillid_kvt_df), by = 8)]) +
  labs(
    title = "DST's forbrugertillidsindikator over tid",
    subtitle = paste0("Kvartalsvise gennemsnit, 1996 til ", ftillid_kvt_df$Tidsinterval[nrow(ftillid_kvt_df)]),
    x = NULL,
    y = "Nettotal",
    caption = "Kilde: Danmarks Statistik & Egne beregninger"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 30, face = "bold"),
    plot.subtitle = element_text(size = 20, margin = margin(b = 15)),
    plot.caption = element_text(size = 15, face = "italic", margin = margin(t = 20)),
    axis.title.y = element_text(size = 14, face = "bold", margin = margin(r = 10)),
    axis.text.x = element_text(angle = 60, hjust = 1, size = 12, face = "bold"),
    axis.text.y = element_text(size = 12)
  )


#### Opgave 4.2 – Gennemsnit af underspørgsmål ####
#Beregn gennemsnittet for underspørgsmålet ”Set i lyset af den økonomiske situation, mener du, at
#det for øjeblikket er fordelagtigt at anskaffe større forbrugsgoder som fjernsyn, vaskemaskine eller
#lignende, eller er det bedre at vente?” for perioden 1. kvartal 2000 til og med 3. kvartal 2023.
#Vurdér jeres resultat set i forhold til spørgsmålet og svarmulighederne. (Hint: giver resultatet
#analytisk mening?)

#KONKLUSION: Gennemsnittet er -9,99. Det er en nettobalance, så flere svarer "bedre at vente" end "fordelagtigt".
#Det giver ikke meget analytisk mening, for danskerne har købt fjernsyn og vaskemaskiner hele perioden. Folk siger ét og gør noget andet

#for at beregne gennemsnittet henter vi spørgsmålet om at anskaffe større forbrugsgoder for øjeblikket
filter_forbrugsgoder <- list(INDIKATOR = "Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket",
                             Tid = "*")

forbrugsgoder_raw <- dst_get_data(table = "FORV1",
                                  query = filter_forbrugsgoder,
                                  meta_data = forv1_meta,
                                  lang = "da")

#derefter afgrænser vi til opgavens periode: 1. kvartal 2000 til og med 3. kvartal 2023 (januar 2000 til september 2023)
tid_md <- format(forbrugsgoder_raw$TID, "%Y-%m")
forbrugsgoder <- forbrugsgoder_raw[tid_md >= "2000-01" & tid_md <= "2023-09", ]
nrow(forbrugsgoder)  #285 måneder

forbrugsgoder_gns <- round(mean(forbrugsgoder$value), 2)
forbrugsgoder_gns


#### Opgave 4.3 – De 11 grupper af forbrug ####
#Hent data for de 11 grupper af forbrug blandt husholdningerne. Hvad brugte danskerne flest penge
#på i 2022? Hvilken gruppe af forbruget steg mest fra 2020 til 2023? (hint: I kan ikke lægge
#kvartalerne sammen, når I har kædede værdier)

#KONKLUSION: Danskerne brugte flest penge på boligbenyttelse i 2022: 217.409 mio. kr. Andre varer og tjenester steg mest fra 2020 til 2023 med 19,03 %

#for at finde forbrugsgrupperne henter vi NAHC21 med dkstat
NAHC21 <- dst_meta(table = "NAHC21", lang = "da")

NAHC21$variables
NAHC21$values$PRISENHED
NAHC21$values$FORMAAAL
NAHC21$values$Tid

#de 11 forbrugsgrupper
formaal_11 <- c("Fødevarer", "Drikkevarer og tobak mv.", "Beklædning og fodtøj",
                "Boligbenyttelse", "Elektricitet, gas og andet brændsel",
                "Boligudstyr, husholdningsudstyr og vedligeholdelse heraf",
                "Medicin, lægeudgifter o.l.", "Køb af køretøjer", "Anden transport og kommunikation",
                "Fritidsudstyr, underholdning og rejser", "Andre varer og tjenester")

#teksten til boligudstyr hentes fra DST's egen liste, så stavningen matcher præcis
alle_formaal <- NAHC21$values$FORMAAAL$text
alle_formaal[grepl("Boligudstyr", alle_formaal)]  #én tekst
formaal_11[6] <- alle_formaal[grepl("^Boligudstyr", alle_formaal)]

#derefter henter vi 2020 og 2023 til at beregne væksten
filter_NAHC21 <- list(PRISENHED = "2020-priser, kædede værdier",
                      Tid = c("2020", "2023"),
                      FORMAAAL = formaal_11)

forbrug_2020_2023_NAHC21 <- dst_get_data(table = "NAHC21",
                                         query = filter_NAHC21,
                                         meta_data = NAHC21,
                                         lang = "da")

#og 2022 til at finde, hvad danskerne brugte flest penge på
vaerdier_2022_NAHC21 <- dst_get_data(table = "NAHC21",
                                     PRISENHED = "2020-priser, kædede værdier",
                                     Tid = "2022",
                                     FORMAAAL = formaal_11,
                                     meta_data = NAHC21,
                                     lang = "da")

vaerdier_2022_NAHC21[which.max(vaerdier_2022_NAHC21$value), ]  #boligbenyttelse: 217.409 mio. kr.

#nu kan vi beregne væksten fra 2020 til 2023 for hver gruppe med et loop
#(forudsætter, at rækkerne står år for år med de 11 grupper i samme rækkefølge)
n <- nrow(forbrug_2020_2023_NAHC21)
procent_resultater <- rep(NA, n)

for (i in 1:(n - 11)) {
  j <- i + 11
  vaerdi_i <- forbrug_2020_2023_NAHC21$value[i]
  vaerdi_j <- forbrug_2020_2023_NAHC21$value[j]
  procent_aendring <- ((vaerdi_j - vaerdi_i) / vaerdi_i) * 100
  procent_resultater[j] <- procent_aendring
}

forbrug_2020_2023_NAHC21$Procent_aendring <- round(procent_resultater, 2)

forbrug_2020_2023_NAHC21[which.max(forbrug_2020_2023_NAHC21$Procent_aendring), ]  #andre varer og tjenester: 19,03 %


#### Opgave 4.4 – 22 simple lineære regressioner ####
#Lav 22 simple lineære regressioner mellem hver af de 11 grupper i forbruget (y-variable) og
#henholdsvis forbrugertillidsindikatoren fra DST og DI. I skal gemme summary i 22 lister. I skal
#lave jeres regressioner fra 1. kvartal 2000 til og med 2. kvartal 2023.

#KONKLUSION: Forbrugertilliden forklarer kun en lille del af de enkelte forbrugsgrupper. Boligbenyttelse mod DST's indikator
#har R² = 0,18 (p = 0,041) og en negativ hældning. Boligbenyttelse er et forbrug, man ikke skruer ned for, når stemningen falder

#NAHC21 er en årlig tabel, så forbrugstilliden laves også om til årsgennemsnit for 2000-2023
#for at lave regressionerne henter vi først DST's forbrugertillid som årsgennemsnit
ts_ftillid_aar <- aggregate(ftillid_ts, nfrequency = 1) / 12
df_ftillid_aar_DST <- data.frame(Aar = as.numeric(floor(time(ts_ftillid_aar))),
                                 Forbrugertillid_DST = round(as.numeric(ts_ftillid_aar), 1))
df_ftillid_aar_DST <- df_ftillid_aar_DST[df_ftillid_aar_DST$Aar >= 2000 & df_ftillid_aar_DST$Aar <= 2023, ]

#derefter laver vi DI-FTI fra opgave 2.1 om til årsgennemsnit
ts_di_kvartal <- ts(df_fti_kvartal$di_fti, start = c(2000, 1), frequency = 4)
ts_di_aar <- aggregate(ts_di_kvartal, nfrequency = 1) / 4
df_ftillid_aar_DI <- data.frame(Aar = as.numeric(floor(time(ts_di_aar))),
                                Forbrugertillid_DI = round(as.numeric(ts_di_aar), 1))
df_ftillid_aar_DI <- df_ftillid_aar_DI[df_ftillid_aar_DI$Aar <= 2023, ]

#nu henter vi de 11 forbrugsgrupper fra 2000 og frem og giver dem navnene FT_CPA til FT_CPK
gruppe_navne <- c("FT_CPA", "FT_CPB", "FT_CPC", "FT_CPD", "FT_CPE", "FT_CPF", "FT_CPG", "FT_CPH", "FT_CPI", "FT_CPJ", "FT_CPK")
df_forbrugsgrupper <- NULL
for (i in 1:11) {
  df_gruppe <- dst_get_data(table = "NAHC21",
                            PRISENHED = "2020-priser, kædede værdier",
                            Tid = "*",
                            FORMAAAL = formaal_11[i],
                            meta_data = NAHC21,
                            lang = "da")
  df_gruppe <- df_gruppe[order(df_gruppe$TID), ]
  df_gruppe <- df_gruppe[as.numeric(format(df_gruppe$TID, "%Y")) >= 2000, ]
  if (i == 1) {
    df_forbrugsgrupper <- data.frame(Aar = as.numeric(format(df_gruppe$TID, "%Y")))
  }
  df_forbrugsgrupper[[gruppe_navne[i]]] <- df_gruppe$value
}

#derefter samler vi forbrugertillid og forbrug i ét datasæt, så hver række er ét år
samlet_lm_df <- merge(df_ftillid_aar_DST, df_ftillid_aar_DI, by = "Aar")
samlet_lm_df <- merge(samlet_lm_df, df_forbrugsgrupper, by = "Aar")
nrow(samlet_lm_df)  #24 år: 2000 til 2023

#nu kan vi lave de 22 regressioner og gemme hver summary i en liste
#grupperne: A fødevarer, B drikkevarer og tobak, C beklædning og fodtøj, D boligbenyttelse, E elektricitet og gas,
#F boligudstyr, G medicin, H køb af køretøjer, I anden transport og kommunikation, J fritid og rejser, K andre varer og tjenester

#DST's forbrugertillidsindikator ##brug shift cmd +d!!!!!
lm_CPA_DST <- lm(FT_CPA ~ Forbrugertillid_DST, data = samlet_lm_df)
sumr_list_lm_CPA_DST <- list(summary(lm_CPA_DST))
lm_CPB_DST <- lm(FT_CPB ~ Forbrugertillid_DST, data = samlet_lm_df)
sumr_list_lm_CPB_DST <- list(summary(lm_CPB_DST))
lm_CPC_DST <- lm(FT_CPC ~ Forbrugertillid_DST, data = samlet_lm_df)
sumr_list_lm_CPC_DST <- list(summary(lm_CPC_DST))
lm_CPD_DST <- lm(FT_CPD ~ Forbrugertillid_DST, data = samlet_lm_df)
sumr_list_lm_CPD_DST <- list(summary(lm_CPD_DST))
lm_CPE_DST <- lm(FT_CPE ~ Forbrugertillid_DST, data = samlet_lm_df)
sumr_list_lm_CPE_DST <- list(summary(lm_CPE_DST))
lm_CPF_DST <- lm(FT_CPF ~ Forbrugertillid_DST, data = samlet_lm_df)
sumr_list_lm_CPF_DST <- list(summary(lm_CPF_DST))
lm_CPG_DST <- lm(FT_CPG ~ Forbrugertillid_DST, data = samlet_lm_df)
sumr_list_lm_CPG_DST <- list(summary(lm_CPG_DST))
lm_CPH_DST <- lm(FT_CPH ~ Forbrugertillid_DST, data = samlet_lm_df)
sumr_list_lm_CPH_DST <- list(summary(lm_CPH_DST))
lm_CPI_DST <- lm(FT_CPI ~ Forbrugertillid_DST, data = samlet_lm_df)
sumr_list_lm_CPI_DST <- list(summary(lm_CPI_DST))
lm_CPJ_DST <- lm(FT_CPJ ~ Forbrugertillid_DST, data = samlet_lm_df)
sumr_list_lm_CPJ_DST <- list(summary(lm_CPJ_DST))
lm_CPK_DST <- lm(FT_CPK ~ Forbrugertillid_DST, data = samlet_lm_df)
sumr_list_lm_CPK_DST <- list(summary(lm_CPK_DST))

#DI's forbrugertillidsindikator
lm_CPA_DI <- lm(FT_CPA ~ Forbrugertillid_DI, data = samlet_lm_df)
sumr_list_lm_CPA_DI <- list(summary(lm_CPA_DI))
lm_CPB_DI <- lm(FT_CPB ~ Forbrugertillid_DI, data = samlet_lm_df)
sumr_list_lm_CPB_DI <- list(summary(lm_CPB_DI))
lm_CPC_DI <- lm(FT_CPC ~ Forbrugertillid_DI, data = samlet_lm_df)
sumr_list_lm_CPC_DI <- list(summary(lm_CPC_DI))
lm_CPD_DI <- lm(FT_CPD ~ Forbrugertillid_DI, data = samlet_lm_df)
sumr_list_lm_CPD_DI <- list(summary(lm_CPD_DI))
lm_CPE_DI <- lm(FT_CPE ~ Forbrugertillid_DI, data = samlet_lm_df)
sumr_list_lm_CPE_DI <- list(summary(lm_CPE_DI))
lm_CPF_DI <- lm(FT_CPF ~ Forbrugertillid_DI, data = samlet_lm_df)
sumr_list_lm_CPF_DI <- list(summary(lm_CPF_DI))
lm_CPG_DI <- lm(FT_CPG ~ Forbrugertillid_DI, data = samlet_lm_df)
sumr_list_lm_CPG_DI <- list(summary(lm_CPG_DI))
lm_CPH_DI <- lm(FT_CPH ~ Forbrugertillid_DI, data = samlet_lm_df)
sumr_list_lm_CPH_DI <- list(summary(lm_CPH_DI))
lm_CPI_DI <- lm(FT_CPI ~ Forbrugertillid_DI, data = samlet_lm_df)
sumr_list_lm_CPI_DI <- list(summary(lm_CPI_DI))
lm_CPJ_DI <- lm(FT_CPJ ~ Forbrugertillid_DI, data = samlet_lm_df)
sumr_list_lm_CPJ_DI <- list(summary(lm_CPJ_DI))
lm_CPK_DI <- lm(FT_CPK ~ Forbrugertillid_DI, data = samlet_lm_df)
sumr_list_lm_CPK_DI <- list(summary(lm_CPK_DI))

summary(lm_CPD_DST)  #eksempel: boligbenyttelse og DST's indikator

#til sidst plotter vi boligbenyttelse mod de to indikatorer
ggplot(samlet_lm_df, aes(y = FT_CPD, x = Forbrugertillid_DST)) +
  geom_point(color = "hotpink", size = 3) +
  geom_smooth(method = "lm", formula = y ~ x, color = "black") +
  theme_minimal() +
  labs(x = "DST's forbrugertillidsindikator",
       y = "Boligbenyttelse",
       title = "Boligbenyttelse mod DST's forbrugertillid",
       caption = paste0("Forbrugertilliden forklarer ", round(summary(lm_CPD_DST)$r.squared * 100),
                        " pct. af udsvingene i boligbenyttelse.\nKilde: Danmarks Statistik & Egne beregninger"))

ggplot(samlet_lm_df, aes(y = FT_CPD, x = Forbrugertillid_DI)) +
  geom_point(color = "blue", size = 3) +
  geom_smooth(method = "lm", formula = y ~ x, color = "black") +
  theme_minimal() +
  labs(x = "DI's forbrugertillidsindikator",
       y = "Boligbenyttelse",
       title = "Boligbenyttelse mod DI's forbrugertillid",
       caption = paste0("Forbrugertilliden forklarer ", round(summary(lm_CPD_DI)$r.squared * 100),
                        " pct. af udsvingene i boligbenyttelse.\nKilde: Danmarks Statistik & Egne beregninger"))
