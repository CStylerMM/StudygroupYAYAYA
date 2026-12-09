# OLA 2 - Opgave 5

library(restatapi)
library(tidyr)
library(ggplot2)

#### Opgave 5.1 – Kvartalsvis årlig realvækst for en række Eurolande ####
#Beregn den kvartalsvise årlige realvækst for husholdningernes forbrugsudgift for Danmark,
#Belgien, Holland, Sverige, Østrig, Tyskland, Frankrig, Italien og Spanien i perioden 1. kvartal 2000
#til og med 2. kvartal 2023. I skal hente data vha. API’et fra Eurostat.

#KONKLUSION: Vi har realvæksten for alle ni lande fra 2000 til 2026K3. Sverige ligger højest med 2,23 % i snit og Italien lavest med 0,42 %

#for at hente data fra Eurostat bruger vi pakken restatapi
#vi har valgt at tage de nyeste data med (til og med 2026K3) i stedet for at stoppe i 2023K2
#derefter finder vi tabellen med husholdningernes forbrug, namq_10_fcs, i Eurostats tabeloversigt
alltabs <- get_eurostat_toc()
alltabs[alltabs$code == "namq_10_fcs", c("title", "code")]

#nu kan vi se tabellens filtre
husForbrugMeta <- get_eurostat_dsd("namq_10_fcs")

unique(husForbrugMeta$concept)
husForbrugMeta[husForbrugMeta$concept == "freq", ]  #kvartalsvist = Q
husForbrugMeta[husForbrugMeta$concept == "unit", ]  #vi vælger 2020 kædede værdier = CLV20_MEUR
husForbrugMeta[husForbrugMeta$concept == "s_adj", ]  #vi vælger sæson- og kalenderkorrigeret = SCA
husForbrugMeta[husForbrugMeta$concept == "na_item", ]  #vi vælger husholdningernes forbrug = P31_S14
husForbrugMeta[husForbrugMeta$concept == "geo", ]  #landekoder: DK, BE, NL, SE, AT, DE, FR, IT, ES

realvaekst_query <- list(unit = "CLV20_MEUR",
                         geo = c("DK", "BE", "NL", "SE", "AT", "DE", "FR", "IT", "ES"),
                         s_adj = "SCA",
                         na_item = "P31_S14",
                         freq = "Q")

#data hentes fra 2000, men vi tager 1999 med, så væksten kan regnes fra 2000K1
realvaekst_eurostat <- get_eurostat_data("namq_10_fcs",
                                         filters = realvaekst_query,
                                         date_filter = ">1999",
                                         verbose = TRUE)

#for at beregne realvæksten deler vi data op i ét datasæt pr. land (forudsætter, at hvert land står i tidsrækkefølge)
sub_AT <- realvaekst_eurostat[grepl("^AT", realvaekst_eurostat$geo), ]  #Østrig
sub_BE <- realvaekst_eurostat[grepl("^BE", realvaekst_eurostat$geo), ]  #Belgien
sub_DE <- realvaekst_eurostat[grepl("^DE", realvaekst_eurostat$geo), ]  #Tyskland
sub_DK <- realvaekst_eurostat[grepl("^DK", realvaekst_eurostat$geo), ]  #Danmark
sub_ES <- realvaekst_eurostat[grepl("^ES", realvaekst_eurostat$geo), ]  #Spanien
sub_FR <- realvaekst_eurostat[grepl("^FR", realvaekst_eurostat$geo), ]  #Frankrig
sub_IT <- realvaekst_eurostat[grepl("^IT", realvaekst_eurostat$geo), ]  #Italien
sub_NL <- realvaekst_eurostat[grepl("^NL", realvaekst_eurostat$geo), ]  #Holland
sub_SE <- realvaekst_eurostat[grepl("^SE", realvaekst_eurostat$geo), ]  #Sverige

#derefter regner vi den årlige realvækst (lag = 4 sammenligner med samme kvartal året før)
sub_AT_RVp <- round(data.frame((exp(diff(log(as.numeric(sub_AT$values)), lag = 4)) - 1) * 100), 3)
names(sub_AT_RVp) <- "Østrig"
sub_BE_RVp <- round(data.frame((exp(diff(log(as.numeric(sub_BE$values)), lag = 4)) - 1) * 100), 3)
names(sub_BE_RVp) <- "Belgien"
sub_DE_RVp <- round(data.frame((exp(diff(log(as.numeric(sub_DE$values)), lag = 4)) - 1) * 100), 3)
names(sub_DE_RVp) <- "Tyskland"
sub_DK_RVp <- round(data.frame((exp(diff(log(as.numeric(sub_DK$values)), lag = 4)) - 1) * 100), 3)
names(sub_DK_RVp) <- "Danmark"
sub_ES_RVp <- round(data.frame((exp(diff(log(as.numeric(sub_ES$values)), lag = 4)) - 1) * 100), 3)
names(sub_ES_RVp) <- "Spanien"
sub_FR_RVp <- round(data.frame((exp(diff(log(as.numeric(sub_FR$values)), lag = 4)) - 1) * 100), 3)
names(sub_FR_RVp) <- "Frankrig"
sub_IT_RVp <- round(data.frame((exp(diff(log(as.numeric(sub_IT$values)), lag = 4)) - 1) * 100), 3)
names(sub_IT_RVp) <- "Italien"
sub_NL_RVp <- round(data.frame((exp(diff(log(as.numeric(sub_NL$values)), lag = 4)) - 1) * 100), 3)
names(sub_NL_RVp) <- "Holland"
sub_SE_RVp <- round(data.frame((exp(diff(log(as.numeric(sub_SE$values)), lag = 4)) - 1) * 100), 3)
names(sub_SE_RVp) <- "Sverige"

#nu kan vi samle landene med en tidskolonne (de første fire kvartaler forsvinder, fordi væksten kræver et år)
sub_tid <- data.frame(Tidsperioder = sub_AT$time[-(1:4)])

samlet_RV_df_EU_stat <- cbind(sub_tid, sub_SE_RVp, sub_NL_RVp, sub_IT_RVp,
                              sub_FR_RVp, sub_ES_RVp, sub_DK_RVp, sub_DE_RVp,
                              sub_BE_RVp, sub_AT_RVp)

head(samlet_RV_df_EU_stat, 4)
tail(samlet_RV_df_EU_stat, 4)


#### Opgave 5.2 – Højeste kvartalsvise årlige realvækst ####
#Hvilket af de landene har gennemsnitligt haft den højeste kvartalsvise årlige realvækst i
#husholdningernes forbrugsudgift i perioden 1. kvartal 2000 til 2. kvartal 2023.

#KONKLUSION: Sverige har den højeste gennemsnitlige realvækst med 2,23%. Italien har den laveste med 0,42%
#for at finde landet med den højeste gennemsnitlige realvækst regner vi gennemsnittet for hvert land
gns_SE <- round(mean(samlet_RV_df_EU_stat$Sverige), 3)
gns_NL <- round(mean(samlet_RV_df_EU_stat$Holland), 3)
gns_IT <- round(mean(samlet_RV_df_EU_stat$Italien), 3)
gns_FR <- round(mean(samlet_RV_df_EU_stat$Frankrig), 3)
gns_ES <- round(mean(samlet_RV_df_EU_stat$Spanien), 3)
gns_DK <- round(mean(samlet_RV_df_EU_stat$Danmark), 3)
gns_DE <- round(mean(samlet_RV_df_EU_stat$Tyskland), 3)
gns_BE <- round(mean(samlet_RV_df_EU_stat$Belgien), 3)
gns_AT <- round(mean(samlet_RV_df_EU_stat$Østrig), 3)

gns_df <- data.frame(gns_SE, gns_NL, gns_IT, gns_FR, gns_ES, gns_DK, gns_DE, gns_BE, gns_AT)

#derefter sætter vi dem op under hinanden og giver landene navne
gnst_long <- pivot_longer(gns_df, cols = everything(), names_to = "Land", values_to = "Gennemsnit")
gnst_long$Land <- gsub("gns_", "", gnst_long$Land)

landenavne <- c(SE = "Sverige", NL = "Holland", IT = "Italien", FR = "Frankrig",
                ES = "Spanien", DK = "Danmark", DE = "Tyskland", BE = "Belgien", AT = "Østrig")
gnst_long$Land_navn <- landenavne[gnst_long$Land]

ggplot(gnst_long, aes(x = reorder(Land_navn, -Gennemsnit), y = Gennemsnit, fill = Gennemsnit)) +
  geom_col() +
  scale_fill_gradient(low = "pink", high = "hotpink") +
  geom_text(aes(label = paste0(round(Gennemsnit, 2), "%")), vjust = -0.5) +
  guides(fill = "none") +
  labs(x = NULL,
       y = "Gennemsnit %",
       title = "Sverige har haft den største gennemsnitlige realvækst i årrækken 2000-2026",
       subtitle = "Den gennemsnitlige realvækst er beregnet ud fra husholdningernes privatforbrug",
       caption = "Kilde: EuroStat & Egne beregninger") +
  theme_minimal() +
  theme(axis.text = element_text(size = 14),
        axis.title = element_text(size = 16),
        legend.text = element_text(size = 12),
        plot.title = element_text(size = 20))


#### Opgave 5.3 – Coronakrisen som outlier ####
#Fjerne Coronakrisen fra jeres data og find igen den gennemsnitligt kvartalsvise realvækst i
#husholdningernes forbrugsudgift i perioden 1. kvartal 2000 til 2. kvartal 2023. I hvilket af landene
#har Coronakrisen haft en største effekt på den gennemsnitligt kvartalsvise realvækst.

#KONKLUSION: Uden coronaperioden har Sverige stadig den højeste vækst (2,42%).
#Målt i procentpoint trak corona mest ned i Sverige (+0,18) og Danmark (+0,18).
#Målt i procent af gennemsnittet er Italien størst (-20%), men det er fordi Italiens gennemsnit er lille (0,42),
#så procentpoint er det mest retvisende mål
#for at fjerne coronakrisen sletter vi 2020K2 til og med 2023K3 (række 82 til 95) og regner gennemsnittene igen
samlet_RV_df_EU_stat_corona <- samlet_RV_df_EU_stat[-(82:95), ]

gns_SE_corona <- round(mean(samlet_RV_df_EU_stat_corona$Sverige), 3)
gns_NL_corona <- round(mean(samlet_RV_df_EU_stat_corona$Holland), 3)
gns_IT_corona <- round(mean(samlet_RV_df_EU_stat_corona$Italien), 3)
gns_FR_corona <- round(mean(samlet_RV_df_EU_stat_corona$Frankrig), 3)
gns_ES_corona <- round(mean(samlet_RV_df_EU_stat_corona$Spanien), 3)
gns_DK_corona <- round(mean(samlet_RV_df_EU_stat_corona$Danmark), 3)
gns_DE_corona <- round(mean(samlet_RV_df_EU_stat_corona$Tyskland), 3)
gns_BE_corona <- round(mean(samlet_RV_df_EU_stat_corona$Belgien), 3)
gns_AT_corona <- round(mean(samlet_RV_df_EU_stat_corona$Østrig), 3)

gns_df_corona <- data.frame(gns_SE_corona, gns_NL_corona, gns_IT_corona,
                            gns_FR_corona, gns_ES_corona, gns_DK_corona,
                            gns_DE_corona, gns_BE_corona, gns_AT_corona)

gnst_long_corona <- pivot_longer(gns_df_corona, cols = everything(), names_to = "Land", values_to = "Gennemsnit")
gnst_long_corona$Land <- gsub("gns_|_corona", "", gnst_long_corona$Land)
gnst_long_corona$Land_navn <- landenavne[gnst_long_corona$Land]

land_hoejeste_uden_corona <- gnst_long_corona$Land_navn[which.max(gnst_long_corona$Gennemsnit)]

ggplot(gnst_long_corona, aes(x = reorder(Land_navn, -Gennemsnit), y = Gennemsnit, fill = Gennemsnit)) +
  geom_col() +
  scale_fill_gradient(low = "pink", high = "hotpink") +
  geom_text(aes(label = paste0(round(Gennemsnit, 2), "%")), vjust = -0.5) +
  guides(fill = "none") +
  labs(x = NULL,
       y = "Gennemsnit %",
       title = paste0(land_hoejeste_uden_corona, " har den største gennemsnitlige realvækst uden coronaperioden (2020K2-2023K3)"),
       subtitle = "Den gennemsnitlige realvækst er beregnet ud fra husholdningernes privatforbrug",
       caption = "Kilde: EuroStat & Egne beregninger") +
  theme_classic()

#nu kan vi sammenligne gennemsnittet med og uden coronaperioden for at se, hvor coronakrisen har haft størst effekt
aendring_i_rv <- data.frame(Lande = gnst_long$Land,
                            Samlet = gnst_long$Gennemsnit,
                            Uden_corona = gnst_long_corona$Gennemsnit)

#ændring i procent: positiv = coronaperioden trak landets gennemsnit ned, negativ = coronaperioden løftede det
aendring_i_rv$Aendring_p <- round(aendring_i_rv$Uden_corona - aendring_i_rv$Samlet, 3)
aendring_i_rv$Aendring <- round(((aendring_i_rv$Uden_corona - aendring_i_rv$Samlet) / aendring_i_rv$Samlet) * 100, 3)
aendring_i_rv

land_stoerst_effekt <- landenavne[aendring_i_rv$Lande[which.max(abs(aendring_i_rv$Aendring))]]

ggplot(aendring_i_rv, aes(x = reorder(Lande, -Aendring), y = Aendring, fill = Aendring)) +
  geom_col() +
  scale_fill_gradient(low = "pink", high = "hotpink") +
  geom_text(aes(label = paste0(round(Aendring, 2), "%")), vjust = -0.5) +
  guides(fill = "none") +
  labs(x = NULL,
       y = "Ændring",
       title = paste0("Coronakrisen har haft størst effekt på ", land_stoerst_effekt, "s gennemsnitlige realvækst"),
       subtitle = "Ændring i gennemsnitlig realvækst, når coronaperioden fjernes, i procent af gennemsnittet for hele perioden",
       caption = "Kilde: EuroStat") +
  theme_classic()


#### Opgave 5.4 – Effekt af Corona på forbruget ####
#I hvilket europæiske land faldt den gennemsnitligt kvartalsvise realvækst i husholdningernes
#forbrugsudgift, i perioden 1. kvartal 2020 til 2. kvartal 2023, mest?

#KONKLUSION: Danmark faldt mest: fra 2,23% til 0,53% i gennemsnit, et fald på 76%. Tyskland er nummer to med 71%.
#Målt i procentpoint faldt Spanien mest (1,78), tæt fulgt af Danmark (1,70)
#for at finde faldet sammenligner vi gennemsnittet i 2020K1-2023K2 (række 81 til 94) med et korrigeret gennemsnit
#perioden er lang, og opsvinget i 2022-23 udligner faldet i 2020-21, så vi bruger 2015K1-2019K4 og 2023K3 og frem som sammenligning
sub_2015_k_df <- samlet_RV_df_EU_stat[-(81:94), ]
sub_2015_k_df <- sub_2015_k_df[-(1:60), ]

sub_2015_gns_SE <- round(mean(sub_2015_k_df$Sverige), 3)
sub_2015_gns_NL <- round(mean(sub_2015_k_df$Holland), 3)
sub_2015_gns_IT <- round(mean(sub_2015_k_df$Italien), 3)
sub_2015_gns_FR <- round(mean(sub_2015_k_df$Frankrig), 3)
sub_2015_gns_ES <- round(mean(sub_2015_k_df$Spanien), 3)
sub_2015_gns_DK <- round(mean(sub_2015_k_df$Danmark), 3)
sub_2015_gns_DE <- round(mean(sub_2015_k_df$Tyskland), 3)
sub_2015_gns_BE <- round(mean(sub_2015_k_df$Belgien), 3)
sub_2015_gns_AT <- round(mean(sub_2015_k_df$Østrig), 3)

sub_2015_k_df <- data.frame(sub_2015_gns_SE, sub_2015_gns_NL, sub_2015_gns_IT,
                            sub_2015_gns_FR, sub_2015_gns_ES, sub_2015_gns_DK,
                            sub_2015_gns_DE, sub_2015_gns_BE, sub_2015_gns_AT)

sub_2015_k_df_long <- pivot_longer(sub_2015_k_df, cols = everything(),
                                   names_to = "Land", values_to = "Gennemsnit korrigeret")

#derefter regner vi gennemsnittet i coronaperioden
corona_vaekst_gns_SE <- round(mean(samlet_RV_df_EU_stat[(81:94), 2]), 3)
corona_vaekst_gns_NL <- round(mean(samlet_RV_df_EU_stat[(81:94), 3]), 3)
corona_vaekst_gns_IT <- round(mean(samlet_RV_df_EU_stat[(81:94), 4]), 3)
corona_vaekst_gns_FR <- round(mean(samlet_RV_df_EU_stat[(81:94), 5]), 3)
corona_vaekst_gns_ES <- round(mean(samlet_RV_df_EU_stat[(81:94), 6]), 3)
corona_vaekst_gns_DK <- round(mean(samlet_RV_df_EU_stat[(81:94), 7]), 3)
corona_vaekst_gns_DE <- round(mean(samlet_RV_df_EU_stat[(81:94), 8]), 3)
corona_vaekst_gns_BE <- round(mean(samlet_RV_df_EU_stat[(81:94), 9]), 3)
corona_vaekst_gns_AT <- round(mean(samlet_RV_df_EU_stat[(81:94), 10]), 3)

sub_2015_corona_df <- data.frame(corona_vaekst_gns_SE, corona_vaekst_gns_NL, corona_vaekst_gns_IT,
                                 corona_vaekst_gns_FR, corona_vaekst_gns_ES, corona_vaekst_gns_DK,
                                 corona_vaekst_gns_DE, corona_vaekst_gns_BE, corona_vaekst_gns_AT)

sub_2015_corona_df_long <- pivot_longer(sub_2015_corona_df, cols = everything(),
                                        names_to = "Land", values_to = "Gennemsnit corona")

#nu kan vi samle de to gennemsnit og beregne forskellen i procent
samlet_df_opg_5.4 <- data.frame(Land = sub_2015_k_df_long$Land,
                                Gns_korrigeret = sub_2015_k_df_long$`Gennemsnit korrigeret`,
                                Gns_corona = sub_2015_corona_df_long$`Gennemsnit corona`)

samlet_df_opg_5.4$Forskel <- round(((samlet_df_opg_5.4$Gns_corona - samlet_df_opg_5.4$Gns_korrigeret) /
                                      samlet_df_opg_5.4$Gns_korrigeret) * 100, 3)
samlet_df_opg_5.4

samlet_df_opg_5.4$Land_kort <- gsub("sub_2015_gns_", "", samlet_df_opg_5.4$Land)

ggplot(samlet_df_opg_5.4, aes(x = reorder(Land_kort, -Forskel), y = Forskel, fill = Forskel)) +
  geom_col() +
  scale_fill_gradient(low = "pink", high = "hotpink") +
  geom_text(aes(label = paste0(round(Forskel, 2), "%"),
                vjust = ifelse(Forskel >= 0, -0.5, 1.2)),
            size = 3.5) +
  theme_classic() +
  theme(legend.position = "none") +
  labs(title = "Forskellen i gennemsnitlig realvækst",
       subtitle = "Gennemsnit i coronaperioden (2020K1-2023K2) mod korrigeret gennemsnit",
       x = NULL,
       y = "Forskel i procent",
       caption = "Kilde: EuroStat")

#til sidst plotter vi udviklingen i realvæksten for alle landene
#scales sætter procenttegn på aksen i plottet
plot_5.4_df <- pivot_longer(samlet_RV_df_EU_stat,
                            cols = -Tidsperioder,
                            names_to = "Land",
                            values_to = "Realvaekst")

ggplot(plot_5.4_df, aes(x = Tidsperioder, y = Realvaekst, color = Land, group = Land)) +
  geom_line() +
  scale_x_discrete(breaks = function(x) x[grepl("-Q1$", x)],
                   labels = function(x) gsub("-Q1$", "", x)) +
  scale_y_continuous(labels = function(x) paste0(x, " %")) +
  scale_color_brewer(palette = "PuRd") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 0.5)) +
  labs(x = "Tidsperiode",
       y = "Realvækst i procent",
       title = "Udvikling i realvækst i procent",
       subtitle = "Coronakrisens påvirkning på realvæksten i perioden 2020-2023 for de valgte lande",
       caption = "Kilde: EuroStat & Egne beregninger")
